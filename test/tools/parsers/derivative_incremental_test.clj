(ns tools.parsers.derivative-incremental-test
  (:require [clojure.test :refer [deftest is testing]]
            [tools.parsers.derivative :as d]
            [tools.parsers.derivative-incremental :as di]))

(defn- ex-type-of [f]
  (try (f) nil
       (catch Exception e (:type (ex-data e)))))

(def ^:private invalid-argument
  :tools.parsers.derivative-incremental/invalid-argument)

(defn- oracle [grammar srcs]
  (let [g (d/compile-grammar grammar)]
    (mapv #(d/parse g %) srcs)))

(def ^:private a* (d/zero-or-more (d/terminal "a")))
(def ^:private a-or-b* (d/zero-or-more (d/choice (d/terminal "a") (d/terminal "b"))))

(deftest test-ns-loads
  (testing "namespace requires and create/current-ast exist"
    (is (fn? di/create))
    (is (fn? di/current-ast))
    (is (fn? di/edit!))
    (is (fn? di/reparse-count))))

(deftest test-create-initial-ast
  (testing "create builds N-form state; current-ast matches from-scratch parse"
    (let [srcs ["" "a" "aaa"]
          st (di/create a* srcs)]
      (is (= (di/current-ast st) (oracle a* srcs)))
      (is (= (di/reparse-count st) 3)))))  ; initial run parsed all 3 forms

(deftest test-single-form-reparse
  (testing "editing one form reparses exactly one form (counter delta == 1)"
    (let [st     (di/create a-or-b* ["ab" "ba" "aa"])
          before (di/reparse-count st)]
      (di/edit! st 1 "bb")
      (is (= (- (di/reparse-count st) before) 1))
      (is (= (nth (di/current-ast st) 1) (first (oracle a-or-b* ["bb"])))))))

(deftest test-flat-vs-file-size
  (testing "reparse delta == 1 regardless of N (small vs large)"
    (doseq [n [3 50]]
      (let [st     (di/create a* (vec (repeat n "aa")))
            before (di/reparse-count st)]
        (di/edit! st (quot n 2) "aaa")
        (is (= (- (di/reparse-count st) before) 1)
            (str "N=" n " should reparse exactly one form"))))))

(deftest test-differential-correctness
  (testing "assembled AST == from-scratch oracle after a sequence of edits"
    (let [st (di/create a-or-b* ["ab" "ba" "aa" "bb"])]
      ;; edit 1: valid -> valid
      (di/edit! st 0 "bbb")
      (is (= (di/current-ast st) (oracle a-or-b* ["bbb" "ba" "aa" "bb"])))
      ;; edit 2: valid -> INVALID (grammar rejects 'c') -> nil at that index
      (di/edit! st 2 "ac")
      (is (= (di/current-ast st) (oracle a-or-b* ["bbb" "ba" "ac" "bb"])))
      (is (nil? (nth (di/current-ast st) 2)))
      ;; edit 3: invalid -> valid again
      (di/edit! st 2 "aab")
      (is (= (di/current-ast st) (oracle a-or-b* ["bbb" "ba" "aab" "bb"]))))))

(deftest test-non-ascii-forms
  (testing "forms are parsed by Unicode scalar on every host"
    (let [g  (d/zero-or-more (d/choice (d/terminal "ї") (d/terminal "😀")))
          st (di/create g ["її" "😀"])]
      (is (= (di/current-ast st) (oracle g ["її" "😀"])))
      (is (every? some? (di/current-ast st)))
      (di/edit! st 1 "ї😀ї")
      (is (= (di/current-ast st) (oracle g ["її" "ї😀ї"])))
      (is (some? (nth (di/current-ast st) 1))))))

(deftest test-edge-cases
  (testing "bad create args + out-of-range / non-string edit"
    (let [one-a (d/terminal "a")]
      (is (= invalid-argument (ex-type-of #(di/create one-a []))))     ; empty
      (is (= invalid-argument (ex-type-of #(di/create one-a "ab")))))  ; not a vector
    (let [st (di/create a* ["a" "aa"])]
      (is (= invalid-argument (ex-type-of #(di/edit! st 5 "a"))))      ; out of range
      (is (= invalid-argument (ex-type-of #(di/edit! st -1 "a"))))
      (is (= invalid-argument (ex-type-of #(di/edit! st 0 42)))))))   ; non-string

(deftest test-large-file-scales
  (testing "create + edit + differential correctness at N = 500"
    (let [n      500
          srcs   (vec (repeat n "aa"))
          st     (di/create a* srcs)
          before (di/reparse-count st)]
      (is (= (count (di/current-ast st)) n))       ; assembled all N forms
      (di/edit! st 250 "aaa")
      (is (= (- (di/reparse-count st) before) 1))  ; still exactly one reparse at scale
      (is (= (di/current-ast st) (oracle a* (assoc srcs 250 "aaa")))))))

(deftest test-create-error-surfaces
  (testing "a non-string form is rejected up front, never a broken state"
    (is (= invalid-argument (ex-type-of #(di/create a* ["a" 42])))))
  (testing "an invalid grammar surfaces the engine's own error"
    (is (= :tools.parsers.derivative/invalid-grammar
           (ex-type-of #(di/create (d/zero-or-more (d/epsilon)) ["a"]))))))
