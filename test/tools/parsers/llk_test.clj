(ns tools.parsers.llk-test
  (:require [tools.parsers.llk :as llk]
            [clojure.test :refer [deftest is testing]]))

(def expr-grammar
  {:start :E
   :rules {:E  [[:T :E*]]
           :E* [[:+ :T :E*] []]
           :T  [[:F :T*]]
           :T* [[:* :F :T*] []]
           :F  [[:lparen :E :rparen] [:id]]}})

(deftest first-set-expr
  (testing "FIRST_1 of the LL(1) expression grammar"
    (let [f (llk/first-set expr-grammar 1)]
      (is (= (get f :F)  #{[:lparen] [:id]}))
      (is (= (get f :T*) #{[:*] []}))
      (is (= (get f :E*) #{[:+] []}))
      (is (= (get f :E)  #{[:lparen] [:id]}))
      (is (= (get f :T)  #{[:lparen] [:id]})))))

(deftest follow-set-expr
  (testing "FOLLOW_1 of the expression grammar (start :E seeded with :$)"
    (let [fo (llk/follow-set expr-grammar 1)]
      (is (= (get fo :E)  #{[:$] [:rparen]}))
      (is (= (get fo :E*) #{[:$] [:rparen]}))
      (is (= (get fo :T)  #{[:+] [:$] [:rparen]}))
      (is (= (get fo :T*) #{[:+] [:$] [:rparen]}))
      (is (= (get fo :F)  #{[:*] [:+] [:$] [:rparen]})))))

(deftest build-table-expr
  (testing "EXPR is strong-LL(1): conflict-free table with expected entries"
    (let [t (llk/build-table expr-grammar 1)
          tbl (:table t)]
      (is (= (:ok t) true))
      (is (= (:k t) 1))
      (is (= (get tbl [:F [:id]]) 1))
      (is (= (get tbl [:F [:lparen]]) 0))
      (is (= (get tbl [:E* [:+]]) 0))
      (is (= (get tbl [:E* [:$]]) 1))
      (is (= (get tbl [:E* [:rparen]]) 1)))))

(deftest parse-expr-accept
  (testing "valid input -> NT-tagged parse tree"
    (is (= (llk/parse expr-grammar 1 [:id :+ :id])
           [:E [:T [:F :id] [:T*]]
               [:E* :+ [:T [:F :id] [:T*]] [:E*]]]))))

(deftest parse-expr-reject
  (testing "invalid input -> ex-info with :pos/:expected/:found"
    (let [data (try (llk/parse expr-grammar 1 [:+])
                    (catch Exception e (ex-data e)))]
      (is (= (:pos data) 0))
      (is (= (:found data) [:+]))
      (is (contains? data :expected)))))

(def gate-grammar {:start :S :rules {:S [[:a :a] [:a :b]]}})

(deftest gate-k1-conflict
  (testing "LL(2)-not-LL(1): k=1 reports a conflict on lookahead [:a]"
    (let [t (llk/build-table gate-grammar 1)
          c (first (:conflicts t))]
      (is (= (:ok t) false))
      (is (= (count (:conflicts t)) 1))
      (is (= (:nt c) :S))
      (is (= (:lookahead c) [:a]))
      (is (= (set (:alts c)) #{0 1})))))

(deftest gate-k2-ok-and-parse
  (testing "k=2 is conflict-free and parses both alternatives"
    (let [t (llk/build-table gate-grammar 2)]
      (is (= (:ok t) true))
      (is (= (get (:table t) [:S [:a :a]]) 0))
      (is (= (get (:table t) [:S [:a :b]]) 1)))
    (is (= (llk/parse gate-grammar 2 [:a :b]) [:S :a :b]))
    (is (= (llk/parse gate-grammar 2 [:a :a]) [:S :a :a]))))
