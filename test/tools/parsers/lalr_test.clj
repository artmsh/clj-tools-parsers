(ns tools.parsers.lalr-test
  (:require [tools.parsers.lalr :as lalr]
            [clojure.test :refer [deftest is testing]]))

(deftest require-smoke
  (testing "namespace loads and exposes grammar"
    (is (some? lalr/grammar))))

(deftest grammar-normalization
  (let [g (lalr/grammar {:start :s
                         :productions [{:lhs :s :rhs [:a]}
                                       {:lhs :a :rhs []}]})]
    (is (= :s (:start g)))
    (is (= :tools.parsers.lalr/start (:augmented-start g)))
    (is (= [:tools.parsers.lalr/start :s :a] (:nonterminals g)))
    (is (= [] (:terminals g)))
    (is (= {:lhs :tools.parsers.lalr/start :rhs [:s]}
           (first (:productions g))))))

(deftest first-sets-include-nullable
  (let [g (lalr/grammar {:start :s
                         :productions [{:lhs :s :rhs [:a :b]}
                                       {:lhs :a :rhs []}
                                       {:lhs :a :rhs [:x]}
                                       {:lhs :b :rhs [:y]}]})
        firsts (lalr/first-sets g)]
    (is (= [:epsilon :x] (get firsts :a)))
    (is (= [:x :y] (lalr/first-rhs firsts [:a :b])))
    (is (= [:x :y] (get firsts :s)))))

(deftest deterministic-table
  (let [table (lalr/build-table {:start :s
                                 :productions [{:lhs :s :rhs [:n]}]})]
    (is (empty? (:conflicts table)))
    (is (= {:op :shift :state 1} (get (:action table) [0 :n])))
    (is (= {:op :accept} (get (:action table) [2 :$end])))
    (is (= 2 (get (:goto table) [0 :s])))))

(deftest ambiguous-grammar-reports-conflicts
  (let [table (lalr/build-table {:start :s
                                 :productions [{:lhs :s :rhs [:s :s]}
                                               {:lhs :s :rhs [:a]}]})
        conflicts (:conflicts table)]
    (is (not (empty? conflicts)))
    (is (= #{:state :symbol :existing :incoming}
           (set (keys (first conflicts)))))))

