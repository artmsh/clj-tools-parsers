(ns tools.parsers.swarm-test
  (:require [tools.parsers.swarm :as swarm]
            [tools.parsers.earley :as earley]
            [clojure.test :refer [deftest is testing]]))

(deftest render-cyk-shape
  (testing "canonical productions render to cyk's flat-triple wire shape"
    (let [canonical {:start :N0
                      :productions [{:lhs :N0 :rhs [:N0 :N1]}
                                    {:lhs :N0 :rhs [\a]}
                                    {:lhs :N1 :rhs [\b]}]}]
      (is (= (swarm/render-cyk canonical)
             {:start :N0 :rules [[:N0 :N0 :N1] [:N0 \a] [:N1 \b]]})))))

(deftest render-map-shape-shape
  (testing "canonical productions render to earley/llk's map-of-alts wire shape"
    (let [canonical {:start :N0
                      :productions [{:lhs :N0 :rhs [:N0 :N1]}
                                    {:lhs :N0 :rhs [\a]}
                                    {:lhs :N1 :rhs [\b]}]}]
      (is (= (swarm/render-map-shape canonical)
             {:start :N0 :rules {:N0 [[:N0 :N1] [\a]] :N1 [[\b]]}})))))

(deftest generate-grammar-well-formed
  (testing "every generated grammar is CNF-legal and has a base case per nonterminal"
    (dotimes [_ 20]
      (let [features {:alphabet-size 3 :nonterminal-count 4 :max-alts-per-nt 3
                       :terminal-rule-prob 0.5 :recursion-shape :mixed}
            g (swarm/generate-grammar features)
            nts (set (map :lhs (:productions g)))]
        ;; One assertion per property per grammar (offenders collected into
        ;; the value), so the assertion count does not drift with the random
        ;; production count.
        (is (contains? nts (:start g)) "start symbol has at least one production")
        (is (= [] (vec (remove (fn [{:keys [lhs rhs]}]
                                 (and (contains? nts lhs)
                                      (or (and (= (count rhs) 1) (char? (first rhs)))
                                          (and (= (count rhs) 2)
                                               (contains? nts (first rhs))
                                               (contains? nts (second rhs))))))
                               (:productions g))))
            "every production is CNF-legal over declared nonterminals")
        (is (= [] (vec (remove (fn [nt]
                                 (some (fn [p] (and (= (:lhs p) nt) (= (count (:rhs p)) 1)))
                                       (:productions g)))
                               nts)))
            "every nonterminal has a terminal base case (guarantees a derivation exists)")))))

;; S -> AC | AB, C -> SB, A -> a, B -> b  (the a^n b^n grammar, ambiguous at S).
;; No docstring on this def: clz's `def` has no docstring arity and silently
;; binds the string as the value (art/clz#222).
(def anbn-canonical
  {:start :N0
   :productions [{:lhs :N0 :rhs [:N1 :N2]}   ; S -> A C
                 {:lhs :N0 :rhs [:N1 :N3]}   ; S -> A B
                 {:lhs :N2 :rhs [:N0 :N3]}   ; C -> S B
                 {:lhs :N1 :rhs [\a]}        ; A -> a
                 {:lhs :N3 :rhs [\b]}]})     ; B -> b

(deftest anbn-ground-truth
  (testing "cyk and earley agree on the a^n b^n language; llk skips (ambiguous, not LL(1))"
    (is (= (swarm/run-engines anbn-canonical "ab" 1)   {:cyk :accept :earley :accept :llk :skip}))
    (is (= (swarm/run-engines anbn-canonical "aabb" 1) {:cyk :accept :earley :accept :llk :skip}))
    (is (= (swarm/run-engines anbn-canonical "aab" 1)  {:cyk :reject :earley :reject :llk :skip}))
    (is (= (swarm/run-engines anbn-canonical "ba" 1)   {:cyk :reject :earley :reject :llk :skip}))))

(deftest llk-single-char-tokenization
  (testing "regression: llk input must tokenize to real chars, one per Unicode scalar"
    (let [g {:start :N0
             :productions [{:lhs :N0 :rhs [\d]} {:lhs :N1 :rhs [\c]}]}]
      (is (= (swarm/run-engines g "d" 1) {:cyk :accept :earley :accept :llk :accept})
          "a tokenizer yielding 1-char strings makes llk falsely :reject here"))))

(deftest llk-non-ascii-tokenization
  (testing "llk input tokenizes per scalar, not per byte (clz `nth` on a string is a byte offset)"
    (let [g {:start :N0 :productions [{:lhs :N0 :rhs [:N1 :N1]} {:lhs :N1 :rhs [(first "é")]}]}]
      (is (= (swarm/run-engines g "éé" 1) {:cyk :accept :earley :accept :llk :accept}))
      (is (= (swarm/run-engines g "é" 1) {:cyk :reject :earley :reject :llk :reject})))))

(deftest divergent-detection
  (testing "divergent? flags disagreement among non-skip results, ignores :skip"
    (is (true?  (swarm/divergent? {:cyk :accept :earley :reject :llk :skip})))
    (is (false? (swarm/divergent? {:cyk :accept :earley :accept :llk :skip})))
    (is (false? (swarm/divergent? {:cyk :reject :earley :reject :llk :reject})))))

(deftest swarm-round-structure
  (testing "swarm-round! returns the documented shape (:grammar-count is a pure echo of the argument, kept minimal since it asserts nothing beyond that)"
    (let [round (swarm/swarm-round! 1 1)]
      (is (map? (:features round)))
      (is (= 1 (:grammar-count round)))
      (is (vector? (:divergences round))))))

(deftest swarm-regression-corpus
  (testing "fixed, deterministic grammar+input corpus — safe for CI, no live randomization (per design spec: bounded corpus, concrete literals, not seeded-RNG replay)"
    (let [ambiguous {:start :N0
                      :productions [{:lhs :N0 :rhs [:N1 :N2]}
                                    {:lhs :N0 :rhs [:N1 :N3]}
                                    {:lhs :N1 :rhs [\a]}
                                    {:lhs :N2 :rhs [\b]}
                                    {:lhs :N3 :rhs [\c]}]}
          unambiguous {:start :N0
                       :productions [{:lhs :N0 :rhs [:N1 :N2]}
                                     {:lhs :N1 :rhs [\a]}
                                     {:lhs :N2 :rhs [\b]}]}]
      (is (= (swarm/run-engines ambiguous "ab" 1) {:cyk :accept :earley :accept :llk :skip}))
      (is (= (swarm/run-engines ambiguous "ac" 1) {:cyk :accept :earley :accept :llk :skip}))
      (is (= (swarm/run-engines ambiguous "aa" 1) {:cyk :reject :earley :reject :llk :skip}))
      (is (= (swarm/run-engines ambiguous "" 1)   {:cyk :reject :earley :reject :llk :skip}))
      (is (= (swarm/run-engines unambiguous "ab" 1) {:cyk :accept :earley :accept :llk :accept}))
      (is (= (swarm/run-engines unambiguous "ba" 1) {:cyk :reject :earley :reject :llk :reject}))
      (is (= (swarm/run-engines unambiguous "a" 1)  {:cyk :reject :earley :reject :llk :reject})))))


(deftest arbitrary-cfg-generator-covers-conversion-stages
  (let [features {:alphabet-size 2 :nonterminal-count 3 :max-alts-per-nt 2}]
    (doseq [seed [0 1 42 2147483647]]
      (let [g (swarm/generate-cfg features seed)
            ps (:productions g)
            nts (set (map :lhs ps))
            h (earley/compile-grammar (swarm/render-map-shape g))]
        (is (= g (swarm/generate-cfg features seed)))
        (is (some #(empty? (:rhs %)) ps))
        (is (some #(and (= 1 (count (:rhs %))) (keyword? (first (:rhs %)))) ps))
        (is (some #(> (count (:rhs %)) 2) ps))
        (is (some #(and (> (count (:rhs %)) 1) (some char? (:rhs %))) ps))
        (is (some #(some #{(:start g)} (:rhs %)) ps))
        (is (every? (fn [p] (every? #(or (char? %) (contains? nts %)) (:rhs p))) ps))
        (is (some? (earley/parse-grammar h (swarm/derive-input g 2))))
        (is (= {:cyk :accept :earley :accept} (swarm/run-cfg-engines g "")))
        (is (= {:cyk :reject :earley :reject} (swarm/run-cfg-engines g "z")))))))
