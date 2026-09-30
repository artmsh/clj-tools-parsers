(ns tools.parsers.cyk-test
  (:require [clojure.test :refer [deftest is testing]]
            [tools.parsers.cyk :as cyk]
            [tools.parsers.earley :as earley]
            [tools.parsers.swarm :as swarm]))

;; Ported from clz: test/clojure/cyk_test.clj (surface) and test/cyk_test.zig
;; (engine oracle). Expected trees are the native engine's output, verbatim.

(defn- parse [spec input]
  (cyk/parse (cyk/compile spec) input))

(defn- compile-error [spec]
  (try (cyk/compile spec) nil
       (catch Exception e [(ex-message e) (ex-data e)])))

;; Balanced parens, ε-FREE CNF (so the start can recurse without a nullable start):
;;   S → S S | L X | L R    X → S R    L → (    R → )
(def balanced-parens
  {:start :S
   :rules [[:S :S :S] [:S :L :X] [:S :L :R] [:X :S :R] [:L \(] [:R \)]]})

;; aⁿbⁿ:  S → A C | A B    C → S B    A → a    B → b
(def anbn
  {:start :S
   :rules [[:S :A :C] [:S :A :B] [:C :S :B] [:A \a] [:B \b]]})

(def ab {:start :S :rules [[:S :A :B] [:A \a] [:B \b]]})

(def ambiguous {:start :S :rules [[:S :S :S] [:S \a]]})

(deftest balanced-parens-accepts-and-rejects
  (let [g (cyk/compile balanced-parens)]
    (doseq [s ["()" "(())" "()()" "(()())" "((()))"]]
      (is (some? (cyk/parse g s)) s))
    (doseq [s ["(" "(()" ")(" "())" ""]]
      (is (nil? (cyk/parse g s)) s))))

(deftest anbn-accepts-balanced-rejects-unbalanced
  (let [g (cyk/compile anbn)]
    (doseq [s ["ab" "aabb" "aaabbb" "aaaabbbb"]]
      (is (some? (cyk/parse g s)) s))
    (doseq [s ["aab" "abb" "ba" "a" "b" ""]]
      (is (nil? (cyk/parse g s)) s))))

(deftest s-ab-membership
  (let [g (cyk/compile ab)]
    (is (some? (cyk/parse g "ab")))
    (is (nil? (cyk/parse g "a")))
    (is (nil? (cyk/parse g "abc")))
    (is (nil? (cyk/parse g "")))))

;; Zig hand-traced n=4: cell(3,1)[C] sits at the max start AND needs the max
;; split, so the exact tree pins both loop bounds.
(deftest anbn-tree-pins-table-bounds
  (is (= {:nt :S
          :children [{:nt :A :leaf \a}
                     {:nt :C
                      :children [{:nt :S :children [{:nt :A :leaf \a} {:nt :B :leaf \b}]}
                                 {:nt :B :leaf \b}]}]}
         (parse anbn "aabb"))))

(deftest tree-shape-leaf-and-binary
  (is (= {:nt :S :children [{:nt :A :leaf \a} {:nt :B :leaf \b}]}
         (parse ab "ab"))))

(deftest ambiguous-grammar-yields-one-deterministic-tree
  (testing "smallest split wins: S→S S | a nests to the right"
    (is (= {:nt :S
            :children [{:nt :S :leaf \a}
                       {:nt :S :children [{:nt :S :leaf \a} {:nt :S :leaf \a}]}]}
           (parse ambiguous "aaa")))
    (is (= {:nt :S
            :children [{:nt :S :leaf \a}
                       {:nt :S
                        :children [{:nt :S :leaf \a}
                                   {:nt :S :children [{:nt :S :leaf \a} {:nt :S :leaf \a}]}]}]}
           (parse ambiguous "aaaa")))
    (let [g (cyk/compile ambiguous)]
      (is (= (cyk/parse g "aaaaa") (cyk/parse g "aaaaa"))))))

;; S → ε    A → a: the start is nullable but never on a RHS.
(deftest nullable-start-accepts-empty-with-truthy-tree
  (let [g (cyk/compile {:start :S :rules [[:S] [:A \a]]})]
    (is (= {:nt :S :children []} (cyk/parse g "")))
    (is (nil? (cyk/parse g "a")) ":A → a is unreachable from the start")))

(deftest compiled-grammar-is-reusable
  (let [g (cyk/compile ab)]
    (is (= (cyk/parse g "ab") (cyk/parse g "ab")))
    (is (nil? (cyk/parse g "ba")))
    (is (some? (cyk/parse g "ab")))))

;; ── Unicode terminals ─────────────────────────────────────────────────

(deftest one-scalar-string-terminals
  (let [g (cyk/compile {:start :S :rules [[:S :A :A] [:A "λ"] [:A "é"]]})]
    (is (= {:nt :S :children [{:nt :A :leaf (first "λ")} {:nt :A :leaf (first "é")}]}
           (cyk/parse g "λé")))
    (is (nil? (cyk/parse g "λ")))))

(deftest astral-terminal
  (testing "an astral scalar is one terminal; its leaf is a char on clz and a
            one-scalar string on JVM/bb (no single UTF-16 char holds it)"
    (let [t (parse {:start :S :rules [[:S :A :B] [:A "😀"] [:B \a]]} "😀a")]
      (is (= "😀" (str (:leaf (first (:children t))))))
      (is (= \a (:leaf (second (:children t))))))
    (is (nil? (parse {:start :S :rules [[:S :A :B] [:A "😀"] [:B \a]]} "😀")))))

;; ── CNF validation: exact native messages, one violation each ─────────

(deftest cnf-validation-messages
  (doseq [[spec message reason]
          [[{:start :S} "spec needs :start and :rules" :missing-start]
           [{:rules []} "spec needs :start and :rules" :missing-start]
           [42 "spec needs :start and :rules" :missing-start]
           [{:start :S :rules {}} "spec needs :start and :rules" :missing-start]
           [{:start "S" :rules []} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules [[]]} "empty production" :empty-rule]
           [{:start :S :rules [[:S :A :B :C] [:A \a]]}
            "non-CNF — production RHS longer than 2 symbols" :rhs-too-long]
           [{:start :S :rules [[:S :A] [:A \a]]}
            "non-CNF — unit rule A→B not allowed" :unit-rule]
           [{:start :S :rules [[:S :A \a] [:A \a]]}
            "non-CNF — binary rule must be two nonterminals" :mixed-rhs]
           [{:start :S :rules [[:A]]}
            "ε-production allowed only for the start symbol" :epsilon-not-start]
           [{:start :S :rules [[:S] [:S :S :S] [:A \a]]}
            "non-CNF — nullable start symbol must not appear on any right-hand side"
            :epsilon-start-on-rhs]
           [{:start :S :rules [[:S "ab"]]} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules [[:S ""]]} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules [[:S 1]]} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules [[1 \a]]} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules [(list :S \a)]} "invalid symbol in production" :bad-symbol]]]
    (let [[msg data] (compile-error spec)]
      (is (= message msg) (pr-str spec))
      (is (= :tools.parsers.cyk/invalid-grammar (:type data)) (pr-str spec))
      (is (= reason (:reason data)) (pr-str spec)))))

(deftest parse-rejects-non-string-input
  (testing "the native engine's message verbatim, on both engines"
    (let [g (cyk/compile ab)]
      (doseq [f [cyk/parse cyk/parse-portable]
              input [nil [\a \b] :ab]]
        (let [[msg data] (try (f g input) nil
                              (catch Exception e [(ex-message e) (ex-data e)]))]
          (is (= "cyk-parse: second argument must be a string" msg))
          (is (= :tools.parsers.cyk/invalid-input (:type data))))))))

(deftest portable-engine-matches-parse
  (doseq [[spec inputs] [[anbn ["ab" "aabb" "aab" ""]]
                         [ambiguous ["a" "aaa" "aaaaa"]]
                         [balanced-parens ["()" "(()())" "(()"]]
                         [{:start :S :rules [[:S] [:A \a]]} ["" "a"]]]]
    (let [g (cyk/compile spec)]
      (doseq [input inputs]
        (is (= (cyk/parse g input) (cyk/parse-portable g input)) input)))))


;; clz#101: language recognition survives START/TERM/BIN/DEL/UNIT conversion.
(deftest cfg-to-cnf-stage-round-trips
  (doseq [[spec accepted rejected]
          [[{:start :S :rules {:S [[\a :S] []]}} ["" "a" "aaa"] ["b" "ab"]]
           [{:start :S :rules {:S [[\a :B]] :B [[\b]]}} ["ab"] ["" "a" "abb"]]
           [{:start :S :rules {:S [[\a \b \c \d]]}} ["abcd"] ["abc" "abcde"]]
           [{:start :S :rules {:S [[:A :B]] :A [[] [\a]] :B [[] [\b]]}} ["" "a" "b" "ab"] ["ba" "aa"]]
           [{:start :S :rules {:S [[:A]] :A [[:B]] :B [[:A] [\a]]}} ["a"] ["" "aa"]]
           [{:start :S :rules {:S [[:A]] :A [[:S]]}} [] ["" "a"]]
           [{:start :S :rules {:S [["а😀"]]}} ["а😀"] ["а" "😀"]]
           [{:start :tools.parsers.cnf/N0
             :rules {:tools.parsers.cnf/N0 [[\a :tools.parsers.cnf/N0] []]}} ["" "aa"] ["b"]]]]
    (let [cnf (cyk/to-cnf spec)
          g (cyk/compile-cfg spec)]
      (is (= g (cyk/compile cnf)))
      (doseq [input accepted] (is (some? (cyk/parse g input))))
      (doseq [input rejected] (is (nil? (cyk/parse g input)))))))

(deftest cfg-to-cnf-seeded-earley-equivalence
  (let [features {:alphabet-size 2 :nonterminal-count 3 :max-alts-per-nt 2}
        inputs ["" "a" "b" "aa" "ab" "ba" "bb" "aaa" "aab" "aba" "abb" "baa" "bab" "bba" "bbb" "z"]]
    (doseq [seed (range 12)]
      (let [spec (swarm/render-map-shape (swarm/generate-cfg features seed))
            cfg (earley/compile-grammar spec)
            cnf (cyk/compile-cfg spec)]
        (doseq [input inputs]
          (is (= (some? (earley/parse-grammar cfg input))
                 (some? (cyk/parse cnf input)))
              (str "seed=" seed " input=" input)))))))


(deftest cfg-to-cnf-long-nullable-rhs
  (let [spec {:start :S :rules {:S [(vec (repeat 12 :A))] :A [[] [\a]]}}
        converted (cyk/to-cnf spec)
        g (cyk/compile converted)]
    ;; BIN before DEL avoids the source RHS's 2^12 nullable expansion.
    (is (<= (count (:rules converted)) 100))
    (doseq [n (range 13)]
      (is (some? (cyk/parse g (apply str (repeat n "a"))))))
    (is (nil? (cyk/parse g (apply str (repeat 13 "a")))))))

(deftest cfg-to-cnf-invalid-input
  (doseq [spec [nil {} {:start :S :rules []}
               {:start :S :rules {:S [[:Missing]]}}
               {:start :S :rules {:S [[""]]}}]]
    (is (thrown? Exception (cyk/compile-cfg spec))))
  (is (= :unsupported-terminal-class
         (try (cyk/to-cnf {:start :S :rules {:S [[[:in "ab"]]]}})
              nil
              (catch Exception e (:reason (ex-data e)))))))
