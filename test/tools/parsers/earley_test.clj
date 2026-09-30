(ns tools.parsers.earley-test
  (:require [clojure.test :refer [deftest is testing]]
            [tools.parsers.earley :as e]))

;; Ported from clz: test/clojure/earley_test.clj (surface) and
;; test/earley_test.zig (engine oracle). Expected trees are the native
;; engine's output, verbatim.

(defn- parse [spec input]
  (e/parse-grammar (e/compile-grammar spec) input))

(defn- compile-error [spec]
  (try (e/compile-grammar spec) nil
       (catch Exception ex [(ex-message ex) (ex-data ex)])))

(deftest parse-returns-tree-or-nil
  (let [g (e/compile-grammar {:start :S :rules {:S [[\a]]}})]
    (is (= {:nt :S :children [{:leaf \a}]} (e/parse-grammar g "a")))
    (is (nil? (e/parse-grammar g "b")))
    (is (nil? (e/parse-grammar g "")))))

(deftest compiled-grammar-is-reusable
  (let [g (e/compile-grammar {:start :S :rules {:S [[\a] [\b]]}})]
    (is (some? (e/parse-grammar g "a")))
    (is (some? (e/parse-grammar g "b")))
    (is (= (e/parse-grammar g "a") (e/parse-grammar g "a")))))

(deftest s-ab-tree-shape
  (let [g (e/compile-grammar {:start :S :rules {:S [[:A :B]] :A [[\a]] :B [[\b]]}})]
    (is (= {:nt :S :children [{:nt :A :children [{:leaf \a}]}
                              {:nt :B :children [{:leaf \b}]}]}
           (e/parse-grammar g "ab")))
    (is (nil? (e/parse-grammar g "a")))
    (is (nil? (e/parse-grammar g "abc")))))

(deftest left-recursion-terminates
  (let [g (e/compile-grammar {:start :E :rules {:E [[:E \+ :T] [:T]] :T [[\x]]}})]
    (is (= {:nt :E :children [{:nt :E :children [{:nt :T :children [{:leaf \x}]}]}
                              {:leaf \+}
                              {:nt :T :children [{:leaf \x}]}]}
           (e/parse-grammar g "x+x")))
    (is (some? (e/parse-grammar g "x+x+x")))
    (is (some? (e/parse-grammar g "x")))
    (is (nil? (e/parse-grammar g "x+")))))

(deftest long-left-recursive-input
  (let [g (e/compile-grammar {:start :E :rules {:E [[:E \+ :T] [:T]] :T [[\x]]}})]
    (is (some? (e/parse-grammar g (apply str "x" (repeat 200 "+x")))))))

(deftest balanced-parens-epsilon-and-right-recursion
  (let [g (e/compile-grammar {:start :S :rules {:S [[] ["(" :S ")" :S]]}})]
    (is (= {:nt :S :children []} (e/parse-grammar g "")))
    (is (some? (e/parse-grammar g "()")))
    (is (some? (e/parse-grammar g "(()())")))
    (is (nil? (e/parse-grammar g "(()")))
    (is (nil? (e/parse-grammar g ")(")))))

(deftest ambiguous-grammar-yields-one-deterministic-tree
  (let [g (e/compile-grammar {:start :S :rules {:S [[:S :S] [\a]]}})]
    (is (= {:nt :S
            :children [{:nt :S :children [{:nt :S :children [{:leaf \a}]}
                                          {:nt :S :children [{:leaf \a}]}]}
                       {:nt :S :children [{:leaf \a}]}]}
           (e/parse-grammar g "aaa")))
    (is (= (e/parse-grammar g "aaaa") (e/parse-grammar g "aaaa")))))

(deftest ambiguous-nullable-grammar
  (testing "S→S S | a | ε: first-write-wins also terminates ε-cycles"
    (is (= {:nt :S :children [{:nt :S :children [{:leaf \a}]}
                              {:nt :S :children [{:leaf \a}]}]}
           (parse {:start :S :rules {:S [[:S :S] [\a] []]}} "aa")))))

;; ── Nullability (Zig computeNullable + ε-fix cases) ──────────────────

(deftest epsilon-direct
  (let [g (e/compile-grammar {:start :S :rules {:S [[]]}})]
    (is (= {:nt :S :children []} (e/parse-grammar g "")))
    (is (nil? (e/parse-grammar g "a")))))

(deftest epsilon-derived
  (is (= {:nt :S :children [{:nt :A :children []}]}
         (parse {:start :S :rules {:S [[:A]] :A [[]]}} ""))))

(deftest epsilon-in-the-middle
  (testing "S→A B, A→ε|a, B→b: the load-bearing Aycock–Horspool case"
    (let [g (e/compile-grammar {:start :S :rules {:S [[:A :B]] :A [[] [\a]] :B [[\b]]}})]
      (is (= {:nt :S :children [{:nt :A :children []}
                                {:nt :B :children [{:leaf \b}]}]}
             (e/parse-grammar g "b")))
      (is (some? (e/parse-grammar g "ab")))
      (is (nil? (e/parse-grammar g "")) "B is not nullable"))))

(deftest nullable-requires-every-symbol
  (testing "S→A B with A nullable, B terminal: S is not nullable"
    (is (nil? (parse {:start :S :rules {:S [[:A :B]] :A [[]] :B [[\b]]}} "")))))

;; ── Terminals ─────────────────────────────────────────────────────────

(deftest string-terminal-sugar
  (let [g (e/compile-grammar {:start :S :rules {:S [["ab"]]}})]
    (is (= {:nt :S :children [{:leaf \a} {:leaf \b}]} (e/parse-grammar g "ab")))
    (is (nil? (e/parse-grammar g "a")))
    (is (nil? (e/parse-grammar g "abc")))))

(deftest non-ascii-terminals
  (is (= {:nt :S :children [{:leaf (first "λ")} {:leaf (first "é")}]}
         (parse {:start :S :rules {:S [["λé"]]}} "λé")))
  (testing "an astral scalar is one terminal; its leaf is a char on clz and a
            one-scalar string on JVM/bb (no single UTF-16 char holds it)"
    (let [t (parse {:start :S :rules {:S [["😀" \a]]}} "😀a")]
      (is (= 2 (count (:children t))))
      (is (= "😀" (str (:leaf (first (:children t))))))
      (is (= \a (:leaf (second (:children t))))))
    (is (nil? (parse {:start :S :rules {:S [["😀"]]}} "😀😀")))))

;; ── Class terminals (art/clz#456): trees and rejects are the native engine's ──

(defn- leaves [t] (mapv #(str (:leaf %)) (:children t)))

(deftest class-terminal-range
  (let [g (e/compile-grammar {:start :S :rules {:S [[[:range \0 \9] [:range 97 122]]]}})]
    (is (= {:nt :S :children [{:leaf \5} {:leaf \q}]} (e/parse-grammar g "5q")))
    (is (nil? (e/parse-grammar g "q5")))
    (is (nil? (e/parse-grammar g "5"))))
  (testing "bounds are inclusive; lo = hi is one codepoint"
    (let [g (e/compile-grammar {:start :S :rules {:S [[[:range \a \a]]]}})]
      (is (some? (e/parse-grammar g "a")))
      (is (nil? (e/parse-grammar g "b")))))
  (testing "integer bounds reach astral scalars"
    (let [g (e/compile-grammar {:start :S :rules {:S [[[:range 0x1F600 0x1F64F] \a]]}})]
      (is (= ["😀" "a"] (leaves (e/parse-grammar g "😀a"))))
      (is (nil? (e/parse-grammar g "𝄞a")))))
  (testing "the full range matches any scalar"
    (let [g (e/compile-grammar {:start :S :rules {:S [[[:range 0 0x10FFFF] [:range 0 0x10FFFF]]]}})]
      (is (= ["é" "𝄞"] (leaves (e/parse-grammar g "é𝄞")))))))

(deftest class-terminal-in-and-not-in
  (let [g (e/compile-grammar {:start :S :rules {:S [[[:in "_*λ😀"] [:not-in "\n"]]]}})]
    (is (= ["_" "x"] (leaves (e/parse-grammar g "_x"))))
    (is (= ["λ" "é"] (leaves (e/parse-grammar g "λé"))))
    (is (= ["😀" "𝄞"] (leaves (e/parse-grammar g "😀𝄞"))))
    (is (nil? (e/parse-grammar g "a_")))
    (is (nil? (e/parse-grammar g "_\n")))))

(deftest class-terminals-mix-with-literals-and-recursion
  ;; identifier: letter (letter | digit | _)*
  (let [g (e/compile-grammar {:start :Id
                              :rules {:Id [[:L :Rest]]
                                      :L [[[:range \a \z]]]
                                      :Rest [[] [[:in "_"] :Rest] [[:range \0 \9] :Rest] [:L :Rest]]}})]
    (is (some? (e/parse-grammar g "a_1b")))
    (is (nil? (e/parse-grammar g "1ab")))))

(deftest class-terminal-ambiguity-matches-literal
  ;; A class terminal competes for a scalar exactly as a literal would.
  (is (= (parse {:start :S :rules {:S [[:A] [\a]] :A [[\a]]}} "a")
         (parse {:start :S :rules {:S [[:A] [[:in "a"]]] :A [[\a]]}} "a")
         {:nt :S :children [{:leaf \a}]})))

;; ── Validation: exact native messages, one violation each ────────────

(deftest validation-messages
  (doseq [[spec message reason]
          [[{:rules {:S [[\a]]}} "spec needs :start and :rules" :missing-start]
           [{:start :S} "spec needs :start and :rules" :missing-start]
           [42 "spec needs :start and :rules" :missing-start]
           [{:start "S" :rules {}} "start symbol must be a keyword" :start-not-keyword]
           [{:start :S :rules [[:S \a]]}
            ":rules must be a map of nonterminal → productions" :rules-not-map]
           [{:start :S :rules {:S [[:X]]}}
            "unknown nonterminal :X referenced on a right-hand side" :unknown-nonterminal]
           [{:start :S :rules {:A [[\a]]}} "start symbol has no productions"
            :start-has-no-productions]
           [{:start :S :rules {:S (list [\a])}}
            "productions for a nonterminal must be a vector" :productions-not-vector]
           [{:start :S :rules {:S [(list \a)]}}
            "production must be a vector of symbols" :production-not-vector]
           [{:start :S :rules {:S [[""]]}} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules {:S [[42]]}} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules {"S" [[\a]]}} "invalid symbol in production" :bad-symbol]
           [{:start :S :rules {:S [['x]]}} "invalid symbol in production" :bad-symbol]]]
    (let [[msg data] (compile-error spec)]
      (is (= message msg) (pr-str spec))
      (is (= :tools.parsers.earley/invalid-grammar (:type data)) (pr-str spec))
      (is (= reason (:reason data)) (pr-str spec)))))

(deftest malformed-class-terminals
  (doseq [sym [[:range \9 \0] [:range 5 4] [:range -1 5] [:range 0 0x110000]
               [:range \0] [:range 0 1 2] [:range "a" \z] [:range 1.0 2] [:range nil 2]
               [:in ""] [:in \a] [:in "a" "b"] [:not-in ""] [:not-in 42]
               [:foo 1] [:foo "a"] ['range 1 2] [] [:in]]]
    (let [[msg data] (compile-error {:start :S :rules {:S [[sym]]}})]
      (is (= "invalid symbol in production" msg) (pr-str sym))
      (is (= :bad-symbol (:reason data)) (pr-str sym)))))

(deftest unknown-nonterminal-names-the-offender
  (is (= :X (:nt (second (compile-error {:start :S :rules {:S [[:X]]}})))))
  (is (= "unknown nonterminal :my/nt referenced on a right-hand side"
         (first (compile-error {:start :S :rules {:S [[:my/nt]]}})))))

(deftest parse-rejects-non-string-input
  (testing "the native engine's message verbatim, on both engines"
    (let [g (e/compile-grammar {:start :S :rules {:S [[\a]]}})]
      (doseq [f [e/parse-grammar e/parse-portable]
              input [nil [\a] :a]]
        (let [[msg data] (try (f g input) nil
                              (catch Exception ex [(ex-message ex) (ex-data ex)]))]
          (is (= "earley-parse: second argument must be a string" msg))
          (is (= :tools.parsers.earley/invalid-input (:type data))))))))

(deftest portable-engine-matches-parse
  (doseq [[spec inputs] [[{:start :E :rules {:E [[:E \+ :T] [:T]] :T [[:T \* :F] [:F]]
                                             :F [["(" :E ")"] [\x]]}}
                          ["x" "x+x*x" "(x+x)*x" "x+"]]
                         [{:start :S :rules {:S [[:S :S] [\a] []]}} ["" "a" "aaa"]]
                         [{:start :S :rules {:S [[:A :B]] :A [[] [\a]] :B [[\b]]}} ["b" "ab" ""]]
                         [{:start :S :rules {:S [["😀é" \a]]}} ["😀éa" "😀é"]]]]
    (let [g (e/compile-grammar spec)]
      (doseq [input inputs]
        (is (= (e/parse-grammar g input) (e/parse-portable g input)) input)))))

;; Tree depth is bounded by the heap, not the host call stack: the recursive
;; reconstruction threw StackOverflowError (not an Exception) on JVM here, and
;; clz's native engine segfaulted past ~3000 levels before v52 (art/clz#457).
;; On clz this exercises the native path.
(deftest deep-tree-does-not-overflow
  (let [g (e/compile-grammar {:start :S :rules {:S [["(" :S ")"] []]}})
        n 8000
        t (e/parse-grammar g (str (apply str (repeat n "(")) (apply str (repeat n ")"))))]
    (is (= n (loop [t t d 0] (if-let [c (second (:children t))] (recur c (inc d)) d))))))
