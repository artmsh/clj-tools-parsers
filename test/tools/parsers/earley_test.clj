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
;; clz's native engine segfaults past ~3000 levels, so on clz this input is
;; long enough to take the portable engine (*native-max-scalars*).
(deftest deep-tree-does-not-overflow
  (let [g (e/compile-grammar {:start :S :rules {:S [["(" :S ")"] []]}})
        n 8000
        t (e/parse-grammar g (str (apply str (repeat n "(")) (apply str (repeat n ")"))))]
    (is (= n (loop [t t d 0] (if-let [c (second (:children t))] (recur c (inc d)) d))))))
