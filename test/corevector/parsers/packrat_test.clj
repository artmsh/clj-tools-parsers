(ns corevector.parsers.packrat-test
  (:refer-clojure :exclude [sequence])
  (:require [clojure.test :refer [deftest is]]
            [corevector.parsers.packrat
             :refer [epsilon any terminal sequence choice zero-or-more
                     and-predicate not-predicate recursive reference
                     literal optional one-or-more end-of-input
                     compile-grammar parse parse-stats max-grammar-depth]]))

(defn- ex-data-of [f]
  (try (f) nil
       (catch Exception e (ex-data e))))

(defn- rejection-reason [expr]
  (let [d (ex-data-of #(compile-grammar expr))]
    (when (= :corevector.parsers.packrat/invalid-grammar (:type d))
      (:reason d))))

;; ── Leaves ────────────────────────────────────────────────────────────

(deftest terminal-accepts-its-scalar
  (let [g (compile-grammar (terminal "a"))]
    (is (= {:tag :terminal :value "a"} (parse g "a")))))

(deftest terminal-rejects-other-input
  (let [g (compile-grammar (terminal "a"))]
    (is (nil? (parse g "b")))
    (is (nil? (parse g "")))
    (is (nil? (parse g "aa")))))

(deftest epsilon-accepts-only-empty-input
  (let [g (compile-grammar (epsilon))]
    (is (= {:tag :epsilon} (parse g "")))
    (is (nil? (parse g "a")))))

(deftest any-accepts-exactly-one-scalar-and-records-it
  (let [g (compile-grammar (any))]
    (is (= {:tag :any :value "a"} (parse g "a")))
    (is (= {:tag :any :value "𝄞"} (parse g "𝄞")))
    (is (nil? (parse g "")))
    (is (nil? (parse g "ab")))))

;; ── Sequence ──────────────────────────────────────────────────────────

(deftest sequence-preserves-binary-topology
  (let [g (compile-grammar (sequence (terminal "a") (terminal "b")))]
    (is (= {:tag :sequence
            :children [{:tag :terminal :value "a"}
                       {:tag :terminal :value "b"}]}
           (parse g "ab")))
    (is (nil? (parse g "a")))
    (is (nil? (parse g "ba")))))

(deftest nested-sequence-stays-nested
  (let [g (compile-grammar (sequence (sequence (terminal "a") (terminal "b"))
                                     (terminal "c")))]
    (is (= {:tag :sequence
            :children [{:tag :sequence
                        :children [{:tag :terminal :value "a"}
                                   {:tag :terminal :value "b"}]}
                       {:tag :terminal :value "c"}]}
           (parse g "abc")))))

;; ── Ordered choice ────────────────────────────────────────────────────

(deftest choice-records-the-taken-branch
  (let [g (compile-grammar (choice (terminal "a") (terminal "b")))]
    (is (= {:tag :choice :branch :left :child {:tag :terminal :value "a"}}
           (parse g "a")))
    (is (= {:tag :choice :branch :right :child {:tag :terminal :value "b"}}
           (parse g "b")))
    (is (nil? (parse g "c")))))

(deftest choice-is-ordered-not-longest-match
  ;; PEG's defining divergence from a CFG: once the left branch succeeds
  ;; the right is never tried, even when only the right would let the
  ;; enclosing parse complete. (a / ab) b on "ab" — `a` wins, then the
  ;; trailing `b` has nothing left.
  (let [g (compile-grammar (choice (terminal "a") (literal "ab")))]
    (is (nil? (parse g "ab")))
    (is (= {:tag :choice :branch :left :child {:tag :terminal :value "a"}}
           (parse g "a")))
    (is (= 1 (:consumed (parse-stats g "ab")))))
  (let [g (compile-grammar (choice (literal "ab") (terminal "a")))]
    (is (= :left (:branch (parse g "ab"))))
    (is (= :right (:branch (parse g "a"))))))

(deftest choice-does-not-backtrack-into-a-committed-left-branch
  ;; (a / ab) c on "abc": the CFG language contains it, the PEG does not.
  (let [g (compile-grammar (sequence (choice (terminal "a") (literal "ab"))
                                     (terminal "c")))]
    (is (nil? (parse g "abc")))
    (is (some? (parse g "ac")))))

(deftest nested-choices-remain-visible
  (let [g (compile-grammar (choice (terminal "a")
                                   (choice (terminal "b") (terminal "c"))))]
    (is (= {:tag :choice :branch :right
            :child {:tag :choice :branch :right
                    :child {:tag :terminal :value "c"}}}
           (parse g "c")))))

;; ── Greedy repetition ─────────────────────────────────────────────────

(deftest zero-or-more-of-nothing-is-an-empty-child-vector
  (let [g (compile-grammar (zero-or-more (terminal "a")))]
    (is (= {:tag :zero-or-more :children []} (parse g "")))))

(deftest zero-or-more-records-one-child-per-iteration-in-input-order
  (let [g (compile-grammar (zero-or-more (choice (terminal "a") (terminal "b"))))]
    (is (= {:tag :zero-or-more
            :children [{:tag :choice :branch :left :child {:tag :terminal :value "a"}}
                       {:tag :choice :branch :right :child {:tag :terminal :value "b"}}
                       {:tag :choice :branch :left :child {:tag :terminal :value "a"}}]}
           (parse g "aba")))))

(deftest zero-or-more-is-greedy-and-never-gives-back
  ;; a* a can match nothing under PEG: the star eats every `a`.
  (let [g (compile-grammar (sequence (zero-or-more (terminal "a")) (terminal "a")))]
    (is (nil? (parse g "a")))
    (is (nil? (parse g "aaa")))
    (is (nil? (parse g "")))))

(deftest zero-or-more-stops-at-the-first-failing-iteration
  (let [g (compile-grammar (sequence (zero-or-more (terminal "a")) (terminal "b")))]
    (is (= {:tag :sequence
            :children [{:tag :zero-or-more
                        :children [{:tag :terminal :value "a"}
                                   {:tag :terminal :value "a"}]}
                       {:tag :terminal :value "b"}]}
           (parse g "aab")))))

;; ── Lookahead predicates ──────────────────────────────────────────────

(deftest and-predicate-consumes-nothing-and-keeps-its-derivation
  ;; &a a
  (let [g (compile-grammar (sequence (and-predicate (terminal "a")) (terminal "a")))]
    (is (= {:tag :sequence
            :children [{:tag :and :child {:tag :terminal :value "a"}}
                       {:tag :terminal :value "a"}]}
           (parse g "a")))
    (is (nil? (parse g "b")))
    (is (nil? (parse g "aa")))))

(deftest not-predicate-consumes-nothing-and-succeeds-on-failure
  ;; !a .
  (let [g (compile-grammar (sequence (not-predicate (terminal "a")) (any)))]
    (is (= {:tag :sequence
            :children [{:tag :not}
                       {:tag :any :value "b"}]}
           (parse g "b")))
    (is (nil? (parse g "a")))
    (is (nil? (parse g "")))))

(deftest anything-but-idiom-composes-with-repetition
  ;; (!"x" .)* "x" — the body is not nullable because `.` consumes.
  (let [g (compile-grammar (sequence (zero-or-more (sequence (not-predicate (terminal "x"))
                                                             (any)))
                                     (terminal "x")))]
    (is (some? (parse g "abcx")))
    (is (some? (parse g "x")))
    (is (nil? (parse g "abc")))
    (is (= 3 (count (:children (first (:children (parse g "abcx")))))))))

(deftest end-of-input-is-a-negative-lookahead-on-any
  (is (= [:not [:any]] (end-of-input)))
  (let [g (compile-grammar (choice (sequence (terminal "a") (end-of-input))
                                   (literal "ab")))]
    (is (= :left (:branch (parse g "a"))))
    (is (= :right (:branch (parse g "ab"))))))

;; ── Recursion ─────────────────────────────────────────────────────────

(def right-recursive
  ;; L <- a L / b
  (recursive :L (choice (sequence (terminal "a") (reference :L))
                        (terminal "b"))))

(deftest recursion-wraps-every-expansion-in-a-labelled-nonterminal
  (let [g (compile-grammar right-recursive)]
    (is (= {:tag :nonterminal :label :L
            :child {:tag :choice :branch :right
                    :child {:tag :terminal :value "b"}}}
           (parse g "b")))
    (is (= {:tag :nonterminal :label :L
            :child {:tag :choice :branch :left
                    :child {:tag :sequence
                            :children [{:tag :terminal :value "a"}
                                       {:tag :nonterminal :label :L
                                        :child {:tag :choice :branch :right
                                                :child {:tag :terminal :value "b"}}}]}}}
           (parse g "ab")))))

(deftest right-recursion-accepts-and-rejects-correctly
  (let [g (compile-grammar right-recursive)]
    (is (some? (parse g "aaab")))
    (is (nil? (parse g "aaa")))
    (is (nil? (parse g "ba")))
    (is (nil? (parse g "")))))

(def mutually-recursive
  ;; EVEN <- eps / 1 ODD ; ODD <- 1 EVEN   — but `eps` first would make
  ;; the right branch dead under ordered choice, so the PEG spells it
  ;; EVEN <- 1 ODD / eps.
  (recursive :even
             (choice (sequence (terminal "1")
                               (recursive :odd
                                          (sequence (terminal "1")
                                                    (reference :even))))
                     (epsilon))))

(deftest mutual-recursion-alternates-labels
  (let [g (compile-grammar mutually-recursive)]
    (is (some? (parse g "")))
    (is (some? (parse g "11")))
    (is (some? (parse g "1111")))
    (is (nil? (parse g "1")))
    (is (nil? (parse g "111")))
    (is (= {:tag :nonterminal :label :even
            :child {:tag :choice :branch :left
                    :child {:tag :sequence
                            :children [{:tag :terminal :value "1"}
                                       {:tag :nonterminal :label :odd
                                        :child {:tag :sequence
                                                :children [{:tag :terminal :value "1"}
                                                           {:tag :nonterminal :label :even
                                                            :child {:tag :choice :branch :right
                                                                    :child {:tag :epsilon}}}]}}]}}}
           (parse g "11")))))

(def balanced-parens
  ;; S <- ( "(" S ")" )*
  (recursive :S (zero-or-more (sequence (sequence (terminal "(") (reference :S))
                                        (terminal ")")))))

(deftest nested-repetition-inside-recursion
  (let [g (compile-grammar balanced-parens)]
    (is (some? (parse g "")))
    (is (some? (parse g "()")))
    (is (some? (parse g "(()())()")))
    (is (nil? (parse g "(")))
    (is (nil? (parse g ")(")))
    (is (nil? (parse g "(()")))))

;; A small arithmetic language: the canonical PEG example, with every
;; construct in play at once. A binder's label is visible only inside its
;; own body, so a nonterminal used twice as siblings (Factor, Term) is
;; bound once to a Clojure var and inlined at each use — two pool nodes,
;; memoized separately, same language.
(def digits (one-or-more (choice (terminal "1") (terminal "2"))))

(def factor
  ;; Factor <- "(" Expr ")" / Digit+
  (recursive :factor (choice (sequence (sequence (terminal "(") (reference :expr))
                                       (terminal ")"))
                             digits)))

(def term
  ;; Term <- Factor (("*" / "/") Factor)*
  (recursive :term (sequence factor
                             (zero-or-more (sequence (choice (terminal "*") (terminal "/"))
                                                     factor)))))

(def arithmetic
  ;; Expr <- Term (("+" / "-") Term)*
  (recursive :expr (sequence term
                             (zero-or-more (sequence (choice (terminal "+") (terminal "-"))
                                                     term)))))

(deftest arithmetic-grammar-accepts-and-rejects
  (let [g (compile-grammar arithmetic)]
    (is (some? (parse g "1")))
    (is (some? (parse g "1+2*12")))
    (is (some? (parse g "(1+2)*(21-1)/2")))
    (is (some? (parse g "((1))")))
    (is (nil? (parse g "")))
    (is (nil? (parse g "1+")))
    (is (nil? (parse g "(1")))
    (is (nil? (parse g "1**2")))
    (is (nil? (parse g "3")))))

(deftest arithmetic-grammar-labels-nonterminals-in-nesting-order
  (let [g (compile-grammar arithmetic)
        t (parse g "1+2")
        labels (fn labels [node]
                 (case (:tag node)
                   :nonterminal (cons (:label node) (labels (:child node)))
                   :choice (labels (:child node))
                   :and (labels (:child node))
                   (:sequence :zero-or-more) (mapcat labels (:children node))
                   []))]
    (is (= [:expr :term :factor :term :factor] (vec (labels t))))))

;; ── Derived constructors ──────────────────────────────────────────────

(deftest literal-expands-to-core-grammar-nodes
  (let [g (compile-grammar (literal "abc"))]
    (is (= {:tag :sequence
            :children [{:tag :terminal :value "a"}
                       {:tag :sequence
                        :children [{:tag :terminal :value "b"}
                                   {:tag :terminal :value "c"}]}]}
           (parse g "abc")))
    (is (nil? (parse g "ab")))))

(deftest literal-of-the-empty-string-is-epsilon
  (let [g (compile-grammar (literal ""))]
    (is (= {:tag :epsilon} (parse g "")))))

(deftest optional-expands-to-a-choice-with-epsilon
  (let [g (compile-grammar (optional (terminal "a")))]
    (is (= {:tag :choice :branch :left :child {:tag :terminal :value "a"}}
           (parse g "a")))
    (is (= {:tag :choice :branch :right :child {:tag :epsilon}}
           (parse g "")))))

(deftest one-or-more-expands-to-sequence-with-zero-or-more
  (let [g (compile-grammar (one-or-more (terminal "a")))]
    (is (nil? (parse g "")))
    (is (= {:tag :sequence
            :children [{:tag :terminal :value "a"}
                       {:tag :zero-or-more :children []}]}
           (parse g "a")))
    (is (= {:tag :sequence
            :children [{:tag :terminal :value "a"}
                       {:tag :zero-or-more :children [{:tag :terminal :value "a"}
                                                      {:tag :terminal :value "a"}]}]}
           (parse g "aaa")))))

;; ── Unicode ───────────────────────────────────────────────────────────

(deftest terminal-matches-non-ascii-scalars
  (is (= {:tag :terminal :value "é"} (parse (compile-grammar (terminal "é")) "é")))
  (is (= {:tag :terminal :value "漢"} (parse (compile-grammar (terminal "漢")) "漢")))
  (is (= {:tag :terminal :value "𝄞"} (parse (compile-grammar (terminal "𝄞")) "𝄞")))
  (is (nil? (parse (compile-grammar (terminal "é")) "e"))))

(deftest literal-splits-mixed-width-text-by-scalar
  (let [g (compile-grammar (literal "aé漢𝄞"))]
    (is (= {:tag :sequence
            :children [{:tag :sequence
                        :children [{:tag :terminal :value "a"}
                                   {:tag :terminal :value "é"}]}
                       {:tag :sequence
                        :children [{:tag :terminal :value "漢"}
                                   {:tag :terminal :value "𝄞"}]}]}
           (parse g "aé漢𝄞")))))

(deftest positions-count-scalars-not-code-units
  (let [g (compile-grammar (sequence (zero-or-more (terminal "𝄞")) (terminal "x")))]
    (is (= 2 (count (:children (first (:children (parse g "𝄞𝄞x")))))))
    (is (= {:accepted false :consumed nil :furthest-failure 2
            :memo-entries 2 :input-length 2}
           (parse-stats g "𝄞𝄞")))))

;; ── parse-stats ───────────────────────────────────────────────────────

(deftest parse-stats-reports-a-full-match
  (let [g (compile-grammar (literal "abc"))]
    (is (= {:accepted true :consumed 3 :furthest-failure nil
            :memo-entries 2 :input-length 3}
           (parse-stats g "abc")))))

(deftest parse-stats-distinguishes-a-prefix-match-from-a-failure
  (let [g (compile-grammar (literal "ab"))]
    (is (= {:accepted false :consumed 2 :furthest-failure nil
            :memo-entries 1 :input-length 3}
           (parse-stats g "abc")))
    (is (nil? (parse g "abc")))
    (is (= {:accepted false :consumed nil :furthest-failure 1
            :memo-entries 1 :input-length 2}
           (parse-stats g "ax")))))

(deftest furthest-failure-is-the-deepest-terminal-miss-across-branches
  ;; "abd" against ("abc" / "abx" / "a"): the rejection that matters is at
  ;; 2, not the successful prefix `a`'s end.
  (let [g (compile-grammar (choice (literal "abc") (choice (literal "abx") (terminal "a"))))]
    (is (= 2 (:furthest-failure (parse-stats g "abd"))))
    (is (= 1 (:consumed (parse-stats g "abd"))))))

(deftest furthest-failure-excludes-lookahead-bodies
  ;; "ab" !"cd" "z" on "abce": the `!"cd"` body reaches 3 before failing —
  ;; which is the predicate SUCCEEDING — and must not report 3 as the error
  ;; position; `"z"` missing at 2 is.
  (let [g (compile-grammar (sequence (sequence (literal "ab") (not-predicate (literal "cd")))
                                     (terminal "z")))]
    (is (= 2 (:furthest-failure (parse-stats g "abce")))))
  ;; &"cd" succeeding after probing to 4 likewise leaves no trace.
  (let [g (compile-grammar (sequence (sequence (literal "ab") (and-predicate (literal "cd")))
                                     (terminal "z")))]
    (is (= 2 (:furthest-failure (parse-stats g "abcd"))))))

(deftest parse-stats-on-empty-input
  (is (= {:accepted true :consumed 0 :furthest-failure nil
          :memo-entries 0 :input-length 0}
         (parse-stats (compile-grammar (epsilon)) "")))
  (is (= {:accepted false :consumed nil :furthest-failure 0
          :memo-entries 0 :input-length 0}
         (parse-stats (compile-grammar (terminal "a")) ""))))

;; ── Memoization ───────────────────────────────────────────────────────

;; S <- "a" S "x" / "a" S "y" / "a"
;; On a^n y^(n-1) every level matches "a" S, fails on "x", and re-evaluates
;; the same S at the same position for the "y" branch: 2^n work without a
;; memo table, linear with one.
(def exponential-without-memo
  (recursive :S
             (choice (sequence (sequence (terminal "a") (reference :S)) (terminal "x"))
                     (choice (sequence (sequence (terminal "a") (reference :S)) (terminal "y"))
                             (terminal "a")))))

(defn- composite-node-count [compiled]
  (count (remove (fn [node] (contains? #{:epsilon :terminal :any :reference} (first node)))
                 (vals (:pool compiled)))))

(deftest memoization-makes-a-backtracking-heavy-grammar-linear
  ;; 2^40 evaluations is not a timeout, it is a hang; this completing at
  ;; all is the assertion. The memo bound is the classic packrat one:
  ;; at most one entry per (composite node, position).
  (let [g (compile-grammar exponential-without-memo)
        n 40
        s (str (apply str (repeat n "a")) (apply str (repeat (dec n) "y")))
        stats (parse-stats g s)]
    (is (= 7 (composite-node-count g)))
    (is (true? (:accepted stats)))
    (is (<= (:memo-entries stats) (* 7 (inc (count s)))))
    (is (nil? (parse g (str (apply str (repeat n "a")) (apply str (repeat n "y"))))))))

(deftest memo-table-grows-linearly-with-input
  (let [g (compile-grammar right-recursive)
        entries (fn [n] (:memo-entries (parse-stats g (str (apply str (repeat n "a")) "b"))))]
    ;; 3 composite nodes per expansion (recursive, choice, sequence), one
    ;; expansion per `a` plus the final `b`.
    (is (= (+ 3 (* 3 10)) (entries 10)))
    (is (= (+ 3 (* 3 100)) (entries 100)))))

;; ── No native recursion at parse time ─────────────────────────────────
;; The evaluator is an explicit-stack machine: neither a right-recursive
;; grammar's nesting nor a repetition's length is bounded by any runtime's
;; frame ceiling (art/clz#210's is 32768 frames; a recursive descent
;; parser would spend several per input scalar on the first grammar).

(deftest deep-right-recursion-does-not-overflow
  (let [g (compile-grammar right-recursive)
        n 20000
        t (parse g (str (apply str (repeat n "a")) "b"))]
    (is (= :nonterminal (:tag t)))
    ;; count expansions iteratively — the tree is as deep as the input
    (is (= (inc n)
           (loop [node t, k 0]
             (if (= :nonterminal (:tag node))
               (let [c (:child (:child node))]
                 (if (= :sequence (:tag c))
                   (recur (second (:children c)) (inc k))
                   (inc k)))
               k))))))

(deftest long-repetition-does-not-overflow
  (let [g (compile-grammar (zero-or-more (terminal "a")))
        n 20000
        t (parse g (apply str (repeat n "a")))]
    (is (= n (count (:children t))))))

(deftest long-literal-does-not-overflow
  (let [n 2000
        s (apply str (repeat n "a"))
        g (compile-grammar (literal s))]
    (is (some? (parse g s)))
    (is (nil? (parse g (str (subs s 1) "b"))))))

;; ── compile-grammar rejections ────────────────────────────────────────

(deftest malformed-forms-are-rejected
  (is (= :malformed-form (rejection-reason [:sequence [:epsilon]])))
  (is (= :malformed-form (rejection-reason [:epsilon :extra])))
  (is (= :malformed-form (rejection-reason [:bogus])))
  (is (= :malformed-form (rejection-reason "a")))
  (is (= :malformed-form (rejection-reason [])))
  (is (= :malformed-form (rejection-reason [:recursive "S" [:epsilon]])))
  (is (= :malformed-form (rejection-reason [:reference "S"])))
  (is (= :malformed-form (rejection-reason [:and])))
  (is (= :malformed-form (rejection-reason [:not [:epsilon] [:epsilon]]))))

(deftest malformed-form-reports-the-path-to-the-offending-child
  (let [d (ex-data-of #(compile-grammar (sequence (terminal "a") (choice (epsilon) [:nope]))))]
    (is (= :malformed-form (:reason d)))
    (is (= [:nope] (:form d)))
    (is (= [2 2] (:path d)))))

(deftest malformed-terminals-are-rejected
  (is (= :malformed-terminal (rejection-reason (terminal "ab"))))
  (is (= :malformed-terminal (rejection-reason (terminal ""))))
  (is (= :malformed-terminal (rejection-reason (terminal :a))))
  (is (= :malformed-terminal (rejection-reason (terminal 97)))))

(deftest invalid-references-are-rejected
  (let [d (ex-data-of #(compile-grammar (reference :S)))]
    (is (= :invalid-reference (:reason d)))
    (is (= :S (:label d))))
  ;; a label is visible only inside its own binder
  (is (= :invalid-reference
         (rejection-reason (sequence (recursive :S (terminal "a")) (reference :S)))))
  ;; shadowing is rejected rather than silently rebinding
  (is (= :invalid-reference
         (rejection-reason (recursive :S (recursive :S (terminal "a")))))))

(deftest nullable-repetition-is-rejected
  (is (= :nullable-repetition (rejection-reason (zero-or-more (epsilon)))))
  (is (= :nullable-repetition (rejection-reason (zero-or-more (optional (terminal "a"))))))
  (is (= :nullable-repetition (rejection-reason (zero-or-more (zero-or-more (terminal "a"))))))
  ;; a predicate never consumes, so repeating one loops
  (is (= :nullable-repetition (rejection-reason (zero-or-more (not-predicate (terminal "a"))))))
  (is (= :nullable-repetition (rejection-reason (zero-or-more (and-predicate (terminal "a"))))))
  ;; through a nonterminal
  (is (= :nullable-repetition
         (rejection-reason (zero-or-more (recursive :S (optional (terminal "a")))))))
  ;; but a sequence that must consume somewhere is fine
  (is (some? (compile-grammar (zero-or-more (sequence (optional (terminal "a"))
                                                      (terminal "b")))))))

(deftest unreachable-branch-is-rejected
  ;; ordered choice: a left branch that cannot fail makes the right dead
  (is (= :unreachable-branch (rejection-reason (choice (epsilon) (terminal "a")))))
  (is (= :unreachable-branch (rejection-reason (choice (zero-or-more (terminal "a")) (terminal "b")))))
  (is (= :unreachable-branch (rejection-reason (choice (optional (terminal "a")) (terminal "b")))))
  (is (= :unreachable-branch
         (rejection-reason (choice (sequence (epsilon) (zero-or-more (terminal "a"))) (terminal "b")))))
  (is (= :unreachable-branch
         (rejection-reason (choice (and-predicate (epsilon)) (terminal "b")))))
  ;; `optional` itself puts epsilon on the RIGHT, so it is fine
  (is (some? (compile-grammar (optional (terminal "a")))))
  ;; `:not` is never proven infallible, even over a body that always fails
  (is (some? (compile-grammar (choice (not-predicate (not-predicate (epsilon))) (terminal "b"))))))

(deftest left-recursion-is-rejected
  ;; direct: E <- E "+" "1" / "1"
  (let [d (ex-data-of #(compile-grammar
                        (recursive :E (choice (sequence (sequence (reference :E) (terminal "+"))
                                                        (terminal "1"))
                                              (terminal "1")))))]
    (is (= :corevector.parsers.packrat/invalid-grammar (:type d)))
    (is (= :left-recursion (:reason d)))
    (is (= :E (:label d)))
    (is (= [] (:path d))))
  ;; hidden behind a nullable prefix: S <- "a"? S "b" / "c"
  (is (= :left-recursion
         (rejection-reason
          (recursive :S (choice (sequence (sequence (optional (terminal "a")) (reference :S))
                                          (terminal "b"))
                                (terminal "c"))))))
  ;; hidden behind a predicate: S <- &"a" S / "a"
  (is (= :left-recursion
         (rejection-reason
          (recursive :S (choice (sequence (and-predicate (terminal "a")) (reference :S))
                                (terminal "a"))))))
  ;; indirect, through a nested binder: A <- B "x" / "y" ; B <- A "z"
  (let [d (ex-data-of #(compile-grammar
                        (recursive :A (choice (sequence (recursive :B (sequence (reference :A) (terminal "z")))
                                                        (terminal "x"))
                                              (terminal "y")))))]
    (is (= :left-recursion (:reason d)))
    (is (= :A (:label d))))
  ;; S <- S* is both nullable-repetition and left recursion; either way it
  ;; must not compile. Also a self-reference under a star: S <- ("a" S)*
  ;; is NOT left-recursive (the `a` consumes first).
  (is (contains? #{:left-recursion :nullable-repetition}
                 (rejection-reason (recursive :S (zero-or-more (reference :S))))))
  (is (some? (compile-grammar (recursive :S (zero-or-more (sequence (terminal "a") (reference :S))))))))

(deftest right-recursion-is-not-mistaken-for-left-recursion
  (is (some? (compile-grammar right-recursive)))
  (is (some? (compile-grammar mutually-recursive)))
  (is (some? (compile-grammar arithmetic)))
  (is (some? (compile-grammar balanced-parens))))

(deftest excessive-nesting-depth-is-rejected
  (let [deep (loop [i 0 g (terminal "a")]
               (if (= i max-grammar-depth) g (recur (inc i) (sequence g (terminal "a")))))
        d (ex-data-of #(compile-grammar deep))]
    (is (= :excessive-nesting-depth (:reason d)))
    (is (= (inc max-grammar-depth) (:depth d)))
    (is (= max-grammar-depth (:max-depth d)))))

(deftest every-rejection-carries-the-full-ex-data-shape
  (doseq [expr [[:bogus] (terminal "ab") (reference :S) (zero-or-more (epsilon))
                (choice (epsilon) (terminal "a"))
                (recursive :E (choice (sequence (reference :E) (terminal "+")) (terminal "1")))]]
    (let [d (ex-data-of #(compile-grammar expr))]
      (is (= :corevector.parsers.packrat/invalid-grammar (:type d)))
      (is (keyword? (:reason d)))
      (is (contains? d :form))
      (is (vector? (:path d))))))

;; ── Runtime left-recursion guard ──────────────────────────────────────
;; `check-well-formed` makes same-position re-entry unreachable from the
;; public API, so the guard is driven against a synthetic pool, the same
;; way the derivative engine's `resolve-id` guard is.

(def ^:private run* #'corevector.parsers.packrat/run)

(deftest same-position-reentry-is-a-typed-error-not-a-spin
  (let [state {:pool {0 [:recursive :S 1]
                      1 [:choice 2 3]
                      2 [:sequence 4 5]
                      4 [:reference :S 0]
                      5 [:terminal "+"]
                      3 [:terminal "1"]}
               :input ["1" "+" "1"]
               :memo {}
               :furthest nil}
        d (ex-data-of #(run* state 0))]
    (is (= :corevector.parsers.packrat/left-recursion (:type d)))
    (is (= :S (:label d)))
    (is (= 0 (:position d)))))

;; ── Determinism and reuse ─────────────────────────────────────────────

(deftest compiled-grammars-are-reusable-and-parses-are-pure
  (let [g (compile-grammar arithmetic)]
    (is (= (parse g "1+2") (parse g "1+2")))
    (is (some? (parse g "(1)")))
    (is (nil? (parse g "(1")))
    (is (some? (parse g "(1)")))))
