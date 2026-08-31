(ns corevector.parsers.derivative-test
  (:refer-clojure :exclude [empty sequence])
  (:require [clojure.test :refer [deftest is]]
            [corevector.parsers.derivative
             :refer [epsilon empty terminal sequence choice zero-or-more
                     recursive reference literal optional one-or-more
                     compile-grammar parse parse-stats]]))

;; Grammars stay shallow through most of this file by convention, not
;; necessity: art/clz#198 (long flat literal/sequence chains crashing clz)
;; is fixed as of this stage — see the "long-literal gating" section below,
;; which specifically exercises literals past #198's old ~30-40-char clz
;; crash boundary and asserts uniform, non-StackOverflow behavior on all
;; three runtimes (art/clz#182 §1/§6/§7).

(defn- ex-data-of [f]
  (try (f) nil
       (catch Exception e (ex-data e))))

;; ── Terminals ─────────────────────────────────────────────────────────

(deftest terminal-accepts-its-scalar
  (let [g (compile-grammar (terminal "a"))]
    (is (= {:tag :terminal :value "a"} (parse g "a")))))

(deftest terminal-rejects-other-input
  (let [g (compile-grammar (terminal "a"))]
    (is (nil? (parse g "b")))
    (is (nil? (parse g "")))
    (is (nil? (parse g "aa")))))

;; ── Epsilon and empty ─────────────────────────────────────────────────

(deftest epsilon-accepts-only-empty-input
  (let [g (compile-grammar (epsilon))]
    (is (= {:tag :epsilon} (parse g "")))
    (is (nil? (parse g "a")))))

(deftest empty-accepts-nothing
  (let [g (compile-grammar (empty))]
    (is (nil? (parse g "")))
    (is (nil? (parse g "a")))))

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

;; ── Choice ────────────────────────────────────────────────────────────

(deftest choice-records-the-taken-branch
  (let [g (compile-grammar (choice (terminal "a") (terminal "b")))]
    (is (= {:tag :choice :branch :left :child {:tag :terminal :value "a"}}
           (parse g "a")))
    (is (= {:tag :choice :branch :right :child {:tag :terminal :value "b"}}
           (parse g "b")))
    (is (nil? (parse g "c")))))

(deftest nested-choices-remain-visible
  (let [g (compile-grammar (choice (terminal "a")
                                   (choice (terminal "b") (terminal "c"))))]
    (is (= {:tag :choice :branch :right
            :child {:tag :choice :branch :right
                    :child {:tag :terminal :value "c"}}}
           (parse g "c")))))

;; ── Repetition ────────────────────────────────────────────────────────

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

(deftest zero-or-more-handles-moderate-repetition
  (let [g (compile-grammar (zero-or-more (terminal "a")))
        tree (parse g (apply str (repeat 60 "a")))]
    (is (= :zero-or-more (:tag tree)))
    (is (= 60 (count (:children tree))))
    (is (= [{:tag :terminal :value "a"}] (distinct (:children tree))))))

;; ── Recursion ─────────────────────────────────────────────────────────

(def right-recursive
  ;; L -> a L | b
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

(def left-recursive
  ;; E -> E + E | 1
  (recursive :E (choice (sequence (sequence (reference :E) (terminal "+"))
                                  (reference :E))
                        (terminal "1"))))

(deftest left-recursion-accepts-and-rejects-correctly
  (let [g (compile-grammar left-recursive)]
    (is (some? (parse g "1")))
    (is (some? (parse g "1+1")))
    (is (some? (parse g "1+1+1")))
    (is (nil? (parse g "+1")))
    (is (nil? (parse g "1+")))
    (is (nil? (parse g "")))))

(deftest left-recursion-associates-to-the-left
  (let [g (compile-grammar left-recursive)
        digit (fn [d] {:tag :nonterminal :label :E
                       :child {:tag :choice :branch :right
                               :child {:tag :terminal :value d}}})
        plus (fn [l r] {:tag :nonterminal :label :E
                        :child {:tag :choice :branch :left
                                :child {:tag :sequence
                                        :children [{:tag :sequence
                                                    :children [l {:tag :terminal :value "+"}]}
                                                   r]}}})]
    (is (= (plus (digit "1") (digit "1")) (parse g "1+1")))
    (is (= (plus (plus (digit "1") (digit "1")) (digit "1")) (parse g "1+1+1")))))

(def mutually-recursive
  ;; EVEN -> eps | 1 ODD ; ODD -> 1 EVEN
  (recursive :even
             (choice (epsilon)
                     (sequence (terminal "1")
                               (recursive :odd
                                          (sequence (terminal "1")
                                                    (reference :even)))))))

(deftest mutual-recursion-alternates-labels
  (let [g (compile-grammar mutually-recursive)]
    (is (some? (parse g "")))
    (is (some? (parse g "11")))
    (is (some? (parse g "1111")))
    (is (nil? (parse g "1")))
    (is (nil? (parse g "111")))
    (is (= {:tag :nonterminal :label :even
            :child {:tag :choice :branch :right
                    :child {:tag :sequence
                            :children [{:tag :terminal :value "1"}
                                       {:tag :nonterminal :label :odd
                                        :child {:tag :sequence
                                                :children [{:tag :terminal :value "1"}
                                                           {:tag :nonterminal :label :even
                                                            :child {:tag :choice :branch :left
                                                                    :child {:tag :epsilon}}}]}}]}}}
           (parse g "11")))))

;; ── Ambiguity ─────────────────────────────────────────────────────────

(def ambiguous
  ;; S -> S S | a
  (recursive :S (choice (sequence (reference :S) (reference :S))
                        (terminal "a"))))

(deftest ambiguity-picks-the-greatest-left-consumption-derivation
  (let [g (compile-grammar ambiguous)
        one {:tag :nonterminal :label :S
             :child {:tag :choice :branch :right
                     :child {:tag :terminal :value "a"}}}
        pair (fn [l r] {:tag :nonterminal :label :S
                        :child {:tag :choice :branch :left
                                :child {:tag :sequence :children [l r]}}})]
    (is (= one (parse g "a")))
    (is (= (pair one one) (parse g "aa")))
    (is (= (pair (pair one one) one) (parse g "aaa")))
    (is (= (pair (pair (pair one one) one) one) (parse g "aaaa")))))

(deftest ambiguity-resolution-is-deterministic-across-repeated-parses
  (let [g (compile-grammar ambiguous)]
    (is (= (parse g "aaa") (parse g "aaa")))))

;; ── Derived constructors ──────────────────────────────────────────────

(deftest literal-expands-to-core-grammar-nodes
  ;; Balanced, not left- or right-folded (art/clz#198): AST depth O(log n)
  ;; in string length, not O(n) — see `balanced-cat`.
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

;; ── Unicode (art/clz#177) ─────────────────────────────────────────────

(deftest terminal-matches-a-non-ascii-bmp-scalar
  (let [g (compile-grammar (terminal "é"))]
    (is (= {:tag :terminal :value "é"} (parse g "é")))
    (is (nil? (parse g "e")))))

(deftest terminal-matches-a-three-byte-bmp-scalar
  (let [g (compile-grammar (terminal "漢"))]
    (is (= {:tag :terminal :value "漢"} (parse g "漢")))))

(deftest terminal-matches-an-astral-scalar
  (let [g (compile-grammar (terminal "𝄞"))]
    (is (= {:tag :terminal :value "𝄞"} (parse g "𝄞")))
    (is (nil? (parse g "a")))))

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

(deftest repetition-counts-astral-scalars-not-code-units
  (let [g (compile-grammar (zero-or-more (terminal "𝄞")))]
    (is (= {:tag :zero-or-more
            :children [{:tag :terminal :value "𝄞"}
                       {:tag :terminal :value "𝄞"}]}
           (parse g "𝄞𝄞")))))

;; ── Unpaired UTF-16 surrogates ────────────────────────────────────────
;;
;; A lone surrogate is not representable on every runtime: clz indexes strings
;; by byte and `nth` hands back a whole decoded scalar, so `(char 55296)`
;; degrades to "?" there and `"\ud800"` reads as something else again. These
;; pin JVM/bb behavior and skip where the value cannot exist, rather than
;; pinning a runtime-specific artifact.

(def ^:private lone-high (str (char 55296)))    ; D800, high half, no pair
(def ^:private lone-low (str (char 56320)))     ; DC00, low half, no pair

(defn- lone-surrogates-representable? []
  (= 55296 (int (nth lone-high 0))))

(deftest unpaired-high-surrogate-is-one-scalar-not-a-crash
  ;; Threw StringIndexOutOfBoundsException out of `decode-scalars` — a
  ;; non-ex-info failure, contradicting this library's "every failure is a
  ;; typed ex-info" contract.
  (when (lone-surrogates-representable?)
    (let [g (compile-grammar (terminal lone-high))]
      (is (= {:tag :terminal :value lone-high} (parse g lone-high))))
    (is (nil? (parse (compile-grammar (terminal "a")) lone-high)))))

(deftest unpaired-high-surrogate-does-not-swallow-the-next-scalar
  ;; Consumed two code units unconditionally, folding whatever followed into
  ;; one bogus two-unit "scalar" and silently losing it.
  (when (lone-surrogates-representable?)
    (let [text (str lone-high "a")
          g (compile-grammar (literal text))]
      (is (= {:tag :sequence
              :children [{:tag :terminal :value lone-high}
                         {:tag :terminal :value "a"}]}
             (parse g text))))))

(deftest unpaired-low-surrogate-is-one-scalar
  (when (lone-surrogates-representable?)
    (let [g (compile-grammar (terminal lone-low))]
      (is (= {:tag :terminal :value lone-low} (parse g lone-low))))))

(deftest a-real-surrogate-pair-is-still-one-scalar
  (when (lone-surrogates-representable?)
    (let [pair (str (char 55357) (char 56832))]  ; U+1F600
      (is (= {:tag :terminal :value pair}
             (parse (compile-grammar (terminal pair)) pair)))
      (is (= 1 (count (:children (parse (compile-grammar (zero-or-more (terminal pair)))
                                        pair))))))))

;; ── Compiled-grammar reuse (art/clz#175) ──────────────────────────────

(deftest one-compiled-grammar-serves-many-parses
  (let [g (compile-grammar (zero-or-more (terminal "a")))
        first-run (parse g "aa")]
    (is (= {:tag :zero-or-more :children []} (parse g "")))
    (is (nil? (parse g "b")))
    (is (= first-run (parse g "aa")))))

;; ── invalid-grammar (art/clz#179) ─────────────────────────────────────

(deftest malformed-forms-are-rejected
  (is (= {:type :corevector.parsers.derivative/invalid-grammar
          :reason :malformed-form
          :form 42
          :path []}
         (ex-data-of (fn [] (compile-grammar 42)))))
  (is (= :malformed-form (:reason (ex-data-of (fn [] (compile-grammar [:bogus]))))))
  (is (= :malformed-form (:reason (ex-data-of (fn [] (compile-grammar [:sequence [:epsilon]]))))))
  (is (= :malformed-form (:reason (ex-data-of (fn [] (compile-grammar [:epsilon :extra])))))))

(deftest malformed-form-reports-the-path-to-the-offending-subexpression
  (is (= {:type :corevector.parsers.derivative/invalid-grammar
          :reason :malformed-form
          :form [:nope]
          :path [2 1]}
         (ex-data-of (fn [] (compile-grammar (sequence (terminal "a")
                                                       (zero-or-more [:nope]))))))))

(deftest malformed-terminals-are-rejected
  (is (= :malformed-terminal (:reason (ex-data-of (fn [] (compile-grammar (terminal "ab")))))))
  (is (= :malformed-terminal (:reason (ex-data-of (fn [] (compile-grammar (terminal "")))))))
  (is (= :malformed-terminal (:reason (ex-data-of (fn [] (compile-grammar (terminal 97))))))))

(deftest unbound-and-out-of-scope-references-are-rejected
  (is (= {:type :corevector.parsers.derivative/invalid-grammar
          :reason :invalid-reference
          :form [:reference :S]
          :path []
          :label :S}
         (ex-data-of (fn [] (compile-grammar (reference :S))))))
  (is (= :invalid-reference
         (:reason (ex-data-of (fn [] (compile-grammar
                                      (sequence (recursive :S (terminal "a"))
                                                (reference :S))))))))
  (is (= :invalid-reference
         (:reason (ex-data-of (fn [] (compile-grammar
                                      (recursive :S (recursive :S (terminal "a"))))))))))

(deftest unreachable-choice-branches-are-rejected
  (is (= :unreachable-branch
         (:reason (ex-data-of (fn [] (compile-grammar (choice (empty) (terminal "a"))))))))
  (is (= :unreachable-branch
         (:reason (ex-data-of (fn [] (compile-grammar
                                      (choice (terminal "a")
                                              (sequence (empty) (terminal "b")))))))))
  (is (= :unreachable-branch
         (:reason (ex-data-of (fn [] (compile-grammar
                                      (choice (terminal "a")
                                              (recursive :S (reference :S))))))))))

(deftest repetition-of-a-nullable-grammar-is-rejected
  (is (= :nullable-repetition
         (:reason (ex-data-of (fn [] (compile-grammar (zero-or-more (epsilon))))))))
  (is (= :nullable-repetition
         (:reason (ex-data-of (fn [] (compile-grammar (zero-or-more (optional (terminal "a")))))))))
  (is (= :nullable-repetition
         (:reason (ex-data-of (fn [] (compile-grammar (zero-or-more (zero-or-more (terminal "a"))))))))))

(deftest excessively-nested-grammars-are-rejected-at-compile-time
  (let [deep (reduce (fn [acc _] (sequence acc (terminal "a")))
                     (terminal "a")
                     (range 5000))
        data (ex-data-of (fn [] (compile-grammar deep)))]
    (is (= :corevector.parsers.derivative/invalid-grammar (:type data)))
    (is (= :excessive-nesting-depth (:reason data)))
    (is (= 5001 (:depth data)))
    (is (= 5000 (:max-depth data)))))

(deftest legal-nullable-recursion-still-compiles
  (is (some? (compile-grammar mutually-recursive)))
  (is (some? (compile-grammar left-recursive))))

;; ── state-limit-exceeded (art/clz#179) ────────────────────────────────

(deftest a-runaway-step-trips-the-state-limit
  (let [g (compile-grammar (zero-or-more (terminal "a")))
        data (ex-data-of (fn [] (parse g "aaa" {:max-states 3})))]
    (is (= :corevector.parsers.derivative/state-limit-exceeded (:type data)))
    (is (= 3 (:max-states data)))
    (is (= 4 (:states-allocated data)))
    (is (= 0 (:step data)))))

(deftest the-state-limit-is-per-step-not-cumulative
  (let [g (compile-grammar (zero-or-more (terminal "a")))]
    (is (some? (parse g (apply str (repeat 40 "a")) {:max-states 40})))))

(deftest the-state-limit-reports-the-step-that-tripped-it
  ;; S -> S S | a costs more per step as the input grows, so a fixed limit
  ;; survives the early steps and trips on a later one.
  (let [g (compile-grammar ambiguous)
        data (ex-data-of (fn [] (parse g "aaaa" {:max-states 15})))]
    (is (= :corevector.parsers.derivative/state-limit-exceeded (:type data)))
    (is (= 2 (:step data)))
    (is (= 16 (:states-allocated data)))))

;; ── invalid-options (art/clz#179) ─────────────────────────────────────

(deftest malformed-option-maps-are-rejected
  (is (= {:type :corevector.parsers.derivative/invalid-options
          :reason :non-integer
          :option :max-states
          :value :lots}
         (ex-data-of (fn [] (parse (compile-grammar (terminal "a")) "a" {:max-states :lots})))))
  (is (= :non-positive
         (:reason (ex-data-of (fn [] (parse (compile-grammar (terminal "a")) "a" {:max-states 0}))))))
  (is (= {:type :corevector.parsers.derivative/invalid-options
          :reason :unknown-key
          :option :max-nodes
          :value 5}
         (ex-data-of (fn [] (parse (compile-grammar (terminal "a")) "a" {:max-nodes 5}))))))

(deftest an-options-argument-that-is-not-a-map-is-rejected
  ;; The closed `:reason` enum has no "not a map" member, so this reuses
  ;; `:unknown-key` and reports the whole argument as the offending option.
  (is (= {:type :corevector.parsers.derivative/invalid-options
          :reason :unknown-key
          :option nil}
         (ex-data-of (fn [] (parse (compile-grammar (terminal "a")) "a" nil)))))
  (is (= :unknown-key
         (:reason (ex-data-of (fn [] (parse (compile-grammar (terminal "a")) "a" 7)))))))

(deftest omitting-options-uses-the-default-limit
  (let [g (compile-grammar (terminal "a"))]
    (is (= {:tag :terminal :value "a"} (parse g "a")))
    (is (= {:tag :terminal :value "a"} (parse g "a" {})))
    (is (= {:tag :terminal :value "a"} (parse g "a" {:max-states 10000})))))

;; ── Long-literal gating (art/clz#182 §1/§6/§7, art/clz#198) ────────────
;;
;; art/clz#198 was decided release-1-blocking specifically because clz's old
;; StackOverflow on a long flat literal was an uncatchable process-abort, a
;; genuine cross-runtime divergence from bb/JVM's catchable state-limit
;; exception at the same boundary — not merely a shared resource limit
;; expressed as different numbers. These three cases are what makes that
;; block mechanically enforced rather than memory-dependent: if a future
;; regression reintroduces the O(n²) blowup, one of these fails loudly on
;; all three runtimes instead of silently StackOverflowing on clz alone.

(deftest a-literal-within-the-default-cap-accepts
  (let [s (apply str (repeat 20 "a"))
        g (compile-grammar (literal s))]
    (is (some? (parse g s)))))

(deftest a-literal-past-198s-old-crash-boundary-still-accepts
  ;; 50 scalars is well past #198's pre-fix ~30-40-char clz StackOverflow
  ;; boundary. Default :max-states (10000, per-step) is untouched here —
  ;; this proves the fix, not a raised cap.
  (let [s (apply str (repeat 50 "a"))
        g (compile-grammar (literal s))]
    (is (some? (parse g s)))))

(deftest a-literal-past-the-state-limit-throws-uniformly-never-a-stack-overflow
  ;; Same 50-scalar literal as above, past #198's old crash boundary, now
  ;; combined with a deliberately tight :max-states so it trips the limit
  ;; instead of accepting. Verified byte-identical across clz, bb, and
  ;; clojure -M: state-limit-exceeded at step 3, 21 states allocated —
  ;; never a StackOverflow on clz.
  (let [s (apply str (repeat 50 "a"))
        g (compile-grammar (literal s))
        data (ex-data-of (fn [] (parse g s {:max-states 20})))]
    (is (= :corevector.parsers.derivative/state-limit-exceeded (:type data)))
    (is (= 20 (:max-states data)))
    (is (= 21 (:states-allocated data)))
    (is (= 3 (:step data)))))

;; ── parse-stats (art/clz#195 §2) ────────────────────────────────────────

(deftest parse-stats-reports-acceptance-and-pool-growth
  (let [g (compile-grammar (literal "hello"))]
    (is (= {:accepted true :nodes-allocated 60 :input-length 5}
           (parse-stats g "hello")))
    (is (= {:accepted false :nodes-allocated 59 :input-length 5}
           (parse-stats g "hellx")))))

(deftest parse-stats-enforces-max-states-exactly-like-parse
  ;; art/clz#195's own finding: the prototype's parse-stats did NOT enforce
  ;; the cap, and that gap is part of what let clz#198 go undetected. This
  ;; pins that the shipped diagnostic shares parse's enforcement, not a
  ;; separate, potentially-forgotten check.
  (let [g (compile-grammar (literal "hello"))
        data (ex-data-of (fn [] (parse-stats g "hello" {:max-states 1})))]
    (is (= :corevector.parsers.derivative/state-limit-exceeded (:type data)))))

;; ── Cyclic pool graphs (art/clz#231) ──────────────────────────────────
;; `derive1` makes the derivative of a left-recursive nullable grammar a
;; cyclic pool graph on purpose (the `:pending`/`:alias` machinery exists
;; for exactly that). `delta` used to walk it as if it were a tree and
;; StackOverflowed on a ONE-scalar input, on bb and JVM alike — so this is
;; not the input-length axis of #198/#210 and not a stack-size artifact.
;;
;; These assert VERDICTS, not the absence of an overflow: catching the
;; overflow and yielding nil would turn `bbcc` below into a reject, and
;; that input must accept. Trees are checked for holes too — a guard that
;; bottoms out returning nil for a revisited node would otherwise ship a
;; tree with `:child nil` and still look green.

(defn- tree-holes
  "Seq of markers for nil/non-map nodes reachable in `t`."
  [t]
  (cond
    (nil? t) [:nil-node]
    (not (map? t)) [[:non-map t]]
    :else (concat (when (contains? t :child) (tree-holes (:child t)))
                  (mapcat tree-holes (:children t)))))

(def ^:private left-rec-nullable
  ;; S -> epsilon | S a*   — language is a*, grammar depth 4
  (recursive :S (choice (epsilon)
                        (sequence (reference :S)
                                  (zero-or-more (terminal "a"))))))

(deftest a-left-recursive-nullable-grammar-accepts-without-overflowing
  (let [g (compile-grammar left-rec-nullable)]
    (is (some? (parse g "")))
    (is (some? (parse g "a")))
    (is (some? (parse g "aa")))
    (is (some? (parse g "aaaa")))
    (is (nil? (parse g "b")))))

(deftest extraction-from-a-cyclic-pool-yields-a-hole-free-tree
  (let [g (compile-grammar left-rec-nullable)]
    (is (= [] (vec (tree-holes (parse g "a")))))
    (is (= :nonterminal (:tag (parse g "a"))))))

(deftest delta-called-mid-parse-reaches-a-verdict-on-both-answers
  ;; `derive-inner` calls `delta` mid-parse to build `:eps-tree` on the
  ;; nullable-left branches of `:sequence` and `:star-cons`, so before this
  ;; fix the throw landed on strings the grammar REJECTS as well as ones it
  ;; accepts — no verdict was reachable either way.
  ;; L(S) = bb(cc|b)*, so L(g) = (bb(cc|b)*)*.
  (let [g (compile-grammar
           (zero-or-more
            (recursive :S
                       (choice (sequence (terminal "b") (terminal "b"))
                               (sequence (reference :S)
                                         (zero-or-more
                                          (choice (sequence (terminal "c")
                                                            (terminal "c"))
                                                  (terminal "b"))))))))]
    (is (nil? (parse g "bbc")))
    (is (some? (parse g "bbcc")))
    (is (= [] (vec (tree-holes (parse g "bbcc")))))
    (is (nil? (parse g "bbccc")))))

(deftest branch-choice-stays-left-first-and-deterministic
  ;; The cycle fallback must not silently reorder branch preference: an
  ;; ambiguous nullable choice whose left branch is finite still reports
  ;; :left, and repeated parses agree.
  (let [g (compile-grammar (choice (epsilon) (zero-or-more (terminal "a"))))
        t (parse g "")]
    (is (= :left (:branch t)))
    (is (= t (parse g "")))))

(def ^:private resolve-id* #'corevector.parsers.derivative/resolve-id)

(deftest resolve-id-detects-alias-cycles-instead-of-spinning
  ;; The second hazard in art/clz#231. Unbounded `recur` through `:alias`
  ;; links is a loop, not an overflow, so an alias cycle HANGS — untestable
  ;; without a guard. Asserted here as a unit rather than only in the repro
  ;; script, which has to skip it on clz.
  (is (= :corevector.parsers.derivative/alias-cycle
         (:type (ex-data-of #(resolve-id* {1 [:alias 2] 2 [:alias 1]} 1)))))
  (is (= :corevector.parsers.derivative/alias-cycle
         (:type (ex-data-of #(resolve-id* {1 [:alias 1]} 1)))))
  ;; rho shape: a tail leading into a cycle, entered from outside it
  (is (= :corevector.parsers.derivative/alias-cycle
         (:type (ex-data-of #(resolve-id* {1 [:alias 2] 2 [:alias 3] 3 [:alias 2]} 1))))))

(deftest resolve-id-still-resolves-long-acyclic-chains
  ;; The guard must not turn a legitimately long chain into a false cycle.
  (let [n 5000
        pool (into {n [:epsilon]}
                   (map (fn [i] [i [:alias (inc i)]]))
                   (range n))]
    (is (= n (resolve-id* pool 0)))))

(deftest a-nullable-merge-inside-a-repetition-chain-still-extracts
  ;; Reaches the `:merge` branch point *inside* `delta-star-chain` with both
  ;; sides nullable — the site that had no fallback when first written.
  (let [g (compile-grammar
           (zero-or-more (sequence (terminal "a")
                                   (choice (terminal "a") (epsilon)))))]
    (doseq [s ["a" "aa" "aaa" "aaaa" "aaaaa"]]
      (is (some? (parse g s)) (str "should accept " (pr-str s)))
      (is (= [] (vec (tree-holes (parse g s)))) (str "hole-free tree for " (pr-str s))))
    (is (nil? (parse g "b")))
    ;; deterministic
    (is (= (parse g "aaa") (parse g "aaa")))))

(def ^:private delta-star-chain* #'corevector.parsers.derivative/delta-star-chain)

;; The backtracking added for the stage-7 finding is reached only when a
;; nullable `:merge` inside a repetition chain has a left branch that
;; actually cycles. No natural grammar found so far does that — the
;; reviewer could not construct one either — so the resume path is driven
;; here against synthetic pools, the same way the `resolve-id` guard is.
;; Without the alternatives stack both of these return `[:cycle 1]`.

(deftest chain-merge-backtracks-when-the-right-spine-cycles
  (let [state {:pool {1 [:merge 2 3]
                      2 [:star-cons 4 1]   ; spine returns to 1 -> cycle
                      3 [:zero-or-more 5]  ; the finite alternative
                      4 [:eps-tree {:tag :epsilon}]
                      5 [:terminal "a"]}
               :nullable {1 true 2 true 3 true 4 true 5 false}}]
    (is (= [:tree {:tag :zero-or-more :children []}]
           (delta-star-chain* state 1 #{})))))

(deftest chain-merge-backtracks-when-a-left-item-cycles
  (let [state {:pool {1 [:merge 2 3]
                      2 [:star-cons 6 7]   ; left ITEM cycles, not the spine
                      3 [:zero-or-more 5]
                      5 [:terminal "a"]
                      6 [:merge 1 1]       ; re-enters the active chain node
                      7 [:zero-or-more 5]}
               :nullable {1 true 2 true 3 true 5 false 6 true 7 true}}]
    (is (= [:tree {:tag :zero-or-more :children []}]
           (delta-star-chain* state 1 #{})))))

(deftest chain-reports-a-cycle-when-no-alternative-is-finite
  ;; The stack must not manufacture an answer: with every branch cycling,
  ;; the result is still a cycle, which an enclosing choice can act on.
  (let [state {:pool {1 [:merge 2 2]
                      2 [:star-cons 4 1]
                      4 [:eps-tree {:tag :epsilon}]}
               :nullable {1 true 2 true 4 true}}]
    (is (= :cycle (first (delta-star-chain* state 1 #{}))))))
