(ns cyk-demo
  "Demonstrates tools.parsers.cyk — the CYK parser for CNF grammars.

   Run: clz -L src examples/cyk_demo.clj
        bb --classpath src examples/cyk_demo.clj
        clojure -M examples/cyk_demo.clj"
  (:require [tools.parsers.cyk :as cyk]))

(defn put-line [& xs]
  (apply println xs))

(defn hr [] (put-line "──────────────────────────────────────────"))

;; ── helpers ──────────────────────────────────────────────────

(defn show-tree [t indent]
  (let [pad (apply str (repeat indent "  "))]
    (if (contains? t :leaf)
      (put-line pad "└ " (:nt t) " → " (pr-str (:leaf t)))
      (do
        (put-line pad (:nt t))
        (doseq [c (:children t)]
          (show-tree c (+ indent 1)))))))

(defn demo-grammar [label spec inputs]
  (hr)
  (put-line label)
  (put-line "Rules:" (pr-str (:rules spec)))
  (let [g (cyk/compile spec)]
    (doseq [s inputs]
      (let [t (cyk/parse g s)]
        (if (nil? t)
          (put-line "  \"" s "\"  →  REJECT")
          (do
            (put-line "  \"" s "\"  →  ACCEPT")
            (show-tree t 1)))))))

(defn demo-error [label spec]
  (hr)
  (put-line label)
  (put-line "Rules:" (pr-str (:rules spec)))
  (try
    (cyk/compile spec)
    (put-line "  ERROR: expected throw, got compile success")
    (catch Exception e
      (put-line "  ✗ " (ex-message e)))))

;; ── Balanced parentheses (ε-free CNF) ────────────────────────

(demo-grammar
  "Balanced parentheses (ε-free CNF)"
  {:start :S
   :rules [[:S :S :S]              ; S → S S
           [:S :L :X]              ; S → L X
           [:S :L :R]              ; S → L R   (base: n=1)
           [:X :S :R]              ; X → S R
           [:L "("]                ; L → (
           [:R ")"]]}              ; R → )
  ["()" "(())" "()()" "(()())" "((()))"
   "(" "(()" ")(" "())"])

;; ── aⁿbⁿ ─────────────────────────────────────────────────────

(demo-grammar
  "aⁿbⁿ (n ≥ 1)"
  {:start :S
   :rules [[:S :A :C]              ; S → A C
           [:S :A :B]              ; S → A B   (base: n=1)
           [:C :S :B]              ; C → S B
           [:A \a]
           [:B \b]]}
  ["ab" "aabb" "aaabbb" "aaaabbbb"
   "aab" "abb" "ba" "a" "b" ""])

;; ── Empty string via nullable start ───────────────────────────

(demo-grammar
  "Empty-string accept (S → ε)"
  {:start :S
   :rules [[:S]                    ; S → ε   (start only)
           [:A \a]]}               ; A → a   (unreachable from S)
  ["" "a"])

;; ── Ambiguous (returns one tree) ──────────────────────────────

(demo-grammar
  "Ambiguous — S→SS|a on \"aaa\" (one of two parses, deterministic)"
  {:start :S
   :rules [[:S :S :S]
           [:S \a]]}
  ["aaa" "aaaa" "aaaaa"])

;; ── 1-char string terminals work too ─────────────────────────

(demo-grammar
  "Terminals as 1-char strings (λ, μ)"
  {:start :S
   :rules [[:S :A :A]
           [:A "λ"]
           [:A "μ"]]}
  ["λλ" "μμ" "λμ" "μλ" "λ" ""])

;; ── CNF validation errors ────────────────────────────────────

(put-line)
(put-line "=== CNF Validation Errors ===")

(demo-error
  "Unit rule A→B"
  {:start :S :rules [[:S :A] [:A \a]]})

(demo-error
  "Binary rule with terminal in RHS"
  {:start :S :rules [[:S :A \c] [:A \a]]})

(demo-error
  "RHS longer than 2 symbols"
  {:start :S :rules [[:S :A :B :C] [:A \a]]})

(demo-error
  "ε-production not at start"
  {:start :S :rules [[:A]]})

(demo-error
  "Nullable start on RHS"
  {:start :S :rules [[:S] [:S :S :S] [:A \a]]})

(demo-error
  "Empty production"
  {:start :S :rules [[] [:A \a]]})

(hr)
(put-line "Done — all demos complete.")
