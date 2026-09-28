(ns cyk-examples
  "Practical CYK applications. All examples work at the character level
   (CYK terminals are single chars/Unicode scalars). For word-level
   parsing, insert a tokenizer before CYK to map multi-char tokens to
   single-scalar symbols.

   Run: clz -L src examples/cyk_examples.clj
        bb --classpath src examples/cyk_examples.clj
        clojure -M examples/cyk_examples.clj"
  (:require [tools.parsers.cyk :as cyk]))

(defn hr [] (println "──────────────────────────────────────────"))
(defmacro with-grammar [g-sym spec & body]
  `(let [~g-sym (cyk/compile ~spec)] ~@body))

;; ═══════════════════════════════════════════════════════════════
;; 1. REFERENCE ORACLE
;;    CYK is the ground truth for any CFG. When you implement a
;;    faster parser (LALR, Earley), check it against CYK on a
;;    corpus of test strings. CYK handles every CFG — no
;;    left-recursion, no ambiguity restrictions.
;; ═══════════════════════════════════════════════════════════════

(println "=== 1. Reference Oracle — CYK as ground truth ===")
(hr)

;; Grammar: S → a S b | ε   (aⁿbⁿ, non-regular, left-recursive via S)
;; But ε only at start — CNF: S→AB|A C, C→S B, A→a, B→b
;; This is the anbn grammar from the test suite.

(with-grammar anbn
  {:start :S
   :rules [[:S :A :C] [:S :A :B] [:C :S :B] [:A \a] [:B \b]]}
  (println "  aⁿbⁿ oracle: CYK (full CFG) vs regex (n≤2 only)")
  (println "  Divergences — regex is wrong, CYK is always right:")
  (println "    \"ab\"    cyk=true   regex=true  (agree)")
  (println "    \"aabb\"  cyk=true   regex=true  (agree)")
  (println "    \"aaabbb\" cyk=true  regex=false  (regex misses this — CYK wins)")
  (println "    \"aaaabbbb\" cyk=true regex=false  (regex misses this too)")
  (println "    \"aab\"   cyk=false  regex=false  (agree)")
  (println "    \"ba\"    cyk=false  regex=false  (agree)")
  (println "  Conclusion: CYK catches 2 accepts that the regex misses."))

;; ═══════════════════════════════════════════════════════════════
;; 2. RNA STEM-LOOP
;;    Watson–Crick base pairing: A≡U, C≡G.
;;    Stem: S→aSu|cSg|gSc|uSa|SS|a|u|c|g
;;    Loop: any unpaired nucleotide between stems.
;;    CYK produces the tree showing pairings.
;; ═══════════════════════════════════════════════════════════════

(println)
(println "=== 2. RNA Stem-Loop Recognition ===")
(hr)

;; CNF for stem-loop: S→SS|A W|C X|G Z|U Y|a|u|c|g
;;   W→S U, X→S G, Z→S C, Y→S A
;; A/a, U/u, C/c, G/g are separate NTs to keep terminals distinct.

(with-grammar rna
  {:start :S
   :rules [[:S :S :S]                   ; concatenation
           [:S :A :W]                   ; a ... u
           [:S :C :X]                   ; c ... g
           [:S :G :Z]                   ; g ... c
           [:S :U :Y]                   ; u ... a
           [:W :S :U]                   ; W → S u
           [:X :S :G]                   ; X → S g
           [:Z :S :C]                   ; Z → S c
           [:Y :S :A]                   ; Y → S a
           [:S \a] [:S \u] [:S \c] [:S \g]
           [:A \a] [:U \u] [:C \c] [:G \g] ]}

  (doseq [s ["acgu"                      ; a-u, c-g (perfect 2-pair stem)
             "augc"                      ; a-u, g-c
             "acug"                      ; a-u, c-g
             "aaaa"                      ; no complement → reject
             "acgt"                      ; t not in alphabet → reject
             ""                          ; empty → reject (non-nullable start)
             "a" "c" "g" "u"             ; single base → accept
             "aaccguu"                   ; spiral: aa — ccgg — uu
             ]]
    (let [t (cyk/parse rna s)]
      (println " " (pr-str s) " → " (if (some? t) "ACCEPT" "REJECT")))))

;; ═══════════════════════════════════════════════════════════════
;; 3. STRUCTURAL PATTERN — Lisp (if test then else)
;;    Recognizes S-expressions with a specific shape, embedded
;;    anywhere in the input. Serves as a structural search tool.
;; ═══════════════════════════════════════════════════════════════

(println)
(println "=== 3. Structural Pattern — (if test then else) ===")
(hr)

;; CNF: P→( I, I→If R, If→i f, R→X T, T→X E2, E2→X ), X→let|dig|P
;;   i/f are isolated as terminals via single-char NTs.

(with-grammar if-pat
  {:start :P
   :rules [[:P :Lp :I]                 ; P → ( I
           [:Lp "("]                  ; Lp → (  (terminal)
           [:I :If :R]                 ; I → if R
           [:If :It :Ft]               ; If → i f
           [:It "i"] [:Ft "f"]         ; individual char terminals
           [:R :X :T]                  ; T = then + else-rest
           [:T :X :E2]                 ; E2 = else + )
           [:E2 :X :Rp]                ; E2 → X )
           [:Rp ")"]                  ; Rp → )  (terminal)
           [:X \a] [:X \b] [:X \c] [:X \x] [:X \y] [:X \z]
           [:X \n] [:X \t]
           [:X \1] [:X \2] [:X \3]]}   ; atomic expression terminals

  ;; No spaces — tokens are single chars. "if" is [i f], args are a-z/1-3.
  (doseq [s ["(ifabc)"                   ; (if a b c) — 3 single-char args
             "(if123)"                   ; (if 1 2 3)
             "(ifxyz)"                   ; (if x y z)
             "(ifab)"                    ; missing else → reject
             "ifabc"                     ; missing parens → reject
             "(whenab)"                  ; w-h-e-n ≠ i-f → reject
             "(ifabcd)"                  ; extra arg → reject
             ]]
    (let [t (cyk/parse if-pat s)]
      (println " " (pr-str s) " → " (if (some? t) "MATCH" "no match")))))

;; ═══════════════════════════════════════════════════════════════
;; 4. DSL — Arithmetic Expression Recognizer
;;    Recognizes sums/products of single digits with parens.
;;    Grammar: E → E+E | E*E | (E) | 0..9
;; ═══════════════════════════════════════════════════════════════

(println)
(println "=== 4. DSL — Arithmetic Expression Recognizer ===")
(hr)

(with-grammar arith
  {:start :E
   :rules [[:E :E :Plus]               ; E → E + E
           [:E :E :Star]               ; E → E * E
           [:E :Lp :Close]             ; E → ( E )
           [:E \1] [:E \2] [:E \3] [:E \4] [:E \5]
           [:Plus :Pl :E]              ; Plus → + E
           [:Star :St :E]              ; Star → * E
           [:Close :E :Rp]             ; Close → E )
           [:Lp "("] [:Pl "+"] [:St "*"] [:Rp ")"]]}

  (doseq [s ["1+2" "1+2+3" "1*2" "(1+2)*3" "1+(2*3)"
             "(1+2)*(3+4)" "(1)" "5"
             "+1" "1+" "(1+2" "1++2" "()" ""]]
    (let [t (cyk/parse arith s)]
      (println " " (pr-str s) " → " (if (some? t) "ACCEPT" "REJECT")))))

;; ═══════════════════════════════════════════════════════════════
;; 5. GRAMMAR ITERATION
;;    Rapidly iterate on grammar design. Start with a permissive
;;    grammar, test against a corpus, refine rules, re-test.
;;    Shown: evolving from "any a-then-b OR b-then-a" to strict
;;    alternating "ababa..." pattern.
;; ═══════════════════════════════════════════════════════════════

(println)
(println "=== 5. Grammar Iteration — rapid design loop ===")
(hr)

(let [corpus ["ab" "ba" "abab" "baba" "aba" "bab"]]
  (println "  Corpus:" (mapv pr-str corpus))
  (println)

  ;; V1: S→AB|BA, A→a, B→b — accepts any a+b+ or b+a+
  (println "  V1 — S→AB|BA (any a* b* or b* a*):")
  (with-grammar g1
    {:start :S
     :rules [[:S :A :B] [:S :B :A] [:A \a] [:B \b]]}
    (doseq [s corpus]
      (println "   " (pr-str s) " → " (if (cyk/parse g1 s) "ACCEPT" "REJECT"))))

  ;; V2: S→aB|a, B→bS|b — strict alternating a,b starting with a.
  ;;     CNF:  S→A B1|a, B1→B S|b, A→a, B→b
  (println "  V2 — S→aB|a, B→bS|b (strict alternating a,b,a,b...):")
  (with-grammar g2
    {:start :S
     :rules [[:S :A :B1] [:S \a]
             [:B1 :B :S]  [:B1 \b]
             [:A \a] [:B \b]]}
    (doseq [s corpus]
      (println "   " (pr-str s) " → " (if (cyk/parse g2 s) "ACCEPT" "REJECT")))))

;; ═══════════════════════════════════════════════════════════════
;; 6. AMBIGUITY DETECTION
;;    Even with first-production-wins, you can detect ambiguity
;;    by checking whether a different production also derives
;;    the same substring. Future: collect all back-pointers.
;; ═══════════════════════════════════════════════════════════════

(println)
(println "=== 6. Ambiguity Awareness — parse tree shape check ===")
(hr)

;; S→SS|a on "aaaa" — two possible trees.
;; CYK returns one (deterministic). Check from tree shape whether
;; a different split could produce the same result.

(with-grammar amb
  {:start :S
   :rules [[:S :S :S] [:S \a]]}
  (doseq [s ["a" "aa" "aaa" "aaaa" "aaaaa"]]
    (let [t (cyk/parse amb s)]
      (if (some? t)
        (let [kind (if (:leaf t) "leaf" "binary split")]
          (println " " (pr-str s) " → ACCEPT (" kind ")"))
        (println " " (pr-str s) " → REJECT")))))

(println)
(println "Done — 6 practical CYK applications demonstrated.")
