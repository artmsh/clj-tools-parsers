(ns earley-examples
  "Example grammars for tools.parsers.earley, shared by earley_demo.clj."
  (:require [tools.parsers.earley :as e]))

;; Arithmetic with precedence — the canonical "why Earley": left recursion the
;; derivative/CYK paths can't take directly.  E→E+T|T  T→T*F|F  F→(E)|x
;; (Parens use the string-terminal sugar "(" / ")"; the char literals \( and \)
;;  mean the same terminal.)
(def arith
  {:start :E
   :rules {:E [[:E \+ :T] [:T]]
           :T [[:T \* :F] [:F]]
           :F [["(" :E ")"] [\x]]}})

;; Balanced parens — ε + right recursion.  S→ε | ( S ) S
(def balanced-parens
  {:start :S
   :rules {:S [[] ["(" :S ")" :S]]}})

;; Ambiguous — one deterministic tree.  S→S S | a
(def ambiguous-aaa
  {:start :S
   :rules {:S [[:S :S] [\a]]}})

;; ε in the middle.  S→A B  A→ε|a  B→b
(def nullable-middle
  {:start :S
   :rules {:S [[:A :B]] :A [[] [\a]] :B [[\b]]}})

;; aⁿbⁿ — classic non-regular CFG.  S→a S b | ε
(def anbn
  {:start :S
   :rules {:S [[\a :S \b] []]}})

;; One-shot convenience: compile, then parse.
(defn run [grammar input]
  (e/parse-grammar (e/compile-grammar grammar) input))
