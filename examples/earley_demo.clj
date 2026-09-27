(ns earley-demo
  "Run: clz -L src -L examples examples/earley_demo.clj
        bb --classpath src:examples examples/earley_demo.clj
        clojure -Sdeps '{:paths [\"src\" \"examples\"]}' -M examples/earley_demo.clj"
  (:require [tools.parsers.earley :as e]
            [earley-examples :as ex]))

(defn- show [label grammar inputs]
  (println)
  (println "===" label "===")
  (let [g (e/compile-grammar grammar)]
    (doseq [in inputs]
      (let [tree (e/parse-grammar g in)]
        (println (format "  %-10s => %s"
                         (pr-str in)
                         (if (nil? tree) "REJECT" (pr-str tree))))))))

(show "arith (left recursion + precedence)" ex/arith ["x" "x+x" "x+x*x" "(x+x)*x" "x+"])
(show "balanced parens (ε + right recursion)" ex/balanced-parens ["" "()" "(()())" "(()"])
(show "ambiguous S->S S | a (one deterministic tree)" ex/ambiguous-aaa ["a" "aaa"])
(show "nullable in the middle" ex/nullable-middle ["b" "ab"])
(show "aⁿbⁿ" ex/anbn ["" "ab" "aabb" "aab"])
