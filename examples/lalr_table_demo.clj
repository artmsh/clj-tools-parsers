;; clz.parsing.lalr table-generation demo
;;
;; Reference only — clz.parsing.lalr is a clz-language builtin
;; (src/clz/parsing/lalr.clj in the clz repo, embedded in its compiler), not
;; part of this repo's src/corevector/parsers/* (packrat, derivative,
;; unicode). This file does not run against this repo's code; it's kept here
;; as a worked example of an SLR/LALR table-generation API shape, moved over
;; from clz's examples/lalr_table_demo.clj.
;;
;; Original run instructions (clz repo): ./zig-out/bin/clz examples/lalr_table_demo.clj
;;
;; V1 builds grammar metadata, FIRST/FOLLOW sets, LR(0) states, and
;; SLR-style action/goto tables. It does not include a runtime parse driver.

(require '[clz.parsing.lalr :as lalr])

(def expr-grammar
  {:start :expr
   :productions [{:lhs :expr :rhs [:term :expr-tail]}
                 {:lhs :expr-tail :rhs [:plus :term :expr-tail]}
                 {:lhs :expr-tail :rhs []}
                 {:lhs :term :rhs [:num]}]})

(def expr-table (lalr/build-table expr-grammar))

(println "Expression grammar")
(println "  nonterminals:" (:nonterminals (:grammar expr-table)))
(println "  terminals:" (:terminals (:grammar expr-table)))
(println "  FIRST(:expr-tail):" (get (:first expr-table) :expr-tail))
(println "  FOLLOW(:term):" (get (:follow expr-table) :term))
(println "  state count:" (count (:states expr-table)))
(println "  conflict count:" (count (:conflicts expr-table)))
(println "  action[0,:num]:" (get (:action expr-table) [0 :num]))
(println "  goto[0,:expr]:" (get (:goto expr-table) [0 :expr]))

(def ambiguous-grammar
  {:start :s
   :productions [{:lhs :s :rhs [:s :s]}
                 {:lhs :s :rhs [:a]}]})

(def ambiguous-table (lalr/build-table ambiguous-grammar))

(println)
(println "Ambiguous grammar")
(println "  conflict count:" (count (:conflicts ambiguous-table)))
(println "  first conflict:" (first (:conflicts ambiguous-table)))
