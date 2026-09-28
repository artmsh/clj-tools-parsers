;; tools.parsers.lalr table-generation demo
;;
;; Run from the repo root on any host:
;;   clojure -M -i examples/lalr_table_demo.clj
;;   bb --classpath src examples/lalr_table_demo.clj
;;   clz -L src examples/lalr_table_demo.clj
;;
;; V1 builds grammar metadata, FIRST/FOLLOW sets, LR(0) states, and
;; SLR-style action/goto tables. It does not include a runtime parse driver.

(require '[tools.parsers.lalr :as lalr])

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
