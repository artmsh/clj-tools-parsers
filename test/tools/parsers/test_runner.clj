(ns tools.parsers.test-runner
  "Entry point for `clojure -M:test` and `bb test`. clz runs the same files
   through its own `clz test` runner, so there are no per-runtime test shims."
  (:require [clojure.test :as t]
            tools.parsers-scaffold-test
            tools.parsers.derivative-test
            tools.parsers.packrat-test
            tools.parsers.cyk-test
            tools.parsers.earley-test
            tools.parsers.llk-test
            tools.parsers.swarm-test
            tools.parsers.lalr-test
            tools.parsers.combinators-test))

(def suites
  ['tools.parsers-scaffold-test
   'tools.parsers.derivative-test
   'tools.parsers.packrat-test
   'tools.parsers.cyk-test
   'tools.parsers.earley-test
   'tools.parsers.llk-test
   'tools.parsers.swarm-test
   'tools.parsers.lalr-test
   'tools.parsers.combinators-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests suites)]
    (System/exit (if (pos? (+ fail error)) 1 0))))
