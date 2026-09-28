(ns tools.parsers.incremental-runner
  "Entry point for the optional-dependency suite: `clojure -M:incremental`,
   `bb incremental`, and the clz leg in `script/test-all.sh`.

   Separate from `tools.parsers.test-runner` on purpose: that runner is loaded
   by every leg, and a suite needing corevector-incremental on the classpath
   cannot be required from there without failing every checkout that lacks
   the sibling library. `script/test-all.sh` skips this leg when it is absent."
  (:require [clojure.test :as t]
            tools.parsers.derivative-incremental-test))

(def suites ['tools.parsers.derivative-incremental-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests suites)]
    (System/exit (if (pos? (+ fail error)) 1 0))))
