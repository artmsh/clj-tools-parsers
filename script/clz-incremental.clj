;; clz leg for the optional derivative-incremental suite.
;;
;; A script, not `clz test`: the latter ignores `-L` and resolves requires
;; from the current working directory only (art/clz#328), so it cannot see
;; the sibling corevector-incremental checkout. Script mode honours `-L`.
(require 'clojure.test 'tools.parsers.derivative-incremental-test)
(let [{:keys [fail error]} (clojure.test/run-tests 'tools.parsers.derivative-incremental-test)]
  (when (pos? (+ fail error))
    (throw (ex-info "clz: derivative-incremental suite failed" {:fail fail :error error}))))
