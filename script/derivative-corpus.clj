;; Regression gate: replay a fixed corpus of generated grammars against the
;; derivative engine. Each entry pins accept/reject for a handful of probes,
;; as agreed by four independent parsers (Earley, CYK, LL(1), LALR(1)).
;;
;; Provenance: the cross-engine fuzzer at ~/projects/kolmogorov-bench. It is
;; what found the cyclic-`delta` StackOverflow on nullable left-recursive
;; grammars (art/clz#231; test/fixtures/derivative-corpus-delta-cycle.md),
;; which no unit test caught. Deterministic — no generation happens here.
;;
;;   clojure -M script/derivative-corpus.clj [corpus.edn]
;;   bb -cp src script/derivative-corpus.clj [corpus.edn]
;;   clz -L src script/derivative-corpus.clj [corpus.edn]
;;
;; Exits 1 on any compile failure or accept/reject mismatch.
(require '[tools.parsers.derivative :as d]
         '[clojure.edn :as edn])

(def corpus
  (edn/read-string (slurp (or (first *command-line-args*)
                              "test/fixtures/derivative-corpus.edn"))))

(def result
  (reduce
   (fn [acc {:keys [seed grammar probes]}]
     (let [compiled (try (d/compile-grammar grammar)
                         (catch Throwable e {:error (or (ex-data e) (str (class e)))}))]
       (if (:error compiled)
         (do (println "COMPILE FAILED seed" seed (pr-str (:error compiled)))
             (update acc :compile-failures inc))
         (reduce
          (fn [a {:keys [input accept]}]
            (let [tree (try (d/parse compiled input)
                            (catch Throwable _ ::threw))
                  got (cond (= tree ::threw) ::threw
                            (nil? tree) false
                            :else true)]
              (if (= got accept)
                (update a :ok inc)
                (do (println "MISMATCH seed" seed "input" (pr-str input)
                             "engine" got "expected" accept)
                    (update a :mismatches inc)))))
          (update acc :compiled inc)
          probes))))
   {:compiled 0 :compile-failures 0 :ok 0 :mismatches 0}
   corpus))

(println (format "grammars compiled: %d / %d, probes agreeing: %d, compile failures: %d, mismatches: %d"
                 (:compiled result) (count corpus) (:ok result)
                 (:compile-failures result) (:mismatches result)))
(when (or (pos? (:compile-failures result)) (pos? (:mismatches result))
          (zero? (:ok result)))
  (System/exit 1))
