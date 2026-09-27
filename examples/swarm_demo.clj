(ns swarm-demo
  "Manual-run exploratory swarm-testing campaign over
   tools.parsers.{earley,cyk,llk}. Not part of the test suite — bigger,
   unbounded, meant for local ad hoc runs.

   Run: clz -L src examples/swarm_demo.clj
        bb --classpath src examples/swarm_demo.clj
        clojure -M examples/swarm_demo.clj"
  (:require [tools.parsers.swarm :as swarm]))

(def rounds 10)
(def grammars-per-round 30)
(def inputs-per-grammar 8)

(println "=== Swarm testing: tools.parsers.{earley,cyk,llk} ===")
(println (str rounds " rounds x " grammars-per-round " grammars x " inputs-per-grammar " inputs"))
(println)

(def all-divergences (atom []))

(dotimes [i rounds]
  (let [round (swarm/swarm-round! grammars-per-round inputs-per-grammar)
        n (count (:divergences round))]
    (println (str "round " (inc i) "  features=" (:features round) "  divergences=" n))
    (when (pos? n)
      (swap! all-divergences into (:divergences round)))))

(println)
(if (empty? @all-divergences)
  (println "No divergences found across" (* rounds grammars-per-round) "grammars.")
  (do
    (println (count @all-divergences) "TOTAL DIVERGENCES — repro below, file each as an issue:")
    (doseq [d @all-divergences]
      (println "----")
      (println "grammar (canonical):" (:grammar d))
      (println "grammar (cyk shape):" (swarm/render-cyk (:grammar d)))
      (println "grammar (map shape):" (swarm/render-map-shape (:grammar d)))
      (println "input:" (pr-str (:input d)))
      (println "results:" (:results d)))))
