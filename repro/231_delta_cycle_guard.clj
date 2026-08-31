;; Reproducer for art/clz#231 — `delta` / `resolve-id` walk the cyclic pool
;; graph `derive1` deliberately builds, with no cycle guard, so a
;; left-recursive nullable grammar StackOverflows on a one-scalar input.
;;
;; Run:  bb -cp src repro/231_delta_cycle_guard.clj
;;       clojure -Sdeps '{:paths ["src"]}' -M repro/231_delta_cycle_guard.clj
;;       clz -L src repro/231_delta_cycle_guard.clj --skip-hang-probe
;;
;; `--skip-hang-probe` drops the resolve-id alias-cycle check. That check
;; detects a hang, so it needs a `deref` timeout that preempts a running
;; thread; clz's does not preempt a tight loop, so the probe would wedge
;; there rather than report. Everything else runs on all three runtimes.
;;
;; Exit codes
;;   0  every expectation met — #231 does not reproduce (fixed)
;;   1  at least one expectation failed — #231 reproduces
;;   2  harness/control failure — the reproducer itself is not trustworthy
;;
;; The expectations are deliberately *verdicts*, not "no StackOverflowError".
;; Catching the overflow and returning nil would turn `g2 "bbcc"` into a
;; reject; that case must ACCEPT, so a swallow-the-error stub still fails
;; this script.

(require '[corevector.parsers.derivative :as d])

(def ^:private public-tags
  #{:epsilon :terminal :sequence :choice :zero-or-more :nonterminal})

(defn- tree-violations
  "Seq of tags in `t` outside the public parse-tree contract (art/clz#176).
   A cycle sentinel leaking into the output is a failure, not a fix."
  [t]
  (when (map? t)
    (concat (when-not (contains? public-tags (:tag t)) [(:tag t)])
            (mapcat tree-violations (:children t))
            (tree-violations (:child t)))))

(defn- probe
  "=> :accept / :reject / :overflow / [:throw msg] / [:bad-tree tags]"
  [compiled s]
  (try
    (if-let [t (d/parse compiled s)]
      (let [bad (seq (tree-violations t))]
        (if bad [:bad-tree (vec bad)] :accept))
      :reject)
    (catch StackOverflowError _ :overflow)
    (catch Throwable e [:throw (str (class e) ": " (ex-message e))])))

(def ^:private skip-hang-probe?
  (contains? (set *command-line-args*) "--skip-hang-probe"))

(def ^:private failures (atom []))
(def ^:private control-failures (atom []))

(defn- expect [sink label compiled s want]
  (let [got (probe compiled s)]
    (println (format "  %-46s %-8s got %s" label (pr-str s) (pr-str got)))
    (when-not (= got want)
      (swap! sink conj (format "%s %s: want %s, got %s"
                               label (pr-str s) (pr-str want) (pr-str got))))))

;; ── Control ───────────────────────────────────────────────────────────
;; A *right*-recursive nullable grammar for the same language `a*`, and a
;; plain star. Neither makes the derivative pool cyclic. If these fail, the
;; engine is broken in some broader way and this script proves nothing
;; about #231 specifically → exit 2.

(println "# control: non-left-recursive grammars for the same language")
(let [right-rec (d/compile-grammar
                 [:recursive :S
                  [:choice [:epsilon]
                   [:sequence [:terminal "a"] [:reference :S]]]])
      star (d/compile-grammar [:zero-or-more [:terminal "a"]])]
  (expect control-failures "right-recursive S -> eps | a S" right-rec "" :accept)
  (expect control-failures "right-recursive S -> eps | a S" right-rec "a" :accept)
  (expect control-failures "right-recursive S -> eps | a S" right-rec "aaaa" :accept)
  (expect control-failures "right-recursive S -> eps | a S" right-rec "b" :reject)
  (expect control-failures "plain a*" star "aaaa" :accept)
  (expect control-failures "plain a*" star "b" :reject))

;; ── Subject ───────────────────────────────────────────────────────────

(println "\n# subject g1: S -> epsilon | S a*   (ticket's minimal grammar)")
(let [g1 (d/compile-grammar
          [:recursive :S
           [:choice [:epsilon]
            [:sequence [:reference :S] [:zero-or-more [:terminal "a"]]]]])]
  (expect failures "g1" g1 "" :accept)
  (expect failures "g1" g1 "a" :accept)
  (expect failures "g1" g1 "aa" :accept)
  (expect failures "g1" g1 "aaaa" :accept)
  (expect failures "g1" g1 "b" :reject))

;; `delta` is called mid-parse by `derive-inner` to build `:eps-tree` on the
;; nullable-left branches of `:sequence` and `:star-cons`, so the overflow
;; lands before any verdict exists — on strings the grammar accepts AND on
;; strings it rejects.
(println "\n# subject g2: mid-parse delta — overflow before a verdict exists")
(let [g2 (d/compile-grammar
          [:zero-or-more
           [:recursive :S
            [:choice [:sequence [:terminal "b"] [:terminal "b"]]
             [:sequence [:reference :S]
              [:zero-or-more [:choice [:sequence [:terminal "c"] [:terminal "c"]]
                              [:terminal "b"]]]]]]])]
  (expect failures "g2" g2 "bbc" :reject)
  ;; The discriminator against a catch-StackOverflowError-and-return-nil
  ;; stub: this input must ACCEPT.
  (expect failures "g2 (must ACCEPT)" g2 "bbcc" :accept)
  (expect failures "g2" g2 "bbccc" :reject))

;; ── Latent second hazard: resolve-id alias cycle ──────────────────────
;; `resolve-id` follows `:alias` links with unbounded `recur` and no visited
;; set. It is not reachable from the public API today, so this is probed
;; directly against a synthetic pool, under a timeout — an alias loop hangs
;; rather than overflowing. Reported as its own expectation.

(println "\n# subject: resolve-id on a cyclic alias component")
(if skip-hang-probe?
  (println "  skipped (--skip-hang-probe)")
  (let [resolve-id (resolve 'corevector.parsers.derivative/resolve-id)]
  (if-not resolve-id
    (do (println "  resolve-id not resolvable — cannot probe")
        (swap! control-failures conj "resolve-id var not found"))
    (let [pool {1 [:alias 2] 2 [:alias 1]}
          got (deref (future (try (resolve-id pool 1)
                                  (catch Throwable e [:throw (ex-message e)])))
                     2000 :hang)]
      (println "  alias cycle {1 -> 2, 2 -> 1}, resolve-id 1  got" (pr-str got))
      (when (= got :hang)
        (swap! failures conj "resolve-id: alias cycle hangs (no visited set)"))))))

;; ── Verdict ───────────────────────────────────────────────────────────

(println)
(cond
  (seq @control-failures)
  (do (println "CONTROL FAILED — reproducer not trustworthy:")
      (doseq [f @control-failures] (println "  -" f))
      (System/exit 2))

  (seq @failures)
  (do (println "BUG: clz#231 reproduces —" (count @failures) "failed expectation(s):")
      (doseq [f @failures] (println "  -" f))
      (System/exit 1))

  :else
  (do (println "OK: clz#231 does not reproduce — all expectations met")
      (System/exit 0)))
