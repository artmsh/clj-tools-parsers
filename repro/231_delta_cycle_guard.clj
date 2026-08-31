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
  "Seq of contract violations in `t` (art/clz#176): tags outside the public
   set, and — just as important — holes.

   A cycle guard that bottoms out by returning `nil` for a revisited node is
   a plausible implementation shape, and it ships trees with `:child nil`.
   An earlier version of this walk was `(when (map? t) …)`, so it recursed
   into nothing on a nil child and reported zero violations: a nil-holed
   tree scored a clean `:accept`. Holes are now named explicitly."
  [t]
  (cond
    (nil? t)     [:nil-node]
    (not (map? t)) [[:non-map t]]
    :else
    (concat (when-not (contains? public-tags (:tag t)) [(:tag t)])
            (when (contains? t :child) (tree-violations (:child t)))
            (mapcat tree-violations (:children t)))))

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

;; Portable process exit. clz has no `System/exit` — it spells it `sys/exit`
;; — and this script's whole contract is its exit code. Pre-fix the defect
;; masked the gap: clz's uncatchable StackOverflow aborted the run before
;; any exit call was reached, so the omission only surfaced once the engine
;; was fixed and clz first ran to completion.
(defn- exit! [code]
  ;; Built through `eval`/`read-string` rather than written literally,
  ;; because a bare `sys/exit` form fails to compile on the JVM and clz's
  ;; `resolve` does not find its builtins — so neither a direct call nor a
  ;; `resolve` probe works portably. On clz this evaluates to the builtin
  ;; and exits; everywhere else it throws and falls through.
  (try ((eval (read-string "sys/exit")) code)
       (catch Throwable _ (System/exit code))))

(def ^:private failures (atom []))
(def ^:private control-failures (atom []))

(defn- expect [sink label compiled s want]
  (let [got (probe compiled s)]
    (println (format "  %-46s %-8s got %s" label (pr-str s) (pr-str got)))
    (when-not (= got want)
      ;; A structured `ex-info` is NOT the #231 signature — #231 is an
      ;; overflow/hang. The engine's own errors (`state-limit-exceeded` from
      ;; the untuned 10000 default, `invalid-grammar`, …) mean this script
      ;; is measuring something other than the bug, so they route to the
      ;; control sink (exit 2, "not trustworthy") rather than being counted
      ;; as a reproduction.
      (swap! (if (and (vector? got) (= (first got) :throw)) control-failures sink)
             conj (format "%s %s: want %s, got %s"
                          label (pr-str s) (pr-str want) (pr-str got))))))

;; ── Control ───────────────────────────────────────────────────────────
;; A *right*-recursive nullable grammar for the same language `a*`, and a
;; plain star.
;;
;; NOT because their pools are acyclic — an earlier version of this comment
;; claimed that and was wrong. EVERY compiled recursive grammar has a cyclic
;; pool: the `:reference` -> `:recursive` back-edge. What separates these
;; from the subject is narrower and is the thing that actually matters:
;; whether a cycle falls on `delta`'s own traversal path. Measured by
;; replicating delta's exact branch selection and looking for a repeat on
;; the current DFS path:
;;
;;   control right-rec  ""/"a"/"aaaa"  ->  no cycle on delta's path
;;   control star       "aaaa"         ->  no cycle on delta's path
;;   subject g1         ""             ->  no cycle on delta's path
;;   subject g1         "a"            ->  [21 20 19 12 21]   <- the bug
;;
;; So the control tests the absence of the same hazard on the same walk, not
;; merely an easier grammar. If the control fails, the engine is broken in
;; some broader way and this script proves nothing about #231 → exit 2.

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
(let [resolve-id (resolve 'corevector.parsers.derivative/resolve-id)]
  (cond
    skip-hang-probe?
    (println "  skipped (--skip-hang-probe)")

    ;; SKIP, not a failure. Threading a visited set through `resolve-id` may
    ;; reasonably rename or inline it, and the oracle must be coupled to the
    ;; engine's behaviour rather than to a private symbol's spelling. Routing
    ;; this to `control-failures` (exit 2) would let a legitimate fix read as
    ;; "reproducer not trustworthy". Loud, but non-gating.
    (nil? resolve-id)
    (println "  NOTE: resolve-id no longer resolvable — probe SKIPPED. If the"
             "fix renamed or inlined it, confirm the alias-cycle guard by"
             "other means.")

    :else
    (let [pool {1 [:alias 2] 2 [:alias 1]}
          got (deref (future (try (resolve-id pool 1)
                                  (catch Throwable e [:throw (ex-message e)])))
                     2000 :hang)]
      (println "  alias cycle {1 -> 2, 2 -> 1}, resolve-id 1  got" (pr-str got))
      (when (= got :hang)
        (swap! failures conj "resolve-id: alias cycle hangs (no visited set)")))))

;; ── Verdict ───────────────────────────────────────────────────────────

(println)
(cond
  (seq @control-failures)
  (do (println "CONTROL FAILED — reproducer not trustworthy:")
      (doseq [f @control-failures] (println "  -" f))
      (exit! 2))

  (seq @failures)
  (do (println "BUG: clz#231 reproduces —" (count @failures) "failed expectation(s):")
      (doseq [f @failures] (println "  -" f))
      (exit! 1))

  :else
  (do (println "OK: clz#231 does not reproduce — all expectations met")
      (exit! 0)))
