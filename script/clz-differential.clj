;; Differential gate: the portable engines in tools.parsers.{cyk,earley}
;; against clz's native engines (`clz/cyk-*`, `clz/earley-*`), which remain the
;; clz fast path (art/clz#456). Runs ONLY on clz; test-all.sh runs it at a
;; CI-sized count.
;;
;;   clz -L src script/clz-differential.clj [cases-per-engine] [seed]
;;
;; Generates random grammars + inputs (nullable, left/right-recursive,
;; ambiguous, non-ASCII incl. astral, multi-scalar string sugar, class
;; terminals [:range]/[:in]/[:not-in] incl. malformed ones), invalid
;; specs with exactly one violation each, and non-string parse inputs. Per
;; case it asserts three results `=`: the raw builtins, the portable engine
;; (`parse-portable`) and the public API (native dispatch through `compile`
;; validation) — the full tree, `nil`, or the error message. Exits non-zero
;; on any divergence, printing a repro for each.

(require '[tools.parsers.cyk :as cyk]
         '[tools.parsers.earley :as earley])

;; ── Deterministic RNG (reproducible from the printed seed) ─────────────

(def args *command-line-args*)
(def cases (if (first args) (parse-long (first args)) 2500))
(def seed (if (second args) (parse-long (second args)) 20260928))
(def rng (atom seed))

(defn rnd-int [n]
  (let [s (swap! rng (fn [x] (mod (+ (* x 1103515245) 12345) 2147483648)))]
    (mod (quot s 65536) n)))
(defn rnd-nth [coll] (nth coll (rnd-int (count coll))))
(defn chance [pct] (< (rnd-int 100) pct))

;; Scalars as one-scalar strings; a terminal is emitted either as a host char
;; (clz chars are whole scalars) or as the string itself.
(def ascii ["a" "b" "c" "d" "x"])
(def non-ascii ["é" "λ" "ж" "😀" "𝄞"])
(defn shuffle-with [coll]
  (loop [in (vec coll) out []]
    (if (zero? (count in))
      out
      (let [i (rnd-int (count in))]
        (recur (into (subvec in 0 i) (subvec in (inc i))) (conj out (nth in i)))))))
(defn alphabet []
  (let [pool (if (chance 50) (into ascii non-ascii) ascii)]
    (vec (take (+ 1 (rnd-int 4)) (shuffle-with pool)))))
(defn term [scalar] (if (chance 50) (first scalar) scalar))

;; ── Outcomes ──────────────────────────────────────────────────────────

(defn- error-message [e] (if (string? e) e (ex-message e)))

(defn run-builtin [compile-fn parse-fn release-fn spec input]
  (let [h (try (compile-fn spec) (catch Exception e {:error (error-message e)}))]
    (if (and (map? h) (contains? h :error))
      [:error (:error h)]
      (try (parse-fn h input)
           (catch Exception e [:error (error-message e)])
           (finally (release-fn h))))))

(defn run-port [compile-fn parse-fn spec input]
  (try (parse-fn (compile-fn spec) input)
       (catch Exception e [:error (error-message e)])))

(defn outcome [r]
  (cond (nil? r) :reject
        (and (vector? r) (= :error (first r))) :error
        :else :accept))

(def stats (atom {}))
(def divergences (atom []))

(defn check! [engine family spec input native port public]
  (swap! stats update-in [engine family (outcome native)] (fnil inc 0))
  (when (and (string? input) (some #(> (int %) 127) (seq input)))
    (swap! stats update-in [engine :non-ascii-input (outcome native)] (fnil inc 0)))
  (when (and (map? spec) (map? (:rules spec))
             (some (fn [prods] (and (sequential? prods)
                                    (some (fn [p] (and (sequential? p) (some vector? p))) prods)))
                   (vals (:rules spec))))
    (swap! stats update-in [engine :class-terminal (outcome native)] (fnil inc 0)))
  (when-not (= native port public)
    (swap! divergences conj {:engine engine :family family :spec spec :input input
                             :native native :port port :public public})))

;; Parse-time errors: the argument check must match the builtins verbatim.
(def bad-inputs [nil [\a] :a 42])

;; ── CYK ───────────────────────────────────────────────────────────────

(defn nt [i] (keyword (str "N" i)))

(defn cyk-grammar
  "Random CNF spec. With `nullable?`, the start gets `[:S]` and is kept off
   every RHS (the only legal CNF ε)."
  [nullable?]
  (let [k (+ 1 (rnd-int 4))
        nts (mapv nt (range k))
        rhs-nts (if (and nullable? (> k 1)) (subvec nts 1) nts)
        alpha (alphabet)
        rules (vec (mapcat (fn [a]
                             (let [n-alts (+ 1 (rnd-int 3))]
                               (conj (vec (repeatedly (dec n-alts)
                                                      #(if (chance 45)
                                                         [a (term (rnd-nth alpha))]
                                                         [a (rnd-nth rhs-nts) (rnd-nth rhs-nts)])))
                                     [a (term (rnd-nth alpha))])))
                           nts))
        rules (if (and nullable? (> k 1))
                (vec (remove #(and (= 3 (count %)) (or (= (nth % 1) :N0) (= (nth % 2) :N0))) rules))
                rules)
        rules (if nullable? (conj rules [:N0]) rules)]
    {:spec {:start :N0 :rules (vec (shuffle-with rules))} :alpha alpha}))

(defn cyk-derive
  "A random string derived from `a` (or nil past the depth cap)."
  [rules a depth]
  (let [alts (vec (filter #(and (= a (first %)) (> (count %) 1)) rules))]
    (when (and (pos? (count alts)) (< depth 10))
      (let [r (rnd-nth (if (> depth 6) (vec (filter #(= 2 (count %)) alts)) alts))]
        (cond
          (nil? r) nil
          (= 2 (count r)) (str (nth r 1))
          :else (let [l (cyk-derive rules (nth r 1) (inc depth))
                      rr (cyk-derive rules (nth r 2) (inc depth))]
                  (when (and l rr) (str l rr))))))))

(defn random-input [alpha]
  (apply str (repeatedly (rnd-int 7)
                         #(if (chance 5) "z" (rnd-nth alpha)))))

(defn cyk-case! [family spec input]
  (check! :cyk family spec input
          (run-builtin clz/cyk-compile clz/cyk-parse clz/cyk-release spec input)
          (run-port cyk/compile cyk/parse-portable spec input)
          (run-port cyk/compile cyk/parse spec input)))

(def cyk-invalid
  [{:start :S} {:rules []} 42 {:start "S" :rules []} {:start :S :rules {}}
   {:start :S :rules [[]]} {:start :S :rules [[:S :A :B :C]]}
   {:start :S :rules [[:S :A]]} {:start :S :rules [[:S :A \c]]}
   {:start :S :rules [[:A]]} {:start :S :rules [[:S] [:S :S :S]]}
   {:start :S :rules [[:S] [:A :B :S] [:A \a]]}
   {:start :S :rules [[:S "ab"]]} {:start :S :rules [[:S "é😀"]]} {:start :S :rules [[:S ""]]}
   {:start :S :rules [[:S 1]]} {:start :S :rules [[1 \a]]} {:start :S :rules [(list :S \a)]}
   {:start :S :rules [[:S \a] [:S :A]]} {:start :S :rules [[:S \a] "x"]}])

(defn run-cyk! []
  (doseq [spec cyk-invalid] (cyk-case! :invalid spec "a"))
  (doseq [input bad-inputs] (cyk-case! :bad-input {:start :S :rules [[:S \a]]} input))
  (loop [i 0]
    (when (< i cases)
      (let [nullable? (chance 25)
            {:keys [spec alpha]} (cyk-grammar nullable?)
            family (if nullable? :cnf-nullable :cnf)
            derived (cyk-derive (:rules spec) :N0 0)]
        (cyk-case! family spec (or derived (random-input alpha)))
        (cyk-case! family spec (random-input alpha))
        (when nullable? (cyk-case! family spec ""))
        (recur (+ i (if nullable? 3 2)))))))

;; ── Earley ────────────────────────────────────────────────────────────

;; Class terminals (art/clz#456). clz chars are whole scalars, so `int` of a
;; char is its codepoint and `char` of any codepoint is a char.
(defn cp [scalar] (int (first scalar)))
(defn bound [scalar] (if (chance 50) (first scalar) (cp scalar)))
(defn subset-str [alpha] (apply str (take (+ 1 (rnd-int (count alpha))) (shuffle-with alpha))))

(defn class-terminal [alpha]
  (case (rnd-int 3)
    0 (let [[lo hi] (sort-by cp [(rnd-nth alpha) (rnd-nth alpha)])]
        [:range (bound lo) (bound hi)])
    1 [:in (subset-str alpha)]
    2 [:not-in (subset-str alpha)]))

(defn class-matches? [[head a b] scalar]
  (let [c (cp scalar)
        n (fn [x] (if (char? x) (int x) x))]
    (case head
      :range (<= (n a) c (n b))
      :in (some #(= c (int %)) (seq a))
      :not-in (not (some #(= c (int %)) (seq a))))))

;; A scalar outside every generated alphabet, so `:not-in` always has a match.
(def outsider "~")

(defn class-witness
  "A scalar the class terminal matches, drawn from `pool` (nil if none)."
  [sym pool]
  (let [ok (vec (filter #(class-matches? sym %) pool))]
    (when (pos? (count ok)) (rnd-nth ok))))

(defn earley-symbol [nts alpha]
  (cond
    (chance 45) (rnd-nth nts)
    (chance 15) (class-terminal alpha)
    (chance 25) (apply str (repeatedly (+ 2 (rnd-int 2)) #(rnd-nth alpha)))
    :else (term (rnd-nth alpha))))

(defn earley-grammar []
  (let [k (+ 1 (rnd-int 4))
        nts (mapv nt (range k))
        alpha (alphabet)
        rules (into {} (map (fn [a]
                              [a (vec (repeatedly (+ 1 (rnd-int 3))
                                                  (fn [] (vec (repeatedly (rnd-int 4)
                                                                          #(earley-symbol nts alpha))))))])
                            nts))]
    {:spec {:start :N0 :rules rules} :alpha alpha}))

;; Hand-shaped ambiguity / recursion families: generic generation reaches
;; them rarely, and tree choice is what the gate exists to pin.
(defn earley-family-grammar []
  (let [a (term (rnd-nth (into ascii non-ascii)))
        b (term (rnd-nth ascii))]
    (rnd-nth
     [{:start :S :rules {:S [[:S :S] [a]]}}
      {:start :S :rules {:S [[:S :S] [a] []]}}
      {:start :S :rules {:S [[:S :S :S] [:S :S] [a]]}}
      {:start :E :rules {:E [[:E \+ :E] [:E \* :E] [\( :E \)] [a]]}}
      {:start :E :rules {:E [[:E \+ :T] [:T]] :T [[:T \* :F] [:F]] :F [["(" :E ")"] [a]]}}
      {:start :S :rules {:S [[:A :S :B] []] :A [[] [a]] :B [[b] []]}}
      {:start :S :rules {:S [[:A :B]] :A [[] [a] [:A :A]] :B [[b] [:B :A]]}}
      {:start :S :rules {:S [[] ["(" :S ")" :S]]}}
      {:start :S :rules {:S [[a :S b] []]}}
      {:start :S :rules {:S [[:S a] [a :S] [a]]}}
      {:start :S :rules {:S [[:A] [:B]] :A [[:A a] [a]] :B [[a :B] [a]]}}
      {:start :S :rules {:S [[:X :X :X]] :X [[] [a] [:X :X]]}}
      ;; nullable nonterminal predicted twice in one set: the predict-side ε fix
      {:start :S :rules {:S [[:A :B] [:A :A :B]] :A [[] [a]] :B [[b]]}}
      {:start :S :rules {:S [[:A :C]] :C [[:A :B]] :A [[] [:A a]] :B [[b] []]}}
      {:start :S :rules {:S [[:A :S b] [:A b]] :A [[]]}}
      ;; class terminals competing with literals for the same scalar
      {:start :S :rules {:S [[:A] [[:in (str a)]]] :A [[a]]}}
      {:start :S :rules {:S [[[:not-in (str b)]] [a]]}}
      {:start :S :rules {:S [[:S [:range 0 1114111]] [[:not-in "\n"]]]}}
      {:start :Id :rules {:Id [[:L :R]] :L [[[:range \a \z]] [[:in "λж"]]]
                          :R [[] [[:in "_"] :R] [[:range 48 57] :R] [:L :R]]}}])))

(defn earley-derive
  "A random string derived from `sym` (nil past the depth cap)."
  [rules sym depth]
  (cond
    (vector? sym) (class-witness sym (conj (into ascii non-ascii) outsider))
    (not (keyword? sym)) (str sym)
    (> depth 8) nil
    :else (let [alts (get rules sym)
                alt (rnd-nth (if (> depth 5)
                               (let [short (vec (filter #(< (count %) 2) alts))]
                                 (if (pos? (count short)) short alts))
                               alts))]
            (loop [syms (seq alt) acc ""]
              (if (nil? syms)
                acc
                (let [s (earley-derive rules (first syms) (inc depth))]
                  (when s (recur (next syms) (str acc s)))))))))

(defn scalars-of [spec]
  (vec (distinct (remove nil? (mapcat (fn [prods]
                           (mapcat (fn [p] (mapcat (fn [s] (cond
                                                             (keyword? s) nil
                                                             (vector? s) [(class-witness s (conj (into ascii non-ascii) outsider))]
                                                             :else (map str (seq (str s)))))
                                                   p))
                                   prods))
                         (vals (:rules spec)))))))

(defn earley-case! [family spec input]
  (check! :earley family spec input
          (run-builtin clz/earley-compile clz/earley-parse clz/earley-release spec input)
          (run-port earley/compile-grammar earley/parse-portable spec input)
          (run-port earley/compile-grammar earley/parse-grammar spec input)))

(def earley-invalid
  [{:rules {:S [[\a]]}} {:start :S} 42 {:start "S" :rules {}} {:start :S :rules []}
   {:start :S :rules {:S [[:X]]}} {:start :S :rules {:S [[\a :my/nt]]}}
   {:start :S :rules {:A [[\a]]}} {:start :S :rules {}}
   {:start :S :rules {:S (list [\a])}} {:start :S :rules {:S [(list \a)]}}
   {:start :S :rules {:S [[""]]}} {:start :S :rules {:S [[42]]}} {:start :S :rules {"S" [[\a]]}}
   {:start :S :rules {:S [['x]]}} {:start :S :rules {:S [[nil]]}} {:start :S :rules {:S nil}}
   ;; malformed class terminals
   {:start :S :rules {:S [[[:range \9 \0]]]}} {:start :S :rules {:S [[[:range 5 4]]]}}
   {:start :S :rules {:S [[[:range -1 5]]]}} {:start :S :rules {:S [[[:range 0 1114112]]]}}
   {:start :S :rules {:S [[[:range \0]]]}} {:start :S :rules {:S [[[:range 0 1 2]]]}}
   {:start :S :rules {:S [[[:range "a" \z]]]}} {:start :S :rules {:S [[[:range 1.0 2]]]}}
   {:start :S :rules {:S [[[:range 1N 2]]]}} {:start :S :rules {:S [[[:in ""]]]}}
   {:start :S :rules {:S [[[:in \a]]]}} {:start :S :rules {:S [[[:in "a" "b"]]]}}
   {:start :S :rules {:S [[[:not-in ""]]]}} {:start :S :rules {:S [[[:foo 1]]]}}
   {:start :S :rules {:S [[['range 1 2]]]}} {:start :S :rules {:S [[[]]]}}
   {:start :S :rules {:S [[(list :range 0 1)]]}}])

(defn mutate
  "Inject exactly one violation into a valid spec."
  [spec]
  (let [nts (vec (keys (:rules spec)))
        a (rnd-nth nts)
        prods (get (:rules spec) a)]
    (case (rnd-int 5)
      4 (assoc-in spec [:rules a] (conj prods [(rnd-nth [[:range \z \a] [:in ""] [:not-in 7] [:range 0 1114112] [:any "a"]])]))
      0 (assoc-in spec [:rules a] (conj prods [:Undefined]))
      1 (assoc-in spec [:rules a] (conj prods [""]))
      2 (assoc-in spec [:rules a] (conj prods [17]))
      3 (update spec :rules dissoc :N0))))

(defn run-earley! []
  (doseq [spec earley-invalid] (earley-case! :invalid spec "a"))
  (doseq [input bad-inputs] (earley-case! :bad-input {:start :S :rules {:S [[\a]]}} input))
  (loop [i 0]
    (when (< i cases)
      (let [pick (rnd-int 100)]
        (cond
          (< pick 45)
          (let [{:keys [spec alpha]} (earley-grammar)
                derived (earley-derive (:rules spec) :N0 0)]
            (earley-case! :cfg spec (or derived (random-input alpha)))
            (earley-case! :cfg spec (random-input alpha)))

          (< pick 90)
          (let [spec (earley-family-grammar)
                alpha (conj (scalars-of spec) "a")]
            (earley-case! :family spec (or (earley-derive (:rules spec) (:start spec) 0) ""))
            (earley-case! :family spec (random-input alpha)))

          :else
          (let [{:keys [spec]} (earley-grammar)
                bad (mutate spec)]
            (earley-case! :mutated bad "a")
            (earley-case! :mutated bad "")))
        (recur (+ i 2))))))

;; ── Report ────────────────────────────────────────────────────────────
;; `(seq m)` before `sort-by`: clz's `sort-by` over a bare map returns nil.

(println "clz differential gate — cases/engine ≈" cases "seed" seed)
(run-cyk!)
(run-earley!)
(doseq [[engine fams] (sort-by key (seq @stats))]
  (let [total (reduce + (mapcat vals (vals (dissoc fams :non-ascii-input :class-terminal))))]
    (println (str (name engine) ": " total " cases"))
    (doseq [[fam counts] (sort-by key (seq fams))]
      (println (str "  " (name fam) (when (#{:non-ascii-input :class-terminal} fam) " (subset of the above)")
                    " " (into (sorted-map) counts))))))
(println "divergences:" (count @divergences))
(doseq [d (take 20 @divergences)]
  (println "----")
  (prn d))
;; clz has no System/exit; an uncaught throw exits 1.
(when (pos? (count @divergences)) (throw (ex-info "divergences found" {:count (count @divergences)})))
