(ns tools.parsers.swarm
  "Differential-fuzzing (swarm testing) harness over
   tools.parsers.{earley,cyk,llk}. See the README's tools.parsers.swarm
   section."
  (:require [tools.parsers.cyk :as cyk]
            [tools.parsers.earley :as earley]
            [tools.parsers.llk :as llk]
            [tools.parsers.unicode :as unicode]))

;; ---- CNF grammar generation -----------------------------------------------

(def ^:private full-alphabet [\a \b \c \d \e])

(defn- nt-name [i] (keyword (str "N" i)))

(defn- pick-symbol [nt nts allow-self?]
  (if (and allow-self? (< (rand) 0.5)) nt (rand-nth nts)))

(defn- binary-rhs [nt nts recursion-shape]
  (let [allow-left  (contains? #{:left :mixed} recursion-shape)
        allow-right (contains? #{:right :mixed} recursion-shape)]
    [(pick-symbol nt nts allow-left) (pick-symbol nt nts allow-right)]))

(defn- alt-for-nt [nt nts alphabet max-alts terminal-rule-prob recursion-shape]
  ;; Last alt is always forced terminal — guarantees every nonterminal has a
  ;; base case, so derivation (see derive-input below) always terminates.
  (let [n-alts (inc (rand-int max-alts))
        gen-alt (fn []
                  (if (< (rand) terminal-rule-prob)
                    [(rand-nth alphabet)]
                    (binary-rhs nt nts recursion-shape)))
        alts (vec (repeatedly (dec n-alts) gen-alt))]
    (conj alts [(rand-nth alphabet)])))

(defn generate-grammar
  "Generate a random CNF grammar: {:start kw :productions [{:lhs :rhs} ...]}.
   rhs is [char] (terminal) or [nt nt] (binary). No epsilon in v1."
  [features]
  (let [alphabet (vec (take (:alphabet-size features) full-alphabet))
        nts (mapv nt-name (range (:nonterminal-count features)))
        start (first nts)
        productions (vec (mapcat (fn [nt]
                                    (map (fn [rhs] {:lhs nt :rhs rhs})
                                         (alt-for-nt nt nts alphabet
                                                     (:max-alts-per-nt features)
                                                     (:terminal-rule-prob features)
                                                     (:recursion-shape features))))
                                  nts))]
    {:start start :productions productions}))

(defn generate-cfg
  "Generate a reproducible arbitrary CFG in canonical production form.
   Every grammar includes epsilon (at start and elsewhere), a unit cycle,
   a mixed long RHS, and a terminal base case for every nonterminal.
   `seed` drives a local integer PRNG, identical on JVM/bb/clz."
  [features seed]
  (let [n (:nonterminal-count features)
        alphabet (vec (take (:alphabet-size features) full-alphabet))]
    (when (or (< n 2) (< (count alphabet) 2))
      (throw (ex-info "generate-cfg needs at least two nonterminals and terminals"
                      {:features features})))
    (let [nts (mapv nt-name (range n))
          state (atom (mod seed 2147483648))
          pick (fn [limit]
                 (let [v (mod (+ (* @state 1103515245) 12345) 2147483648)]
                   (reset! state v)
                   (mod v limit)))
          start (first nts)
          other (second nts)
          skeleton [{:lhs start :rhs []}
                    {:lhs other :rhs []}
                    {:lhs start :rhs [other]}
                    {:lhs other :rhs [start]}
                    {:lhs start :rhs [(first alphabet) other (second alphabet) start]}]
          bases (mapv (fn [nt] {:lhs nt :rhs [(nth alphabet (pick (count alphabet)))]}) nts)
          randoms (vec (mapcat (fn [nt]
                                (repeatedly (:max-alts-per-nt features)
                                  (fn []
                                    {:lhs nt
                                     :rhs (vec (repeatedly (pick 5)
                                                 (fn []
                                                   (if (zero? (pick 2))
                                                     (nth nts (pick n))
                                                     (nth alphabet (pick (count alphabet)))))))})))
                              nts))]
      {:start start :productions (into (into skeleton bases) randoms)})))

;; ---- Wire-shape renderers --------------------------------------------------

(defn render-cyk
  "Canonical grammar => cyk's flat-triple wire shape: {:start kw :rules [[lhs a b]|[lhs term] ...]}."
  [{:keys [start productions]}]
  {:start start
   :rules (mapv (fn [{:keys [lhs rhs]}] (into [lhs] rhs)) productions)})

(defn render-map-shape
  "Canonical grammar => earley/llk's shared wire shape: {:start kw :rules {lhs [[rhs...] ...]}}."
  [{:keys [start productions]}]
  {:start start
   :rules (reduce (fn [m {:keys [lhs rhs]}] (update m lhs (fnil conj []) rhs))
                   {} productions)})

;; ---- Differential runner ---------------------------------------------------

(defn- string->chars
  "Tokenize `s` for llk, whose tables are keyed on the grammar's literal char
   terminals: one host character per Unicode scalar. Never index the string —
   `nth` on a clz string is a byte offset."
  [s]
  (mapv unicode/scalar->char (unicode/decode-scalars s)))

(defn- cyk-result [grammar input]
  (try
    (if (some? (cyk/parse (cyk/compile (render-cyk grammar)) input)) :accept :reject)
    (catch Exception _ :error)))

(defn- earley-result [grammar input]
  (try
    (if (some? (earley/parse-grammar (earley/compile-grammar (render-map-shape grammar)) input))
      :accept
      :reject)
    (catch Exception _ :error)))

(defn- llk-result [grammar input k]
  (let [gr (render-map-shape grammar)
        t (llk/build-table gr k)]
    (if (not (:ok t))
      :skip
      (try (do (llk/parse gr k (string->chars input)) :accept)
           (catch Exception _ :reject)))))

(defn run-engines
  "Differentially run all three engines on `grammar` (canonical form) + `input`
   (a plain string). => {:cyk r :earley r :llk r} where r is :accept, :reject,
   :error (cyk/earley only — the underlying engine threw), or (llk only) :skip
   when the grammar isn't strong-LL(k)."
  [grammar input k]
  {:cyk (cyk-result grammar input)
   :earley (earley-result grammar input)
   :llk (llk-result grammar input k)})

(defn run-cfg-engines
  "Recognize an arbitrary canonical literal CFG with converted CYK and the
   original Earley grammar. Results are :accept, :reject, or :error."
  [grammar input]
  {:cyk (try
          (if (some? (cyk/parse (cyk/compile-cfg (render-map-shape grammar)) input))
            :accept :reject)
          (catch Exception _ :error))
   :earley (earley-result grammar input)})

(defn divergent?
  "True if two or more non-:skip results in `results` disagree."
  [results]
  (> (count (distinct (remove #{:skip} (vals results)))) 1))

;; ---- Feature-probability vector --------------------------------------------

(defn sample-feature-vector
  "One swarm round's randomized feature-probability vector — the core swarm
   testing trick: diversity across the *population of configs*, not just
   the sampled grammars/inputs within a fixed distribution."
  []
  {:alphabet-size (+ 2 (rand-int 4))              ; 2..5
   :nonterminal-count (+ 2 (rand-int 5))           ; 2..6
   :max-alts-per-nt (+ 1 (rand-int 3))             ; 1..3
   :recursion-shape (rand-nth [:none :left :right :mixed])
   :terminal-rule-prob (+ 0.3 (* 0.4 (rand)))})    ; 0.3..0.7

;; ---- Input generation -------------------------------------------------------

(defn- derive-from [grammar sym depth max-depth]
  (if-not (keyword? sym)
    (str sym)
    (let [prods (filter #(= (:lhs %) sym) (:productions grammar))
          production (if (>= depth max-depth)
                       (or (first (filter #(and (= 1 (count (:rhs %)))
                                                (not (keyword? (first (:rhs %))))) prods))
                           (throw (ex-info "derive-input: no terminal base case reachable for nonterminal — grammar must guarantee every nonterminal has a terminal alt" {:sym sym})))
                       (rand-nth prods))]
      (apply str (map #(derive-from grammar % (inc depth) max-depth) (:rhs production))))))

(defn derive-input
  "Derive an in-language string. Both generators provide a terminal base
   case for every nonterminal. Optional max-depth bounds recursive expansion;
   use a small depth (e.g. 2) for arbitrary CFGs with long productions."
  ([grammar] (derive-input grammar 12))
  ([grammar max-depth] (derive-from grammar (:start grammar) 0 max-depth)))

(defn- random-input [alphabet-size]
  (apply str (repeatedly (rand-int 6) #(rand-nth (vec (take alphabet-size full-alphabet))))))

;; ---- Swarm round -------------------------------------------------------------

(defn swarm-round!
  "Sample one feature vector, generate `n-grammars` grammars from it, run
   `inputs-per-grammar` inputs (half derivation-driven / half random) through
   all three engines, collect every divergence with a full repro."
  [n-grammars inputs-per-grammar]
  (let [features (sample-feature-vector)
        half (quot inputs-per-grammar 2)]
    {:features features
     :grammar-count n-grammars
     :divergences
     (vec (mapcat (fn [_]
                     (let [g (generate-grammar features)
                           inputs (concat (repeatedly half #(derive-input g))
                                          (repeatedly (- inputs-per-grammar half) #(random-input (:alphabet-size features))))]
                       (keep (fn [in]
                               (let [r (run-engines g in 1)]
                                 (when (divergent? r) {:grammar g :input in :results r})))
                             inputs)))
                   (range n-grammars)))}))
