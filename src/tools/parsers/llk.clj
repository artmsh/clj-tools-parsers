(ns tools.parsers.llk
  "Portable strong-LL(k) predictive parser: FIRST_k/FOLLOW_k by fixpoint, a
   conflict-checked table, and a recursive-descent driver over a token seq.

   Runs unmodified on JVM Clojure, Babashka and clz. Ported from clz's
   `clz.parsing.llk` (art/clz#456).

   A grammar is `{:start :S :rules {nonterminal [alternative ...]}}`; an
   alternative is a vector of symbols, and any symbol that is not a `:rules`
   key is a terminal token compared with `=`. `parse` returns a NT-tagged
   vector tree `[:NT child ...]` or throws `ex-info`.")

;; ---- k-string algebra (sets of ≤k-length token vectors) ----

(defn- concat-k
  "Truncated k-concatenation of two token-vectors; freezes once length k."
  [k x y]
  (if (= (count x) k)
    x
    (vec (take k (into x (vec y))))))

(defn- concat-k-sets [k a b]
  (reduce (fn [acc x]
            (reduce (fn [acc2 y] (conj acc2 (concat-k k x y))) acc b))
          #{} a))

(defn- nt? [grammar sym]
  (contains? (:rules grammar) sym))

(defn- first-k-seq
  "FIRST_k of a symbol sequence given the current per-NT FIRST map."
  [grammar k firsts syms]
  (reduce (fn [acc sym]
            (let [fs (if (nt? grammar sym) (get firsts sym #{}) #{[sym]})]
              (concat-k-sets k acc fs)))
          #{[]}
          syms))

(defn first-set
  "FIRST_k for every nonterminal, by fixpoint. => {NT #{tokvec ...} ...}."
  [grammar k]
  (let [rules (:rules grammar)
        nts (vec (keys rules))
        init (reduce (fn [m nt] (assoc m nt #{})) {} nts)]
    (loop [firsts init]
      (let [firsts'
            (reduce (fn [m nt]
                      (let [alts (get rules nt)
                            s (reduce (fn [acc alt]
                                        (into acc (first-k-seq grammar k m alt)))
                                      (get m nt)
                                      alts)]
                        (assoc m nt s)))
                    firsts
                    nts)]
        (if (= firsts' firsts) firsts (recur firsts'))))))

(defn follow-set
  "FOLLOW_k for every nonterminal, by fixpoint. Start NT seeded with k :$ sentinels."
  [grammar k]
  (let [start (:start grammar)
        firsts (first-set grammar k)
        rules (:rules grammar)
        nts (vec (keys rules))
        seed (vec (repeat k :$))
        init (assoc (reduce (fn [m nt] (assoc m nt #{})) {} nts) start #{seed})]
    (loop [follows init]
      (let [follows'
            (reduce
              (fn [m b]
                (reduce
                  (fn [m2 alt]
                    (reduce
                      (fn [m3 i]
                        (let [sym (nth alt i)]
                          (if (nt? grammar sym)
                            (let [beta (vec (drop (inc i) alt))
                                  fb (first-k-seq grammar k firsts beta)
                                  add (concat-k-sets k fb (get m3 b))]
                              (assoc m3 sym (into (get m3 sym) add)))
                            m3)))
                      m2
                      (vec (range (count alt)))))
                  m
                  (get rules b)))
              follows
              nts)]
        (if (= follows' follows) follows (recur follows'))))))

(defn build-table
  "Strong-LL(k) predictive table, or conflicts.
   => {:ok true :k k :table {[NT window] alt-idx}} | {:ok false :conflicts [...]}."
  [grammar k]
  (let [firsts (first-set grammar k)
        follows (follow-set grammar k)
        rules (:rules grammar)
        nts (vec (keys rules))]
    (loop [remaining nts table {} conflicts []]
      (if (empty? remaining)
        (if (empty? conflicts)
          {:ok true :k k :table table}
          {:ok false :conflicts conflicts})
        (let [nt (first remaining)
              alts (get rules nt)
              la (vec (map (fn [alt]
                             (concat-k-sets k (first-k-seq grammar k firsts alt)
                                            (get follows nt)))
                           alts))
              window->alts
              (reduce (fn [m idx]
                        (reduce (fn [m2 w]
                                  (let [prev (get m2 w)]
                                    (assoc m2 w (conj (if (nil? prev) [] prev) idx))))
                                m
                                (nth la idx)))
                      {}
                      (vec (range (count alts))))
              wins (vec (keys window->alts))
              nt-conflicts (reduce (fn [acc w]
                                     (let [idxs (get window->alts w)]
                                       (if (> (count idxs) 1)
                                         (conj acc {:nt nt :lookahead w :alts (vec idxs)})
                                         acc)))
                                   []
                                   wins)
              nt-table (reduce (fn [m w]
                                 (let [idxs (get window->alts w)]
                                   (if (= (count idxs) 1)
                                     (assoc m [nt w] (first idxs))
                                     m)))
                               {}
                               wins)]
          (recur (rest remaining)
                 (merge table nt-table)
                 (into conflicts nt-conflicts)))))))

(defn- window-at [toks k pos]
  (vec (take k (drop pos toks))))

(defn- expand-nt
  "Recursive descent: returns [tree next-pos]; throws ex-info on a missing entry."
  [grammar table toks k nt pos]
  (let [rules (:rules grammar)
        w (window-at toks k pos)
        alt-idx (get table [nt w])]
    (if (nil? alt-idx)
      (throw (ex-info "Parse error"
                      {:pos pos
                       :expected (reduce (fn [s key]
                                           (if (= (first key) nt) (conj s (second key)) s))
                                         #{} (keys table))
                       :found w}))
      (let [alt (nth (get rules nt) alt-idx)]
        (loop [syms alt p pos children [nt]]
          (if (empty? syms)
            [children p]
            (let [sym (first syms)]
              (if (nt? grammar sym)
                (let [res (expand-nt grammar table toks k sym p)]
                  (recur (rest syms) (second res) (conj children (first res))))
                (let [cur (nth toks p)]
                  (if (not= cur sym)
                    (throw (ex-info "Parse error" {:pos p :expected #{[sym]} :found [cur]}))
                    (recur (rest syms) (inc p) (conj children sym))))))))))))

(defn parse
  "Parse `input` (a seq of terminal tokens). => parse tree, or throws ex-info."
  [grammar k input]
  (let [t (build-table grammar k)]
    (if (:ok t)
      (let [toks (into (vec input) (vec (repeat k :$)))
            n (count input)
            res (expand-nt grammar (:table t) toks k (:start grammar) 0)
            tree (first res)
            end (second res)]
        (if (not= end n)
          (throw (ex-info "Parse error: trailing input"
                          {:pos end :expected #{} :found (window-at toks k end)}))
          tree))
      (throw (ex-info "Grammar is not strong-LL(k)" {:conflicts (:conflicts t)})))))
