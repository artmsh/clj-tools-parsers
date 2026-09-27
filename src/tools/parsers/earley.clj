(ns tools.parsers.earley
  "Portable Earley chart parser for arbitrary context-free grammars (Earley
   1970): left recursion, ε-productions anywhere, ambiguity.

   Runs unmodified on JVM Clojure, Babashka and clz. Ported from clz's native
   engine (art/clz#456); accept/reject, error messages and the chosen tree
   match it exactly.

   A spec is `{:start :S :rules {nonterminal [production ...]}}`; a
   production is a vector of symbols — a keyword (nonterminal), a char (one
   terminal) or a non-empty string (one terminal per Unicode scalar). `[]` is
   an ε-production.

   `parse-grammar` returns one tree or `nil`. Nodes are
   `{:nt :A :children [...]}`, one child per RHS symbol; a terminal child is
   `{:leaf c}`; an ε node is `{:nt :A :children []}`. Ambiguity resolves by
   first-write-wins item dedup per chart set, which also terminates left
   recursion; nullable nonterminals use the Aycock–Horspool fix."
  (:require [tools.parsers.unicode :as unicode]))

;; Spelled out in full, never via `::` — clz's auto-resolved-keyword reader
;; does not qualify to the enclosing namespace (art/clz#201).
(def ^:private invalid-grammar-type :tools.parsers.earley/invalid-grammar)
(def ^:private invalid-input-type :tools.parsers.earley/invalid-input)

;; reason → message. The messages are the native engine's, verbatim.
(def ^:private messages
  {:missing-start "spec needs :start and :rules"
   :start-not-keyword "start symbol must be a keyword"
   :rules-not-map ":rules must be a map of nonterminal → productions"
   :productions-not-vector "productions for a nonterminal must be a vector"
   :production-not-vector "production must be a vector of symbols"
   :bad-symbol "invalid symbol in production"
   :start-has-no-productions "start symbol has no productions"})

(defn- invalid
  ([reason data] (invalid reason (get messages reason) data))
  ([reason message data]
   (throw (ex-info message (merge {:type invalid-grammar-type :reason reason} data)))))

;; ── Compile ───────────────────────────────────────────────────────────
;; A production's RHS holds keywords (nonterminals) and one-scalar strings
;; (terminals); the two never compare equal.

(defn- production-symbols [prod sym]
  (cond
    (keyword? sym) [sym]
    (char? sym) [(str sym)]
    (and (string? sym) (pos? (count sym)) (unicode/well-formed? sym))
    (unicode/decode-scalars sym)
    :else (invalid :bad-symbol {:production prod :symbol sym})))

(defn- nullable-set
  "Fixpoint: a nonterminal is nullable when some production's RHS is all
   nullable nonterminals (or empty). Monotone over a finite set."
  [productions]
  (loop [nullable #{}]
    (let [nullable' (reduce (fn [acc {:keys [lhs rhs]}]
                              (if (and (not (contains? acc lhs))
                                       (every? #(contains? acc %) rhs))
                                (conj acc lhs)
                                acc))
                            nullable
                            productions)]
      (if (= nullable' nullable) nullable (recur nullable')))))

(defn compile-grammar
  "Validate a CFG spec and compile it to an opaque, immutable, reusable
   grammar value. Throws `ex-info` of type
   `:tools.parsers.earley/invalid-grammar` whose message names the violation.
   There is no release operation."
  [spec]
  (when-not (and (map? spec) (contains? spec :start) (contains? spec :rules))
    (invalid :missing-start {}))
  (let [start (:start spec)
        rules (:rules spec)]
    (when-not (keyword? start) (invalid :start-not-keyword {:start start}))
    (when-not (map? rules) (invalid :rules-not-map {}))
    (let [productions
          (reduce (fn [acc [lhs prods]]
                    (when-not (keyword? lhs) (invalid :bad-symbol {:symbol lhs}))
                    (when-not (vector? prods) (invalid :productions-not-vector {:nt lhs}))
                    (reduce (fn [acc prod]
                              (when-not (vector? prod)
                                (invalid :production-not-vector {:nt lhs :production prod}))
                              (conj acc {:lhs lhs
                                         :rhs (vec (mapcat #(production-symbols prod %) prod))}))
                            acc
                            prods))
                  []
                  rules)]
      (doseq [{:keys [rhs]} productions
              sym rhs]
        (when (and (keyword? sym) (not (contains? rules sym)))
          (invalid :unknown-nonterminal
                   (str "unknown nonterminal " sym " referenced on a right-hand side")
                   {:nt sym})))
      (when-not (contains? rules start) (invalid :start-has-no-productions {}))
      {:start start
       :productions productions
       :by-lhs (reduce (fn [m id] (update m (:lhs (nth productions id)) (fnil conj []) id))
                       {}
                       (range (count productions)))
       :nullable (nullable-set productions)})))

;; ── Chart ─────────────────────────────────────────────────────────────
;; `items` is a vector of chart sets, each a vector of items
;; `[prod dot origin pred child]`: `pred` is the `[set idx]` of the item this
;; one advanced from (nil at dot 0); `child` is what the advance consumed — a
;; scalar string (scan) or the `[set idx]` of a completed item. `seen` holds,
;; per set, `[prod dot origin]` → idx. Positions are tracked by index and
;; `count`, never `pop`/`empty?` (O(n) on clz vectors).

(defn- try-add
  "First-write-wins: a repeated `[prod dot origin]` in set `k` leaves the
   chart unchanged, keeping the earlier item's back-pointers — this is what
   makes the chosen tree deterministic."
  [chart k item]
  (let [key [(nth item 0) (nth item 1) (nth item 2)]]
    (if (contains? (nth (:seen chart) k) key)
      chart
      (let [idx (count (nth (:items chart) k))]
        {:items (assoc (:items chart) k (conj (nth (:items chart) k) item))
         :seen (assoc (:seen chart) k (assoc (nth (:seen chart) k) key idx))}))))

(defn- completed? [g [prod dot]]
  (= dot (count (:rhs (nth (:productions g) prod)))))

(defn- find-empty-completion
  "The first completed empty-span item for `nt` in set `k`, as `[k idx]`."
  [g chart k nt]
  (let [items (nth (:items chart) k)
        n (count items)]
    (loop [i 0]
      (when (< i n)
        (let [[prod dot origin :as it] (nth items i)]
          (if (and (= origin k)
                   (= nt (:lhs (nth (:productions g) prod)))
                   (completed? g it))
            [k i]
            (recur (inc i))))))))

(defn- predict [g chart k i [prod dot origin] b]
  (let [chart (reduce (fn [chart pid] (try-add chart k [pid 0 k nil nil]))
                      chart
                      (get (:by-lhs g) b))]
    ;; ε fix, predict side: B nullable with an empty-span B completion
    ;; ALREADY in S[k] (possibly one just predicted) — advance over B now.
    ;; The other order is covered by complete when that item is processed.
    (if (contains? (:nullable g) b)
      (if-let [cref (find-empty-completion g chart k b)]
        (try-add chart k [prod (inc dot) origin [k i] cref])
        chart)
      chart)))

(defn- complete
  "Advance every item of S[j] waiting on `b`. S[j] may be S[k] and grow
   while it is walked, so its count is re-read every step."
  [g chart k i b j]
  (loop [chart chart pj 0]
    (if (< pj (count (nth (:items chart) j)))
      (let [[pprod pdot porigin] (nth (nth (:items chart) j) pj)
            prhs (:rhs (nth (:productions g) pprod))]
        (recur (if (and (< pdot (count prhs)) (= b (nth prhs pdot)))
                 (try-add chart k [pprod (inc pdot) porigin [j pj] [k i]])
                 chart)
               (inc pj)))
      chart)))

(defn- close-set
  "Close S[k] under predict + complete, the growing set as its own worklist."
  [g chart k]
  (loop [chart chart i 0]
    (if (< i (count (nth (:items chart) k)))
      (let [[prod dot origin :as item] (nth (nth (:items chart) k) i)
            {:keys [lhs rhs]} (nth (:productions g) prod)]
        (recur (if (< dot (count rhs))
                 (let [sym (nth rhs dot)]
                   (if (keyword? sym) (predict g chart k i item sym) chart))
                 (complete g chart k i lhs origin))
               (inc i)))
      chart)))

(defn- scan [g chart k scalar]
  (let [items (nth (:items chart) k)
        n (count items)]
    (loop [chart chart idx 0]
      (if (< idx n)
        (let [[prod dot origin] (nth items idx)
              rhs (:rhs (nth (:productions g) prod))]
          (recur (if (and (< dot (count rhs)) (= scalar (nth rhs dot)))
                   (try-add chart (inc k) [prod (inc dot) origin [k idx] scalar])
                   chart)
                 (inc idx)))
        chart))))

(defn- build-chart
  "Time O(n³·|G|) worst case, O(n²·|G|) unambiguous."
  [g scalars]
  (let [n (count scalars)
        empty-chart {:items (vec (repeat (inc n) [])) :seen (vec (repeat (inc n) {}))}
        seeded (reduce (fn [chart pid] (try-add chart 0 [pid 0 0 nil nil]))
                       empty-chart
                       (get (:by-lhs g) (:start g)))]
    (loop [chart (close-set g seeded 0) k 0]
      (if (< k n)
        (recur (close-set g (scan g chart k (nth scalars k)) (inc k)) (inc k))
        chart))))

(defn- accepting-item [g chart n]
  (let [items (nth (:items chart) n)
        cnt (count items)]
    (loop [i 0]
      (when (< i cnt)
        (let [[prod _ origin :as it] (nth items i)]
          (if (and (= origin 0)
                   (= (:start g) (:lhs (nth (:productions g) prod)))
                   (completed? g it))
            [n i]
            (recur (inc i))))))))

(defn- reconstruct
  "The subtree of the completed item at `ref`: walk its pred chain back to
   dot 0, collecting children right to left. O(tree size)."
  [g chart [s idx]]
  (let [item (nth (nth (:items chart) s) idx)]
    (loop [cur item children ()]
      (let [[_ dot _ pred child] cur]
        (if (zero? dot)
          {:nt (:lhs (nth (:productions g) (nth item 0))) :children (vec children)}
          (recur (nth (nth (:items chart) (nth pred 0)) (nth pred 1))
                 (cons (if (string? child)
                         {:leaf (unicode/scalar->char child)}
                         (reconstruct g chart child))
                       children)))))))

(defn parse-grammar
  "Parse `input` against compiled grammar `g`: one deterministic parse tree
   on accept, `nil` on reject."
  [g input]
  (when-not (string? input)
    (throw (ex-info "parse-grammar: second argument must be a string"
                    {:type invalid-input-type :input input})))
  (let [scalars (unicode/decode-scalars input)
        n (count scalars)
        chart (build-chart g scalars)]
    (when-let [ref (accepting-item g chart n)]
      (reconstruct g chart ref))))
