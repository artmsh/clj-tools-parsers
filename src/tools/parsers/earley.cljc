(ns tools.parsers.earley
  "Portable Earley chart parser for arbitrary context-free grammars (Earley
   1970): left recursion, ε-productions anywhere, ambiguity.

   Runs on JVM Clojure, Babashka and clz. On clz, `parse-grammar` dispatches
   to the native Zig engine (`clz/earley-*`), hundreds of times faster; elsewhere it runs
   the portable engine, a port of that engine (art/clz#456) whose
   accept/reject, error messages and chosen tree match it exactly.
   `parse-portable` forces the portable engine on any host.
   `compile-grammar` validates portably on every host, so compile errors are
   identical everywhere.

   A spec is `{:start :S :rules {nonterminal [production ...]}}`; a
   production is a vector of symbols — a keyword (nonterminal), a char (one
   terminal), a non-empty string (one terminal per Unicode scalar) or a
   class terminal matching one scalar:

     [:range lo hi]  inclusive codepoint range; bounds are chars or integers
                     in 0..0x10FFFF, lo <= hi
     [:in \"...\"]     any scalar in the (non-empty) string
     [:not-in \"...\"] any scalar NOT in the (non-empty) string

   Any other vector is an invalid symbol. `[]` is an ε-production.

   `parse-grammar` returns one tree or `nil`. Nodes are
   `{:nt :A :children [...]}`, one child per RHS symbol; a terminal child is
   `{:leaf c}`; an ε node is `{:nt :A :children []}`. Ambiguity resolves by
   first-write-wins item dedup per chart set, which also terminates left
   recursion; nullable nonterminals use the Aycock–Horspool fix."
  (:require [clojure.string]
            [tools.parsers.unicode :as unicode]))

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
;; A production's RHS holds keywords (nonterminals), one-scalar strings
;; (literal terminals) and `{:class ...}` maps (class terminals); none of the
;; three ever compares equal to another.

(defn- bound-codepoint
  "A `[:range]` bound as a codepoint, or nil when it is not a char or an
   integer in 0..0x10FFFF (the native engine's rule, art/clz#456)."
  [b]
  (cond (char? b) (int b)
        (and (int? b) (<= 0 b 1114111)) b))

(defn- codepoint-set
  "The codepoints of a non-empty, well-formed string, or nil."
  [s]
  (when (and (string? s) (pos? (count s)) (unicode/well-formed? s))
    (set (map unicode/scalar->codepoint (unicode/decode-scalars s)))))

(defn- class-terminal
  "The compiled form of a well-formed class terminal, or nil."
  [sym]
  (when (vector? sym)
    (case (count sym)
      3 (when (= :range (nth sym 0))
          (let [lo (bound-codepoint (nth sym 1))
                hi (bound-codepoint (nth sym 2))]
            (when (and lo hi (<= lo hi)) {:class :range :lo lo :hi hi})))
      2 (let [head (nth sym 0)]
          (when (or (= :in head) (= :not-in head))
            (when-let [cps (codepoint-set (nth sym 1))]
              {:class head :codepoints cps})))
      nil)))

(defn- production-symbols [prod sym]
  (cond
    (keyword? sym) [sym]
    (char? sym) [(str sym)]
    (and (string? sym) (pos? (count sym)) (unicode/well-formed? sym))
    (unicode/decode-scalars sym)
    :else (if-let [c (class-terminal sym)]
            [c]
            (invalid :bad-symbol {:production prod :symbol sym}))))

(defn- terminal-matches?
  "Does RHS symbol `sym` scan `scalar` (codepoint `cp`)? Never for a keyword."
  [sym scalar cp]
  (cond (string? sym) (= sym scalar)
        (map? sym) (case (:class sym)
                     :range (<= (:lo sym) cp (:hi sym))
                     :in (contains? (:codepoints sym) cp)
                     :not-in (not (contains? (:codepoints sym) cp)))
        :else false))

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
      {:spec spec
       :start start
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
        n (count items)
        cp (unicode/scalar->codepoint scalar)]
    (loop [chart chart idx 0]
      (if (< idx n)
        (let [[prod dot origin] (nth items idx)
              rhs (:rhs (nth (:productions g) prod))]
          (recur (if (and (< dot (count rhs)) (terminal-matches? (nth rhs dot) scalar cp))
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

(defn- children-of
  "Walk the completed item at `ref` back along its pred chain to dot 0:
   `[nt children]`, children left to right, each a finished `{:leaf c}` node
   or the `[set idx]` ref of a completed child item."
  [g chart [s idx]]
  (let [item (nth (nth (:items chart) s) idx)]
    (loop [cur item children ()]
      (let [[_ dot _ pred child] cur]
        (if (zero? dot)
          [(:lhs (nth (:productions g) (nth item 0))) (vec children)]
          (recur (nth (nth (:items chart) (nth pred 0)) (nth pred 1))
                 (cons (if (string? child) {:leaf (unicode/scalar->char child)} child)
                       children)))))))

(defn- reconstruct
  "The tree of the completed item at `ref`. Iterative, with an explicit work
   stack of `[:visit ref]` / `[:build nt children n-refs]` frames and a stack
   of finished subtrees, so tree depth is bounded by the heap, not the host's
   call stack. Both stacks are lists: clz vector `pop` is O(n). O(tree size)."
  [g chart ref]
  (loop [work (list [:visit ref]) done ()]
    (if-let [frame (first work)]
      (let [work (rest work)]
        (if (= :visit (nth frame 0))
          (let [[nt children] (children-of g chart (nth frame 1))
                refs (filter vector? children)]
            ;; Refs are pushed so the leftmost is visited first; its subtree
            ;; therefore ends up deepest in `done`.
            (recur (reduce (fn [w r] (cons [:visit r] w))
                           (cons [:build nt children (count refs)] work)
                           (reverse refs))
                   done))
          (let [nt (nth frame 1)
                n-refs (nth frame 3)
                ;; Pop the n-refs most recent subtrees, back into left-to-right order.
                [subtrees done] (loop [k n-refs d done acc ()]
                                  (if (zero? k)
                                    [acc d]
                                    (recur (dec k) (rest d) (cons (first d) acc))))]
            (recur work
                   (cons {:nt nt
                          :children (loop [cs (seq (nth frame 2)) ts subtrees out []]
                                      (if cs
                                        (if (vector? (first cs))
                                          (recur (next cs) (rest ts) (conj out (first ts)))
                                          (recur (next cs) ts (conj out (first cs))))
                                        out))}
                         done)))))
      (first done))))

(defn- check-input [input]
  (when-not (string? input)
    (throw (ex-info "earley-parse: second argument must be a string"
                    {:type invalid-input-type :input input}))))

(defn parse-portable
  "`parse-grammar` on the portable engine, whatever the host."
  [g input]
  (check-input input)
  (let [scalars (unicode/decode-scalars input)
        n (count scalars)
        chart (build-chart g scalars)]
    (when-let [ref (accepting-item g chart n)]
      (reconstruct g chart ref))))

#?(:clz
   (defn- rethrow-native
     "Native builtins throw bare strings; rethrow as this namespace's ex-info.
      `compile-grammar` has already validated the spec, so this is a backstop."
     [e input]
     (let [msg (if (string? e) e (or (ex-message e) (str e)))
           reason (or (some (fn [[r m]] (when (= m msg) r)) messages)
                      (when (clojure.string/starts-with? msg "unknown nonterminal")
                        :unknown-nonterminal))]
       (throw (ex-info msg (if reason
                             {:type invalid-grammar-type :reason reason}
                             {:type invalid-input-type :input input}))))))

(defn parse-grammar
  "Parse `input` against compiled grammar `g`: one deterministic parse tree
   on accept, `nil` on reject. On clz this runs the native engine: the spec
   is compiled natively for this call and its handle released before
   returning."
  [g input]
  (check-input input)
  #?(:clz (if (unicode/well-formed? input)
            (let [h (try (clz/earley-compile (:spec g))
                         (catch Exception e (rethrow-native e input)))]
              (try (clz/earley-parse h input)
                   (catch Exception e (rethrow-native e input))
                   (finally (clz/earley-release h))))
            (parse-portable g input))
     :default (parse-portable g input)))
