(ns tools.parsers.cyk
  "Portable Cocke–Younger–Kasami (CYK) parser for context-free grammars in
   Chomsky Normal Form (CNF).

   Runs on JVM Clojure, Babashka and clz. On clz, `parse` dispatches to the
   native Zig engine (`clz/cyk-*`), hundreds of times faster; elsewhere it runs the
   portable engine, a port of that engine (art/clz#456) whose accept/reject,
   error messages and chosen tree match it exactly. `parse-portable` forces
   the portable engine on any host. `compile` validates portably on every
   host, so compile errors are identical everywhere.

   A spec is `{:start :S :rules [rule ...]}`, each rule one of:

     [:A :B :C]   binary      A → B C (two nonterminals)
     [:A t]       terminal    A → t, `t` a char or a one-scalar string
     [:S]         ε           start symbol only, and then the start must not
                              appear on any right-hand side

   `parse` returns one tree or `nil`. Nodes are `{:nt :A :children [l r]}`
   (binary) and `{:nt :A :leaf c}` (terminal); an accepted empty input is
   `{:nt :S :children []}`. Ambiguity resolves first-production-wins: for a
   span, the smallest split point wins, then the earliest binary rule."
  (:refer-clojure :exclude [compile])
  (:require [tools.parsers.unicode :as unicode]))

;; Spelled out in full, never via `::` — clz's auto-resolved-keyword reader
;; does not qualify to the enclosing namespace (art/clz#201).
(def ^:private invalid-grammar-type :tools.parsers.cyk/invalid-grammar)
(def ^:private invalid-input-type :tools.parsers.cyk/invalid-input)

;; reason → message. The messages are the native engine's, verbatim.
(def ^:private messages
  {:missing-start "spec needs :start and :rules"
   :empty-rule "empty production"
   :rhs-too-long "non-CNF — production RHS longer than 2 symbols"
   :unit-rule "non-CNF — unit rule A→B not allowed"
   :mixed-rhs "non-CNF — binary rule must be two nonterminals"
   :epsilon-not-start "ε-production allowed only for the start symbol"
   :epsilon-start-on-rhs "non-CNF — nullable start symbol must not appear on any right-hand side"
   :bad-symbol "invalid symbol in production"})

(defn- invalid [reason data]
  (throw (ex-info (get messages reason)
                  (merge {:type invalid-grammar-type :reason reason} data))))

(defn- terminal-scalar
  "The one-scalar string for a CNF terminal (a char or a one-scalar string)."
  [x rule]
  (cond
    (char? x) (str x)
    (and (unicode/one-scalar-string? x) (unicode/well-formed? x)) x
    :else (invalid :bad-symbol {:rule rule})))

(defn- add-rule
  "Validate one rule and fold it into the grammar accumulator."
  [g rule]
  (when-not (vector? rule) (invalid :bad-symbol {:rule rule}))
  (let [n (count rule)]
    (when (zero? n) (invalid :empty-rule {:rule rule}))
    (when (> n 3) (invalid :rhs-too-long {:rule rule}))
    (let [lhs (nth rule 0)]
      (when-not (keyword? lhs) (invalid :bad-symbol {:rule rule}))
      (case n
        1 (if (= lhs (:start g))
            (assoc g :start-nullable true)
            (invalid :epsilon-not-start {:rule rule}))
        2 (let [x (nth rule 1)]
            (when (keyword? x) (invalid :unit-rule {:rule rule}))
            (update g :term-rules conj [lhs (terminal-scalar x rule)]))
        3 (let [b (nth rule 1)
                c (nth rule 2)]
            (when-not (and (keyword? b) (keyword? c))
              (invalid :mixed-rhs {:rule rule}))
            (update g :bin-rules conj [lhs b c]))))))

(defn compile
  "Validate a CNF spec and compile it to an opaque, immutable, reusable
   grammar value. Throws `ex-info` of type `:tools.parsers.cyk/invalid-grammar`
   whose message names the violation. There is no release operation."
  [spec]
  (when-not (and (map? spec) (contains? spec :start) (contains? spec :rules))
    (invalid :missing-start {}))
  (let [start (:start spec)
        rules (:rules spec)]
    (when-not (keyword? start) (invalid :bad-symbol {:start start}))
    (when-not (vector? rules) (invalid :missing-start {}))
    (let [g (reduce add-rule
                    {:spec spec :start start :start-nullable false
                     :term-rules [] :bin-rules []}
                    rules)]
      ;; A nullable start on a RHS would be silently misparsed by the len≥1
      ;; fill, so it is rejected once every rule has been seen.
      (when (and (:start-nullable g)
                 (some (fn [[_ b c]] (or (= b start) (= c start))) (:bin-rules g)))
        (invalid :epsilon-start-on-rhs {}))
      g)))

;; ── Recognition table ─────────────────────────────────────────────────
;; `rows` is a vector indexed by span length (row 0 unused); row `len` is a
;; vector of cells indexed by span start `i`. A cell maps each nonterminal
;; derivable over that span to its FIRST back-pointer: a scalar string for a
;; terminal rule, `[split b c]` for a binary one.

(defn- seed-cell [term-rules scalar]
  (reduce (fn [cell [lhs t]]
            (if (and (= t scalar) (not (contains? cell lhs)))
              (assoc cell lhs t)
              cell))
          {}
          term-rules))

(defn- combine-cell
  "Cell for span (i, len): split ascending, binary rules in spec order,
   first write per nonterminal wins."
  [rows bin-rules i len]
  (loop [split 1 out {}]
    (if (= split len)
      out
      (let [left (nth (nth rows split) i)
            right (nth (nth rows (- len split)) (+ i split))]
        (recur (inc split)
               (reduce (fn [out [lhs b c]]
                         (if (and (contains? left b) (contains? right c)
                                  (not (contains? out lhs)))
                           (assoc out lhs [split b c])
                           out))
                       out
                       bin-rules))))))

(defn- fill-table
  "Time O(n³·|bin-rules| + n·|term-rules|), space O(n²·|N|)."
  [g scalars]
  (let [n (count scalars)
        row1 (mapv #(seed-cell (:term-rules g) %) scalars)]
    (loop [len 2 rows [nil row1]]
      (if (> len n)
        rows
        (recur (inc len)
               (conj rows (mapv #(combine-cell rows (:bin-rules g) % len)
                                (range (inc (- n len))))))))))

(defn- reconstruct
  "The tree for nonterminal `a` over span (`i`, `len`). Iterative, with an
   explicit work stack of `[:visit a i len]` / `[:build a]` frames and a stack
   of finished subtrees, so tree depth is bounded by the heap, not the host's
   call stack. Both stacks are lists: clz vector `pop` is O(n)."
  [rows a i len]
  (loop [work (list [:visit a i len]) done ()]
    (if-let [frame (first work)]
      (let [work (rest work)
            nt (nth frame 1)]
        (if (= :build (nth frame 0))
          (let [right (first done)
                left (second done)]
            (recur work (cons {:nt nt :children [left right]} (rest (rest done)))))
          (let [i (nth frame 2)
                len (nth frame 3)
                bp (get (nth (nth rows len) i) nt)]
            (if (string? bp)
              (recur work (cons {:nt nt :leaf (unicode/scalar->char bp)} done))
              (let [split (nth bp 0)]
                (recur (cons [:visit (nth bp 1) i split]
                             (cons [:visit (nth bp 2) (+ i split) (- len split)]
                                   (cons [:build nt] work)))
                       done))))))
      (first done))))

(defn- check-input [input]
  (when-not (string? input)
    (throw (ex-info "cyk-parse: second argument must be a string"
                    {:type invalid-input-type :input input}))))

(defn parse-portable
  "`parse` on the portable engine, whatever the host."
  [g input]
  (check-input input)
  (let [scalars (unicode/decode-scalars input)
        n (count scalars)
        start (:start g)]
    (if (zero? n)
      (when (:start-nullable g) {:nt start :children []})
      (let [rows (fill-table g scalars)]
        (when (contains? (nth (nth rows n) 0) start)
          (reconstruct rows start 0 n))))))

;; Longest input (in Unicode scalars) that `parse` hands to clz's native
;; engine. Its tree reconstruction recurses on the native stack, like the
;; native Earley engine's, which segfaults the process (uncatchable) between
;; 3000 and 4000 levels of tree depth; CYK depth is at most the input length,
;; so longer inputs take the portable engine — slower (and CYK is O(n³)
;; anyway), but bounded by the heap. Dynamic, so a caller
;; that knows its trees are shallow can rebind it. Unused off clz.
;; Stopgap for clz ≤ v51; clz PR #457 makes the native reconstruction
;; iterative, after which this guard goes.
;; (Comment, not docstring: clz's `def` has no docstring arity.)
(def ^:dynamic *native-max-scalars* 2000)

#?(:clz
   (defn- rethrow-native
     "Native builtins throw bare strings; rethrow as this namespace's ex-info.
      `compile` has already validated the spec, so this is a backstop."
     [e input]
     (let [msg (if (string? e) e (or (ex-message e) (str e)))
           reason (some (fn [[r m]] (when (= m msg) r)) messages)]
       (throw (ex-info msg (if reason
                             {:type invalid-grammar-type :reason reason}
                             {:type invalid-input-type :input input}))))))

(defn parse
  "Parse `input` against compiled grammar `g`: one parse tree on accept,
   `nil` on reject. The empty input is accepted iff the start is nullable.
   On clz this runs the native engine: the spec is compiled natively for
   this call and its handle released before returning."
  [g input]
  (check-input input)
  #?(:clz (if (and (<= (count input) *native-max-scalars*)
                   (unicode/well-formed? input))
            (let [h (try (clz/cyk-compile (:spec g))
                         (catch Exception e (rethrow-native e input)))]
              (try (clz/cyk-parse h input)
                   (catch Exception e (rethrow-native e input))
                   (finally (clz/cyk-release h))))
            (parse-portable g input))
     :default (parse-portable g input)))
