(ns corevector.parsers.derivative
  "Portable Brzozowski-derivative parser engine.

   Runs unmodified on JVM Clojure, Babashka and clz. No dependencies beyond
   `clojure.core`, no atoms, no mutable refs: a compiled grammar is an
   integer-id node pool (an immutable map) and every derivative step threads
   its state through return values.

   Grammar expressions are canonical EDN vectors (art/clz#175):

     [:epsilon]  [:empty]  [:terminal scalar]  [:sequence left right]
     [:choice left right]  [:zero-or-more grammar]
     [:recursive label body]  [:reference label]

   `parse` returns an immutable EDN derivation tree (art/clz#176) or `nil`
   for rejection."
  (:refer-clojure :exclude [empty sequence]))

;; ── Error types (art/clz#179) ─────────────────────────────────────────
;; Spelled out in full, never via `::` — clz's auto-resolved-keyword reader
;; does not qualify to the enclosing namespace (art/clz#201).

(def ^:private invalid-grammar-type
  :corevector.parsers.derivative/invalid-grammar)

(def ^:private state-limit-type
  :corevector.parsers.derivative/state-limit-exceeded)

(def ^:private invalid-options-type
  :corevector.parsers.derivative/invalid-options)

(def ^:private alias-cycle-type
  :corevector.parsers.derivative/alias-cycle)

(def ^:private no-finite-witness-type
  :corevector.parsers.derivative/no-finite-witness)

;; Docstrings go in comments, never in a `def` form: clz's `def` has no
;; docstring arity and silently binds the string as the value.

;; Grammar-pool node allocations permitted per derivative step.
(def default-max-states 10000)

;; Ceiling on a grammar expression's static AST nesting.
;;
;; Calibrated against clz, whose `StackOverflow` aborts the process past any
;; `catch`: the engine's own native recursion tracks grammar nesting, so a
;; deeper grammar would crash rather than throw. Rejecting at compile time
;; turns that into a portable, catchable error (art/clz#179).
;;
;; Recalibrated for art/clz#210 (VM frame ceiling 256 -> 32768): a left-nested
;; `sequence` spine, measured with `intern-node`'s real per-frame cost (not a
;; synthetic proxy), survives depth 11912 and fails at 11913. 5000 sits under
;; that with ~2.4x margin, comparable in proportion to the original 20-vs-47
;; calibration.
;;
;; The literal-self-match axis from the original calibration
;; (`(literal (apply str (repeat n "a")))`) no longer applies: since #198's
;; fix, `literal` builds a balanced tree (`balanced-cat`), so its AST depth is
;; O(log n), not O(n) — confirmed compiling at n=5000 (depth ~13) against even
;; the *old* ceiling of 20. It is not a competing constraint at any realistic
;; input size.
;;
;; The input-length axis is a separate, independent constraint (art/clz#198,
;; fixed on this branch) plus a further independent cyclic-graph axis
;; (art/clz#231, open): a grammar that is both deep and nullable-heavy can
;; still exhaust the stack on multi-scalar input regardless of this ceiling.
(def max-grammar-depth 5000)

(defn- throw-invalid-grammar [reason form path extra]
  (throw (ex-info (str "compile-grammar: invalid grammar (" reason ")")
                  (merge {:type invalid-grammar-type
                          :reason reason
                          :form form
                          :path path}
                         extra))))

;; ── Grammar constructors ──────────────────────────────────────────────

(defn epsilon
  "Grammar matching the empty input."
  []
  [:epsilon])

(defn empty
  "Grammar matching nothing at all."
  []
  [:empty])

(defn terminal
  "Grammar matching exactly `scalar`, a one-Unicode-scalar string."
  [scalar]
  [:terminal scalar])

(defn sequence
  "Grammar matching `left` followed by `right`."
  [left right]
  [:sequence left right])

(defn choice
  "Grammar matching `left` or `right`."
  [left right]
  [:choice left right])

(defn zero-or-more
  "Grammar matching `grammar` repeated zero or more times."
  [grammar]
  [:zero-or-more grammar])

(defn recursive
  "Grammar binding `label` to `body`; `body` may refer to itself via
   `(reference label)`."
  [label body]
  [:recursive label body])

(defn reference
  "Occurrence of the enclosing `recursive` binder named `label`."
  [label]
  [:reference label])

;; ── Unicode scalar decoding (art/clz#177) ─────────────────────────────
;; JVM/bb strings are UTF-16 (`nth` is code-unit indexed, astral scalars
;; arrive as a surrogate pair); clz strings are UTF-8 (`nth` is byte
;; indexed, astral scalars decode in one call). `(count (str c))` is the
;; native step width on both. Decoding yields one-scalar strings, so
;; nothing downstream touches char literals or raw string walking.

(defn- decode-scalars [s]
  (let [n (count s)]
    (loop [i 0 acc []]
      (if (>= i n)
        acc
        (let [c (nth s i)
              cp (int c)
              ;; A high surrogate is half a scalar and consumes two code units
              ;; — but ONLY when a low surrogate actually follows. That guard
              ;; is load-bearing twice: an unpaired high surrogate at the end
              ;; of the string used to run `subs` past the end
              ;; (StringIndexOutOfBoundsException — a non-ex-info failure, and
              ;; so a hole in this namespace's typed-error contract), and one
              ;; followed by anything else used to fold that character into a
              ;; bogus two-unit "scalar", silently losing it. Unpaired halves
              ;; now decode as single code units, which is what an unpaired
              ;; LOW surrogate has always done here. clz never takes this
              ;; branch: `nth` there returns a whole decoded scalar, so `cp`
              ;; is a code point and lone surrogates cannot be represented.
              paired? (and (>= cp 55296) (<= cp 56319)
                           (< (inc i) n)
                           (let [next-cp (int (nth s (inc i)))]
                             (and (>= next-cp 56320) (<= next-cp 57343))))
              step (if paired? 2 (count (str c)))]
          (recur (+ i step) (conj acc (subs s i (+ i step)))))))))

(defn- one-scalar-string? [x]
  (and (string? x) (= 1 (count (decode-scalars x)))))

;; ── Derived constructors ──────────────────────────────────────────────

;; Balanced, not a left (or right) fold: a linear-chain `literal` has AST
;; depth O(n) in string length, so any string past `max-grammar-depth`
;; would be permanently uncompilable no matter how generous the derivative
;; engine's own budget is (art/clz#198). Balanced halving keeps depth
;; O(log n) — the same log-depth-combiner-tree lesson as
;; clz.parsing.derivative-incremental's nested-CPS ceiling.
(defn- balanced-cat [terms]
  (let [n (count terms)]
    (if (= n 1)
      (nth terms 0)
      (let [mid (quot n 2)]
        (sequence (balanced-cat (subvec terms 0 mid))
                  (balanced-cat (subvec terms mid n)))))))

(defn literal
  "Grammar matching the string `s`, one terminal per Unicode scalar."
  [s]
  (let [scalars (decode-scalars s)]
    (if (empty? scalars)
      (epsilon)
      (balanced-cat (mapv terminal scalars)))))

(defn optional
  "Grammar matching `grammar` or the empty input."
  [grammar]
  (choice grammar (epsilon)))

(defn one-or-more
  "Grammar matching `grammar` repeated one or more times."
  [grammar]
  (sequence grammar (zero-or-more grammar)))

;; ── Node pool ─────────────────────────────────────────────────────────

(defn- add-node [ctx node]
  (let [id (:next-id ctx)
        ctx' (-> ctx (update :pool assoc id node) (update :next-id inc))
        limit (:max-states ctx')]
    (when limit
      (let [allocated (- (:next-id ctx') (:step-start-id ctx'))]
        (when (> allocated limit)
          (throw (ex-info "parse: state limit exceeded"
                          {:type state-limit-type
                           :states-allocated allocated
                           :max-states limit
                           :step (:step ctx')})))))
    [ctx' id]))

;; A placeholder's simplified result can itself be another still-open
;; placeholder, so finalizing by copying content bakes in a stale snapshot.
;; Placeholders finalize as `:alias` indirections resolved at read time.
;; A visited set, not a depth bound: `derive1` makes the pool cyclic on
;; purpose, so an alias component that closes on itself would spin here
;; forever (it is a `recur`, so a hang, not an overflow — art/clz#231).
;; Measured alias chains are length <= 2 and no cycle is reachable from the
;; public API today, so this is a guard on an invariant, not a hot-path
;; behaviour change: the empty-set literal is a constant and nothing is
;; allocated until an alias is actually followed.
(defn- resolve-id [pool id]
  (loop [cur id, seen #{}]
    (let [n (get pool cur)]
      (if (= (first n) :alias)
        (if (contains? seen cur)
          (throw (ex-info "resolve-id: alias cycle"
                          {:type alias-cycle-type :id id :cycle-at cur}))
          (recur (second n) (conj seen cur)))
        cur))))

(defn- node-of [pool id] (get pool (resolve-id pool id)))
(defn- tag-of [pool id] (first (node-of pool id)))

;; ── Static analysis over the pool ─────────────────────────────────────

(defn- nullable-of [pool nullable id]
  (let [node (node-of pool id)]
    (case (first node)
      :epsilon true
      :eps-tree true
      :zero-or-more true
      :sequence (let [[_ l r] node] (and (get nullable l false) (get nullable r false)))
      :choice (let [[_ l r] node] (or (get nullable l false) (get nullable r false)))
      :merge (let [[_ l r] node] (or (get nullable l false) (get nullable r false)))
      :star-cons (let [[_ l r] node] (and (get nullable l false) (get nullable r false)))
      :recursive (let [[_ _ body] node] (get nullable body false))
      :nonterminal-cont (let [[_ _ body] node] (get nullable body false))
      :reference (let [[_ _ target] node] (get nullable target false))
      false)))

;; Least fixed point from `false`: a cycle reachable without consuming a
;; scalar stays non-nullable.
;;
;; `start-id` bounds the scan to `[start-id, next-id)` — pool nodes are
;; immutable and only ever reference earlier or same-generation ids, so an
;; id's nullability, once settled, never changes as later ids are added
;; (art/clz#198: re-scanning the whole pool every derivative step, as
;; `parse` used to via `start-id` 0, made a single step's cost proportional
;; to total nodes allocated so far — O(n) work n times over a parse, i.e.
;; O(n²) — independent of how many nodes that step itself allocated).
;; `compile-grammar`'s one-time call scans the whole freshly-built pool
;; (`start-id` 0); `parse`'s per-step call scans only this step's new ids.
(defn- lfp-nullable
  ([pool next-id init] (lfp-nullable pool next-id init 0))
  ([pool next-id init start-id]
   (loop [nullable init]
     (let [[nullable' changed?]
           (reduce (fn [[nul ch] id]
                     (let [old (get nul id false)
                           new (nullable-of pool nul id)]
                       (if (not= old new) [(assoc nul id new) true] [nul ch])))
                   [nullable false]
                   (range start-id next-id))]
       (if changed? (recur nullable') nullable')))))

(defn- empty-language-of [pool empties id]
  (let [node (node-of pool id)]
    (case (first node)
      :empty true
      :epsilon false
      :terminal false
      :zero-or-more false
      :sequence (let [[_ l r] node] (or (get empties l true) (get empties r true)))
      :choice (let [[_ l r] node] (and (get empties l true) (get empties r true)))
      :recursive (let [[_ _ body] node] (get empties body true))
      :reference (let [[_ _ target] node] (get empties target true))
      true)))

;; Greatest fixed point from `true`: a nonterminal that can only reach
;; itself matches nothing, so it is an empty language.
(defn- gfp-empty-language [pool next-id]
  (loop [empties (reduce (fn [m id] (assoc m id true)) {} (range next-id))]
    (let [[empties' changed?]
          (reduce (fn [[em ch] id]
                    (let [old (get em id true)
                          new (empty-language-of pool em id)]
                      (if (not= old new) [(assoc em id new) true] [em ch])))
                  [empties false]
                  (range next-id))]
      (if changed? (recur empties') empties'))))

;; ── compile-grammar ───────────────────────────────────────────────────

(def ^:private grammar-tags
  {:epsilon 1 :empty 1 :terminal 2 :sequence 3 :choice 3
   :zero-or-more 2 :recursive 3 :reference 2})

;; Walked with an explicit stack, never native recursion: this check exists
;; precisely to keep a pathologically deep grammar from overflowing the
;; stack before it can be rejected.
(defn- expression-depth [expr]
  (loop [stack [[expr 1]] deepest 0]
    (if (empty? stack)
      deepest
      (let [[form d] (peek stack)
            rest-stack (pop stack)]
        (if (vector? form)
          (recur (reduce (fn [s child] (if (vector? child) (conj s [child (inc d)]) s))
                         rest-stack
                         form)
                 (max deepest d))
          (recur rest-stack deepest))))))

(defn- check-depth [expr]
  (let [d (expression-depth expr)]
    (when (> d max-grammar-depth)
      (throw-invalid-grammar :excessive-nesting-depth expr []
                             {:depth d :max-depth max-grammar-depth}))))

(defn- intern-node
  "Validate `form` and intern it into `ctx`'s pool. Returns [ctx id].
   Recursion here is bounded by `max-grammar-depth`, checked beforehand."
  [ctx scope form path]
  (when-not (and (vector? form)
                 (seq form)
                 (contains? grammar-tags (first form)))
    (throw-invalid-grammar :malformed-form form path {}))
  (let [[tag a b] form]
    (when-not (= (count form) (get grammar-tags tag))
      (throw-invalid-grammar :malformed-form form path {}))
    (let [remember (fn [c id] (update c :sources assoc id [form path]))]
      (case tag
        :epsilon (let [[c id] (add-node ctx [:epsilon])] [(remember c id) id])
        :empty (let [[c id] (add-node ctx [:empty])] [(remember c id) id])
        :terminal (do
                    (when-not (one-scalar-string? a)
                      (throw-invalid-grammar :malformed-terminal form path {}))
                    (let [[c id] (add-node ctx [:terminal a])] [(remember c id) id]))
        :sequence (let [[c1 l] (intern-node ctx scope a (conj path 1))
                        [c2 r] (intern-node c1 scope b (conj path 2))
                        [c3 id] (add-node c2 [:sequence l r])]
                    [(remember c3 id) id])
        :choice (let [[c1 l] (intern-node ctx scope a (conj path 1))
                      [c2 r] (intern-node c1 scope b (conj path 2))
                      [c3 id] (add-node c2 [:choice l r])]
                  [(remember c3 id) id])
        :zero-or-more (let [[c1 body] (intern-node ctx scope a (conj path 1))
                            [c2 id] (add-node c1 [:zero-or-more body])]
                        [(remember c2 id) id])
        :recursive (do
                     (when-not (keyword? a)
                       (throw-invalid-grammar :malformed-form form path {}))
                     (when (contains? scope a)
                       (throw-invalid-grammar :invalid-reference form path {:label a}))
                     (let [[c1 id] (add-node ctx [:pending])
                           [c2 body] (intern-node c1 (assoc scope a id) b (conj path 2))
                           c3 (update c2 :pool assoc id [:recursive a body])]
                       [(remember c3 id) id]))
        :reference (do
                     (when-not (keyword? a)
                       (throw-invalid-grammar :malformed-form form path {}))
                     (let [target (get scope a)]
                       (when (nil? target)
                         (throw-invalid-grammar :invalid-reference form path {:label a}))
                       (let [[c id] (add-node ctx [:reference a target])]
                         [(remember c id) id])))))))

(defn- check-language-invariants [ctx nullable empties]
  (let [pool (:pool ctx)
        sources (:sources ctx)]
    (doseq [id (range (:next-id ctx))]
      (let [node (get pool id)
            [form path] (get sources id)]
        (when form
          (case (first node)
            :zero-or-more (let [[_ body] node]
                            (when (get nullable body false)
                              (throw-invalid-grammar :nullable-repetition form path {})))
            :choice (let [[_ l r] node]
                      (when (or (get empties l true) (get empties r true))
                        (throw-invalid-grammar :unreachable-branch form path {})))
            nil))))))

(defn compile-grammar
  "Validate a grammar expression and compile it to an opaque, immutable,
   reusable grammar value. Throws `ex-info` of type
   `:corevector.parsers.derivative/invalid-grammar` on any rejection."
  [expr]
  (check-depth expr)
  (let [ctx0 {:pool {} :next-id 0 :sources {}}
        [ctx1 empty-id] (add-node ctx0 [:empty])
        [ctx2 root] (intern-node ctx1 {} expr [])
        pool (:pool ctx2)
        next-id (:next-id ctx2)
        nullable (lfp-nullable pool next-id {})
        empties (gfp-empty-language pool next-id)]
    (check-language-invariants ctx2 nullable empties)
    {:pool pool
     :next-id next-id
     :root root
     :empty-id empty-id
     :nullable nullable}))

;; ── Derivative step ───────────────────────────────────────────────────
;; Every value below is an immutable map/vector. `derive1` threads `state`
;; through each recursive call and returns [state' result-id].

(defn- nullable? [state id] (get (:nullable state) id false))

;; Simplification may only ever prune a node whose language is empty. It must
;; never replace a live `:choice` or `:sequence` with one of its children:
;; those two nodes are part of the public tree contract (art/clz#176), and a
;; surviving branch still has to record which branch it was. `:merge` is
;; internal and never reaches the output tree, so it may collapse freely.
(defn- simplify [state id]
  (let [pool (:pool state)
        tg (fn [i] (tag-of pool i))]
    (case (tg id)
      :choice (let [[_ l r] (node-of pool id)]
                (if (and (= (tg l) :empty) (= (tg r) :empty)) (:empty-id state) id))
      :merge (let [[_ l r] (node-of pool id)]
               (cond (= (tg l) :empty) r
                     (= (tg r) :empty) l
                     (= l r) l
                     :else id))
      :sequence (let [[_ l r] (node-of pool id)]
                  (if (or (= (tg l) :empty) (= (tg r) :empty)) (:empty-id state) id))
      :star-cons (let [[_ l r] (node-of pool id)]
                   (if (or (= (tg l) :empty) (= (tg r) :empty)) (:empty-id state) id))
      id)))

;; `simplify` is applied by `derive1` to the id `derive-inner` finally
;; returns — but the `:sequence`/`:star-cons` nullable-left branch below
;; builds two intermediate nodes (`left-branch`, `right-branch`) via plain
;; `add-node` before merging them, and neither ever gets a simplify pass of
;; its own. A `left-branch` that becomes structurally dead (its own `dl`
;; simplifies to `:empty`, e.g. `l` was a plain terminal now fully
;; consumed) stays alive, un-pruned, in the pool — and because it is part
;; of the value threaded into the NEXT derivative step, every subsequent
;; step re-derives one more layer of it. Cost (and, on clz, native
;; recursion depth walking the accumulated layers) then grows with
;; already-consumed input length instead of staying flat — the O(n²)
;; blowup and clz StackOverflow from art/clz#198. Routing these two
;; intermediate nodes through `simplify` too — not just the final result —
;; lets a dead `left-branch` collapse to `:empty-id` the same step it dies,
;; so `:merge`'s own simplify rule then folds away to just `right-branch`
;; and nothing carries forward into the next step but live structure.
(defn- add-node-simplified [state node]
  (let [[state' id] (add-node state node)]
    [state' (simplify state' id)]))

(declare delta)
(declare derive1)

(defn- derive-inner [state id scalar]
  (let [node (node-of (:pool state) id)
        empty-id (:empty-id state)]
    (case (first node)
      :terminal (let [[_ s] node]
                  (if (= s scalar)
                    (add-node state [:eps-tree {:tag :terminal :value scalar}])
                    [state empty-id]))
      :sequence (let [[_ l r] node
                      [state1 dl] (derive1 state l scalar)]
                  (if (nullable? state l)
                    (let [[state2 left-branch] (add-node-simplified state1 [:sequence dl r])
                          [state3 eps-l] (add-node state2 [:eps-tree (delta state1 l)])
                          [state4 dr] (derive1 state3 r scalar)
                          [state5 right-branch] (add-node-simplified state4 [:sequence eps-l dr])]
                      (add-node-simplified state5 [:merge left-branch right-branch]))
                    (add-node state1 [:sequence dl r])))
      :choice (let [[_ l r] node
                    [state1 dl] (derive1 state l scalar)
                    [state2 dr] (derive1 state1 r scalar)]
                (add-node state2 [:choice dl dr]))
      :merge (let [[_ l r] node
                   [state1 dl] (derive1 state l scalar)
                   [state2 dr] (derive1 state1 r scalar)]
               (add-node state2 [:merge dl dr]))
      :zero-or-more (let [[_ body] node
                          [state1 db] (derive1 state body scalar)]
                      (add-node state1 [:star-cons db id]))
      :star-cons (let [[_ l r] node
                       [state1 dl] (derive1 state l scalar)]
                   (if (nullable? state l)
                     (let [[state2 left-branch] (add-node-simplified state1 [:star-cons dl r])
                           [state3 eps-l] (add-node state2 [:eps-tree (delta state1 l)])
                           [state4 dr] (derive1 state3 r scalar)
                           [state5 right-branch] (add-node-simplified state4 [:star-cons eps-l dr])]
                       (add-node-simplified state5 [:merge left-branch right-branch]))
                     (add-node state1 [:star-cons dl r])))
      :recursive (let [[_ label body] node
                       [state1 d] (derive1 state body scalar)]
                   (add-node state1 [:nonterminal-cont label d]))
      :nonterminal-cont (let [[_ label body] node
                              [state1 d] (derive1 state body scalar)]
                          (add-node state1 [:nonterminal-cont label d]))
      :reference (let [[_ _ target] node]
                   (derive1 state target scalar))
      [state empty-id])))

;; Knot-tying: a memo slot is reserved before recursing on EVERY call, not
;; only at `:recursive` nodes — a left-recursive grammar's derivative
;; becomes a cyclic pool graph reachable through ordinary
;; `:choice`/`:sequence`/`:merge` nodes on later steps. The placeholder tag
;; must be one `simplify` treats as opaque, or a still-being-computed
;; branch gets pruned as if it were `:empty`.
(defn- derive1 [state id scalar]
  (let [cached (get (:memo state) [id scalar])]
    (if cached
      [state cached]
      (case (tag-of (:pool state) id)
        ;; Leaves can never participate in a cycle: skip the reservation
        ;; so they do not inflate the per-step allocation count.
        (:empty :epsilon :eps-tree :pending) (derive-inner state id scalar)
        (let [[state0 placeholder] (add-node state [:pending])
              state1 (assoc-in state0 [:memo [id scalar]] placeholder)
              [state2 result] (derive-inner state1 id scalar)
              simplified (simplify state2 result)
              state3 (update state2 :pool assoc placeholder [:alias simplified])]
          [state3 placeholder])))))

;; ── Tree extraction ───────────────────────────────────────────────────
;; Only ever called on a nullable node. The star/merge chain is walked
;; iteratively: its length tracks repetitions matched (i.e. input length),
;; not grammar size, and plain recursion overflows clz's frame ceiling.


;; Extraction is a *search for a finite nullable witness*, not a walk of a
;; tree (art/clz#231). `derive1` deliberately makes the pool cyclic, and on
;; a left-recursive nullable grammar the preferred branch of a nullable
;; `:choice`/`:merge` can lead straight back into the node being extracted.
;;
;; Why a search terminates, and terminates with an answer: `lfp-nullable`
;; starts every node at `false`, so a node becomes nullable only through a
;; *finite* derivation. Every node reported nullable therefore has at least
;; one finite witness, and trying the other nullable branch when the
;; preferred one closes a cycle is guaranteed to find it.
;;
;; Results are `[:tree t]` or `[:cycle id]`. `[:cycle id]` is internal and
;; never reaches the public tree: it propagates up to the nearest choice
;; point, which tries its remaining nullable candidate. `active` is the set
;; of resolved ids on the *current path* — siblings each receive the parent
;; set, so a node shared between two branches of a DAG is not mistaken for
;; a cycle.
;;
;; Deterministic branch policy is unchanged: left-first among nullable
;; candidates, and the right branch is taken only when the left is not
;; nullable or cannot produce a finite witness.

(declare delta-result)

(defn- cycle-result? [r] (= (first r) :cycle))

;; Left-first over the nullable candidates, `[branch-tag id]` pairs. Returns
;; the first finite witness, or the last cycle if every candidate cycles.
(defn- first-finite [state node-id node-tag candidates active]
  (when (empty? candidates)
    ;; Neither branch nullable, yet extraction reached this node — the
    ;; caller violated `delta`'s "only on a nullable node" contract.
    (throw (ex-info "delta: called on a non-nullable or unknown node"
                    {:id node-id :tag node-tag})))
  (loop [cs candidates, last-cycle nil]
    (if (empty? cs)
      last-cycle
      (let [[tag id] (first cs)
            r (delta-result state id active)]
        (if (cycle-result? r)
          (recur (rest cs) r)
          [:tree tag (second r)])))))

;; The repetition chain stays a loop, not recursion: its length tracks
;; input repetitions, so recursing it would reintroduce the input-length
;; overflow that art/clz#198 removed. `seen` guards the right spine; left
;; items are extracted with the spine so far on their active path.
(defn- delta-star-chain [state id active]
  ;; `alts` is an explicit stack of un-taken nullable `:merge` branches,
  ;; each `[cur items seen]`. A both-nullable `:merge` inside the chain used
  ;; to commit to its left branch with no way back, so if that branch
  ;; cycled the whole chain reported a cycle even though the right branch
  ;; held a finite witness — the `:star-cons` right-branch's left item is an
  ;; `:eps-tree`, i.e. finite by construction. Backtracking is a stack
  ;; rather than recursion on purpose: chain length tracks input
  ;; repetitions, so recursing per link would reintroduce the
  ;; input-length overflow art/clz#198 removed.
  (loop [cur id, items [], seen #{}, alts ()]
    (let [pool (:pool state)
          rcur (resolve-id pool cur)
          resume (fn [fallback]
                   (if-let [a (first alts)]
                     [:resume a]
                     fallback))]
      (if (or (contains? active rcur) (contains? seen rcur))
        (let [r (resume [:cycle rcur])]
          (if (= (first r) :resume)
            (let [[c i sn] (second r)] (recur c i sn (rest alts)))
            r))
        (let [node (get pool rcur)
              seen' (conj seen rcur)]
          (case (first node)
            :zero-or-more [:tree {:tag :zero-or-more :children items}]
            :star-cons (let [[_ l r] node
                             lr (delta-result state l (into active seen'))]
                         (if (cycle-result? lr)
                           (let [r' (resume lr)]
                             (if (= (first r') :resume)
                               (let [[c i sn] (second r')] (recur c i sn (rest alts)))
                               r'))
                           (recur r (conj items (second lr)) seen' alts)))
            :merge (let [[_ l r] node
                         nl (nullable? state l)
                         nr (nullable? state r)]
                     (cond
                       ;; left-first, right kept as a resume point
                       (and nl nr) (recur l items seen' (conj alts [r items seen']))
                       nl (recur l items seen' alts)
                       :else (recur r items seen' alts)))
            (throw (ex-info "delta: unexpected tag on repetition chain"
                            {:id rcur :tag (first node)}))))))))

(defn- delta-result [state id active]
  (let [pool (:pool state)
        rid (resolve-id pool id)]
    (if (contains? active rid)
      [:cycle rid]
      (let [node (get pool rid)
            active' (conj active rid)]
        (case (first node)
          :epsilon [:tree {:tag :epsilon}]
          :eps-tree [:tree (second node)]
          ;; A node still being computed by an enclosing `derive1` has no
          ;; value yet, so no finite witness runs through it — the same
          ;; boundary as a cycle. `nullable-of` reports `:pending` as
          ;; non-nullable, so this should be unreachable; it is a boundary,
          ;; not a throw, so that if it is ever reached an enclosing choice
          ;; recovers instead of the parse dying.
          :pending [:cycle rid]
          :sequence (let [[_ l r] node
                          lr (delta-result state l active')]
                      (if (cycle-result? lr)
                        lr
                        (let [rr (delta-result state r active')]
                          (if (cycle-result? rr)
                            rr
                            [:tree {:tag :sequence
                                    :children [(second lr) (second rr)]}]))))
          :choice (let [[_ l r] node
                        cands (cond-> []
                                (nullable? state l) (conj [:left l])
                                (nullable? state r) (conj [:right r]))
                        r' (first-finite state rid (first node) cands active')]
                    (if (cycle-result? r')
                      r'
                      [:tree {:tag :choice :branch (second r') :child (nth r' 2)}]))
          ;; `:merge` is internal and never reaches the output tree, so the
          ;; surviving branch is spliced in without a wrapper.
          :merge (let [[_ l r] node
                       cands (cond-> []
                               (nullable? state l) (conj [:left l])
                               (nullable? state r) (conj [:right r]))
                       r' (first-finite state rid (first node) cands active')]
                   (if (cycle-result? r') r' [:tree (nth r' 2)]))
          :zero-or-more [:tree {:tag :zero-or-more :children []}]
          ;; `active`, NOT `active'`: the chain loop re-visits this very node
          ;; as its first step and tracks the spine in its own `seen`, so
          ;; handing it a set that already contains `rid` makes it report a
          ;; cycle immediately (caught by the `a*` control leg).
          :star-cons (delta-star-chain state rid active)
          :recursive (let [[_ label body] node
                           br (delta-result state body active')]
                       (if (cycle-result? br)
                         br
                         [:tree {:tag :nonterminal :label label
                                 :child (second br)}]))
          :nonterminal-cont (let [[_ label body] node
                                  br (delta-result state body active')]
                              (if (cycle-result? br)
                                br
                                [:tree {:tag :nonterminal :label label
                                        :child (second br)}]))
          :reference (let [[_ _ target] node]
                       (delta-result state target active'))
          (throw (ex-info "delta: called on a non-nullable or unknown node"
                          {:id rid :tag (first node)})))))))

(defn- delta [state id]
  (let [r (delta-result state id #{})]
    (if (cycle-result? r)
      ;; Contradicts the nullable least fixed point: the node was reported
      ;; nullable, so a finite witness must exist. Loud rather than a
      ;; fabricated tree.
      (throw (ex-info "delta: nullable node has no finite witness"
                      {:type no-finite-witness-type :id id :cycle-at (second r)}))
      (second r))))

;; ── parse ─────────────────────────────────────────────────────────────

(defn- validate-options [opts]
  (when-not (map? opts)
    (throw (ex-info "parse: options must be a map"
                    {:type invalid-options-type
                     :reason :unknown-key
                     :option opts})))
  (doseq [k (keys opts)]
    (when-not (= k :max-states)
      (throw (ex-info "parse: unknown option"
                      {:type invalid-options-type
                       :reason :unknown-key
                       :option k
                       :value (get opts k)}))))
  (when (contains? opts :max-states)
    (let [v (get opts :max-states)]
      (when-not (integer? v)
        (throw (ex-info "parse: :max-states must be an integer"
                        {:type invalid-options-type
                         :reason :non-integer
                         :option :max-states
                         :value v})))
      (when (< v 1)
        (throw (ex-info "parse: :max-states must be positive"
                        {:type invalid-options-type
                         :reason :non-positive
                         :option :max-states
                         :value v})))))
  (get opts :max-states default-max-states))

(defn- recompute-nullable [state]
  (assoc state :nullable
         (lfp-nullable (:pool state) (:next-id state) (:nullable state)
                       (:step-start-id state))))

(defn- run-derivation
  "Shared derivative loop for `parse` and `parse-stats`: threads state one
   input Unicode scalar at a time, enforcing `:max-states` identically for
   both callers (the check lives inside node allocation itself, so any
   caller sharing this loop gets it for free — see art/clz#179's
   per-step-not-cumulative decision). Returns the final threaded state;
   callers derive their own return shape from it."
  [compiled scalars max-states]
  (loop [state {:pool (:pool compiled)
                :next-id (:next-id compiled)
                :memo {}
                :nullable (:nullable compiled)
                :empty-id (:empty-id compiled)
                :current (:root compiled)
                :max-states max-states
                :step 0
                :step-start-id (:next-id compiled)}
         i 0]
    (if (>= i (count scalars))
      state
      (let [stepped (assoc state :step i :step-start-id (:next-id state))
            [state1 current] (derive1 stepped (:current stepped) (nth scalars i))]
        (recur (recompute-nullable (assoc state1 :current current))
               (inc i))))))

(defn parse
  "Parse `input` against a compiled grammar. Returns the canonical
   derivation tree, or `nil` if the input is not in the grammar's language.

   The 3-arity takes an options map; the only key is `:max-states`, the
   number of grammar-pool nodes a single derivative step may allocate
   (default 10,000). The count resets for each input Unicode scalar."
  ([compiled input] (parse compiled input {}))
  ([compiled input opts]
   (let [max-states (validate-options opts)
         scalars (decode-scalars input)
         final (run-derivation compiled scalars max-states)]
     (when (nullable? final (:current final))
       (delta final (:current final))))))

(defn parse-stats
  "Like `parse`, but returns a diagnostic map instead of the derivation
   tree: `{:accepted :nodes-allocated :input-length}`. `:nodes-allocated`
   is the grammar-pool growth across the whole parse (compiled grammar's
   `:next-id` to the final state's), not the per-step count `:max-states`
   bounds — a cheap, publishable performance number (art/clz#195 §2).

   Enforces `:max-states` exactly like `parse` (same default, same
   override, same `state-limit-exceeded` on an input `parse` would also
   reject) by sharing `parse`'s derivation loop rather than re-deriving:
   this diagnostic must never silently succeed past a cap `parse` enforces
   (art/clz#195's own finding — the prototype's `parse-stats` didn't do
   this, and the gap is part of what let clz#198 go undetected)."
  ([compiled input] (parse-stats compiled input {}))
  ([compiled input opts]
   (let [max-states (validate-options opts)
         scalars (decode-scalars input)
         final (run-derivation compiled scalars max-states)]
     {:accepted (boolean (nullable? final (:current final)))
      :nodes-allocated (- (:next-id final) (:next-id compiled))
      :input-length (count scalars)})))
