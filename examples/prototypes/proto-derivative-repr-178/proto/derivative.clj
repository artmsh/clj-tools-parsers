;; Throwaway prototype for clz#178 — pure-Clojure Brzozowski-derivative
;; grammar representation.
;;
;; QUESTION: does an integer-id node pool, threaded via pure state-passing
;; (no atoms, no mutable refs — "mutable-ref-free" per the ticket's
;; candidate (a)), with per-derive1-call memoized knot-tying, hold up for
;; recursive-grammar correctness, visible allocation control, memoization,
;; and simplification — and does it run unmodified on JVM Clojure,
;; Babashka, and clz?
;;
;; Canonical grammar EDN per clz#175 (resolved): [:epsilon] [:empty]
;; [:terminal scalar] [:sequence l r] [:choice l r] [:zero-or-more g]
;; [:recursive label body] [:reference label].
;;
;; Public tree contract per clz#176's FINAL resolution (the reopened/
;; reconciled one, comment 2824): {:tag :epsilon} {:tag :terminal :value s}
;; {:tag :sequence :children [l r]} {:tag :choice :branch :left|:right
;; :child t} {:tag :zero-or-more :children [...]} {:tag :nonterminal
;; :label kw :child t}.
;;
;; This is throwaway. Do not build on it — the validated design (or its
;; corrected form) is what ships into the real
;; corevector.parsers.derivative (namespace/repo per clz#180's
;; renaming — see the coordination note on clz#178's resolution).

(ns proto.derivative)

(def ^:dynamic *dbg* false)

;; ---------------------------------------------------------------------
;; Public grammar constructors — thin, just build canonical EDN vectors.
;; ---------------------------------------------------------------------

(defn epsilon [] [:epsilon])
(defn empty-g [] [:empty])
(defn terminal [scalar] [:terminal scalar])
(defn sequence-g [l r] [:sequence l r])
(defn choice [l r] [:choice l r])
(defn zero-or-more [g] [:zero-or-more g])
(defn recursive [label body] [:recursive label body])
(defn reference [label] [:reference label])

;; ---------------------------------------------------------------------
;; Unicode scalar decode — clz#177's proven ~15-line mechanism, adapted
;; to emit one-scalar STRINGS (not codepoint ints), so terminal
;; construction/comparison and tree output never touch char literals or
;; `str` on a char (documented clz landmine: (str \a) => "\a", 2 chars).
;; ---------------------------------------------------------------------

(defn decode-scalars [s]
  (let [n (count s)]
    (loop [i 0 acc []]
      (if (>= i n)
        acc
        (let [c (nth s i)
              cp (int c)]
          (if (and (>= cp 55296) (<= cp 56319))
            (recur (+ i 2) (conj acc (subs s i (+ i 2))))
            (let [step (count (str c))]
              (recur (+ i step) (conj acc (subs s i (+ i step)))))))))))

(defn literal [s]
  (let [cs (decode-scalars s)]
    (if (empty? cs)
      (epsilon)
      (reduce (fn [acc c] (sequence-g acc (terminal c)))
              (terminal (first cs))
              (rest cs)))))

(defn optional [g] (choice g (epsilon)))
(defn one-or-more [g] (sequence-g g (zero-or-more g)))

;; ---------------------------------------------------------------------
;; compile-grammar — intern nested grammar EDN into an integer-id pool.
;; Lexical-scope check for :recursive/:reference (unbound + shadowing).
;; ---------------------------------------------------------------------

(defn- add-node [ctx node]
  (let [id (:next-id ctx)]
    [(-> ctx (update :pool assoc id node) (update :next-id inc)) id]))

(defn- intern-node [ctx scope node]
  (let [[tag a b] node]
    (case tag
      :epsilon (add-node ctx [:epsilon])
      :empty (add-node ctx [:empty])
      :terminal (add-node ctx [:terminal a])
      :sequence (let [[ctx1 l] (intern-node ctx scope a)
                      [ctx2 r] (intern-node ctx1 scope b)]
                  (add-node ctx2 [:sequence l r]))
      :choice (let [[ctx1 l] (intern-node ctx scope a)
                    [ctx2 r] (intern-node ctx1 scope b)]
                (add-node ctx2 [:choice l r]))
      :zero-or-more (let [[ctx1 body] (intern-node ctx scope a)]
                      (add-node ctx1 [:zero-or-more body]))
      :recursive (let [label a body-expr b]
                   (when (contains? scope label)
                     (throw (ex-info "compile-grammar: shadowed/duplicate recursive label"
                                      {:label label})))
                   (let [[ctx1 id] (add-node ctx [:empty])
                         scope' (assoc scope label id)
                         [ctx2 body-id] (intern-node ctx1 scope' body-expr)
                         ctx3 (update ctx2 :pool assoc id [:recursive label body-id])]
                     [ctx3 id]))
      :reference (let [label a]
                   (if-let [target (get scope label)]
                     (add-node ctx [:reference label target])
                     (throw (ex-info "compile-grammar: unbound reference"
                                      {:label label})))))))

;; KEY FINDING #3 (see resolution comment): a placeholder's simplified
;; result can itself be ANOTHER still-in-flight placeholder (when the
;; result of deriving something is a memo-hit return of an outer
;; placeholder that hasn't been finalized yet — this happens for
;; genuinely self-referential/left-recursive chains). COPYING that
;; placeholder's current (stale, still :pending) content at finalize
;; time bakes in a wrong snapshot. The fix: finalize as an :alias
;; indirection, resolved lazily at read time (after the aliased id has
;; had a chance to become real) — not a content copy.
;;
;; clz#231: that indirection is what makes the pool a genuine cyclic
;; GRAPH, so following it needs a cycle guard. An alias loop is not a
;; grammar choice — there is no meaningful branch to fall back to — so
;; it is a pool invariant violation and must be loud rather than
;; silently resolved to an arbitrary member of the loop.
(defn- resolve-id [pool id]
  (loop [cur id seen #{}]
    (when (contains? seen cur)
      (throw (ex-info "resolve-id: alias cycle" {:id id :cycle-at cur})))
    (let [node (get pool cur)]
      (if (= (first node) :alias)
        (recur (second node) (conj seen cur))
        cur))))

(defn- node-of [pool id] (get pool (resolve-id pool id)))
(defn- tag-of [pool id] (first (node-of pool id)))

(defn- nullable-of [pool nullable id]
  (let [node (node-of pool id)]
    (case (first node)
      :empty false
      :epsilon true
      :eps-tree true
      :pending false
      :terminal false
      :sequence (let [[_ l r] node] (and (get nullable l false) (get nullable r false)))
      :choice (let [[_ l r] node] (or (get nullable l false) (get nullable r false)))
      :merge (let [[_ l r] node] (or (get nullable l false) (get nullable r false)))
      :star-cons (let [[_ l r] node] (and (get nullable l false) (get nullable r false)))
      :zero-or-more true
      :recursive (let [[_ _ body] node] (get nullable body false))
      :nonterminal-cont (let [[_ _ body] node] (get nullable body false))
      :reference (let [[_ _ target] node] (get nullable target false))
      false)))

(defn- lfp-nullable [pool next-id]
  (loop [nullable {}]
    (let [[nullable' changed?]
          (reduce (fn [[nul ch] id]
                    (let [old (get nul id false)
                          new (nullable-of pool nul id)]
                      (if (not= old new) [(assoc nul id new) true] [nul ch])))
                  [nullable false]
                  (range next-id))]
      (if changed? (recur nullable') nullable'))))

(defn compile-grammar [expr]
  (let [ctx0 {:pool {} :next-id 0}
        [ctx1 empty-id] (add-node ctx0 [:empty])
        [ctx2 root] (intern-node ctx1 {} expr)]
    {:pool (:pool ctx2)
     :next-id (:next-id ctx2)
     :root root
     :empty-id empty-id
     :nullable (lfp-nullable (:pool ctx2) (:next-id ctx2))}))

;; ---------------------------------------------------------------------
;; Per-parse derivative step. state = {:pool :next-id :memo :nullable
;; :empty-id :current :max-states}. Every value here is a plain
;; immutable Clojure map/vector — no atoms, no volatiles, no mutation.
;; derive1 threads `state` through every recursive call and returns
;; [state' result-id]; that's the whole "mutable-ref-free" trick.
;;
;; KEY FINDING #1 (see resolution comment): the placeholder reserved
;; before recursing into a node must carry a tag simplify treats as
;; OPAQUE (here :pending), not :empty — collapsing on a still-being-
;; computed placeholder's provisional tag silently prunes legal
;; left-recursive branches.
;;
;; KEY FINDING #2: the "reserve a memo slot before recursing" knot-tying
;; trick must apply to EVERY derive1 call, not just to :recursive/fix
;; nodes. A left-recursive grammar's derivative, once compiled away by
;; the first step's knot-tying, becomes a cyclic pool graph reachable
;; through *ordinary* :choice/:sequence/:merge nodes on later steps;
;; those need the same protection or a second self-reference (e.g. the
;; second '+' — no, second call into the SAME already-cyclic node on a
;; later character) infinite-loops instead of hitting the memo.
;; ---------------------------------------------------------------------

(defn- nullable? [state id] (get (:nullable state) id false))

(defn- simplify [state id]
  (let [pool (:pool state)
        tg (fn [i] (tag-of pool i))]
    (case (tg id)
      :choice (let [[_ l r] (node-of pool id)]
                (cond (= (tg l) :empty) r
                      (= (tg r) :empty) l
                      (= l r) l
                      :else id))
      :merge (let [[_ l r] (node-of pool id)]
               (cond (= (tg l) :empty) r
                     (= (tg r) :empty) l
                     (= l r) l
                     :else id))
      :sequence (let [[_ l r] (node-of pool id)]
                  (cond (or (= (tg l) :empty) (= (tg r) :empty)) (:empty-id state)
                        (= (tg l) :epsilon) r
                        (= (tg r) :epsilon) l
                        :else id))
      :star-cons (let [[_ l r] (node-of pool id)]
                   (if (or (= (tg l) :empty) (= (tg r) :empty)) (:empty-id state) id))
      id)))

(declare delta)
(declare derive1)

(defn- derive-inner [state id cp]
  (let [node (node-of (:pool state) id)
        empty-id (:empty-id state)]
    (case (first node)
      :empty [state empty-id]
      :epsilon [state empty-id]
      :eps-tree [state empty-id]
      :pending [state empty-id]
      :terminal (let [[_ scalar] node]
                  (if (= scalar cp)
                    (add-node state [:eps-tree {:tag :terminal :value cp}])
                    [state empty-id]))
      :sequence (let [[_ l r] node
                      [state1 dl] (derive1 state l cp)]
                  (when *dbg* (println "  SEQ id=" id "l=" l "r=" r "cp=" cp "dl=" dl "nullable-l=" (nullable? state l)))
                  (if (nullable? state l)
                    (let [[state2 left-branch] (add-node state1 [:sequence dl r])
                          tree-l (delta state1 l)
                          [state3 eps-l] (add-node state2 [:eps-tree tree-l])
                          [state4 dr] (derive1 state3 r cp)
                          [state5 right-branch] (add-node state4 [:sequence eps-l dr])]
                      (when *dbg* (println "    SEQ merge left-branch=" left-branch "right-branch=" right-branch "dr=" dr))
                      (add-node state5 [:merge left-branch right-branch]))
                    (add-node state1 [:sequence dl r])))
      :choice (let [[_ l r] node
                    [state1 dl] (derive1 state l cp)
                    [state2 dr] (derive1 state1 r cp)]
                (add-node state2 [:choice dl dr]))
      :merge (let [[_ l r] node
                   [state1 dl] (derive1 state l cp)
                   [state2 dr] (derive1 state1 r cp)]
               (add-node state2 [:merge dl dr]))
      :zero-or-more (let [[_ body] node
                          [state1 db] (derive1 state body cp)]
                      (add-node state1 [:star-cons db id]))
      :star-cons (let [[_ l r] node
                       [state1 dl] (derive1 state l cp)]
                   (if (nullable? state l)
                     (let [[state2 left-branch] (add-node state1 [:star-cons dl r])
                           tree-l (delta state1 l)
                           [state3 eps-l] (add-node state2 [:eps-tree tree-l])
                           [state4 dr] (derive1 state3 r cp)
                           [state5 right-branch] (add-node state4 [:star-cons eps-l dr])]
                       (add-node state5 [:merge left-branch right-branch]))
                     (add-node state1 [:star-cons dl r])))
      :recursive (let [[_ label body] node
                       [state1 d] (derive1 state body cp)]
                   (add-node state1 [:nonterminal-cont label d]))
      :nonterminal-cont (let [[_ label body] node
                              [state1 d] (derive1 state body cp)]
                          (add-node state1 [:nonterminal-cont label d]))
      :reference (let [[_ _ target] node]
                   (derive1 state target cp)))))

(defn- derive1 [state id cp]
  (if-let [cached (get (:memo state) [id cp])]
    (do (when *dbg* (println "  MEMO-HIT (" id cp ") ->" cached))
        [state cached])
    (let [[state0 placeholder] (add-node state [:pending])
          state1 (assoc-in state0 [:memo [id cp]] placeholder)
          _ (when *dbg* (println "  RESERVE (" id cp ") -> placeholder" placeholder "for node" (node-of (:pool state) id)))
          [state2 result] (derive-inner state1 id cp)
          simplified (simplify state2 result)
          state3 (update state2 :pool assoc placeholder [:alias simplified])]
      (when *dbg* (println "  FINALIZE placeholder" placeholder "= result" result "-> simplified" simplified
                            "-> content" (node-of (:pool state3) placeholder)))
      [state3 placeholder])))

;; delta — tree extraction, only ever called on a nullable node.
;;
;; KEY FINDING #4 (see resolution comment): a first cut at :star-cons
;; used plain structural recursion (`{:children (cons (delta l)
;; (:children (delta r)))}`), which is correct — but its recursion
;; depth is proportional to INPUT LENGTH (one stack frame per
;; repetition matched), not grammar size, unlike every other part of
;; derive1/derive-inner/delta (whose depth tracks grammar structure,
;; bounded and memoization-capped). 150 repetitions of a single-char
;; :zero-or-more genuinely overflowed clz's ~75-frame nested-CPS
;; ceiling while it ran fine on JVM Clojure and Babashka. Walking the
;; star-cons/merge chain with an explicit loop (below) instead of
;; recursion fixes it without touching the rest of the design.
;; KEY FINDING #5 (clz#231): the walk above assumed the pool is a TREE.
;; It is not — KEY FINDING #2's knot-tying deliberately makes the
;; derivative of a nullable left-recursive grammar a cyclic GRAPH, so
;; `S -> epsilon | S a*` sent delta round `:nonterminal-cont` ->
;; `:choice` -> `:merge` -> `:merge` forever on one scalar of input (on
;; JVM and bb too — unbounded recursion, not clz's frame ceiling).
;;
;; The guard is not "stop on a revisit and emit a sentinel": that would
;; put an implementation artifact in the public tree, and it would give
;; a cyclic explanation where a finite one exists. `lfp-nullable` starts
;; every node at false, so a node is nullable only via a FINITE proof —
;; every nullable node therefore has at least one finite witness. So
;; extraction carries the ids active on its current path, a revisit
;; marks only THAT candidate as cyclic, and nullable `:choice`/`:merge`
;; fall through to their other nullable branch. Left-first preference is
;; unchanged; the fallback fires only when the preferred branch cycles.
;;
;; Internal result protocol, never public: [:tree t] | [:cycle id].

(defn- tree-result? [result] (= :tree (first result)))

(declare delta-result)

;; Nullable branches of a two-child node, in the deterministic
;; left-first order the public tree contract promises.
(defn- nullable-candidates [state l r]
  (cond-> []
    (nullable? state l) (conj l)
    (nullable? state r) (conj r)))

;; First candidate with a finite witness, as [:tree t winner-id];
;; [:cycle cycle-id] when every candidate cycles. Callers normalise the
;; three-element success back to the two-element protocol.
(defn- first-finite-delta [state ids active cycle-id]
  (loop [remaining ids]
    (if (empty? remaining)
      [:cycle cycle-id]
      (let [result (delta-result state (first remaining) active)]
        (if (tree-result? result)
          [:tree (second result) (first remaining)]
          (recur (rest remaining)))))))

;; KEY FINDING #4 still holds: this walk must stay stack-flat in INPUT
;; length. So the cycle guard and the branch fallback both live in an
;; explicit frame stack rather than in recursion. Each frame carries its
;; own `items`/`seen`, so backtracking to a `:merge`'s other branch
;; resumes with exactly the repetitions collected before that merge —
;; delegating the branch to `delta-result` instead would restart the
;; chain with an empty `items` and silently drop them.
(defn- delta-star-chain-result [state id active]
  (loop [frames [[id [] #{}]] last-id id]
    (if (empty? frames)
      [:cycle last-id]
      (let [[cur items seen] (peek frames)
            others (pop frames)
            pool (:pool state)
            resolved (resolve-id pool cur)]
        (if (or (contains? active resolved) (contains? seen resolved))
          (recur others resolved)
          (let [node (get pool resolved)
                seen' (conj seen resolved)]
            (case (first node)
              :zero-or-more [:tree {:tag :zero-or-more :children items}]
              :star-cons (let [[_ l r] node
                               item (delta-result state l (conj active resolved))]
                           (if (tree-result? item)
                             (recur (conj others [r (conj items (second item)) seen'])
                                    resolved)
                             (recur others resolved)))
              :merge (let [[_ l r] node
                           frames' (reduce (fn [fs c] (conj fs [c items seen']))
                                           others
                                           (reverse (nullable-candidates state l r)))]
                       (recur frames' resolved))
              (throw (ex-info "delta-star-chain: unexpected tag on star chain"
                               {:id resolved :tag (first node)})))))))))

(defn- delta-result [state id active]
  (let [pool (:pool state)
        resolved (resolve-id pool id)]
    (if (contains? active resolved)
      [:cycle resolved]
      (let [node (get pool resolved)
            active' (conj active resolved)]
        (case (first node)
          :epsilon [:tree {:tag :epsilon}]
          :eps-tree [:tree (second node)]
          :sequence (let [[_ l r] node
                          left (delta-result state l active')]
                      (if-not (tree-result? left)
                        left
                        (let [right (delta-result state r active')]
                          (if (tree-result? right)
                            [:tree {:tag :sequence
                                    :children [(second left) (second right)]}]
                            right))))
          :choice (let [[_ l r] node
                        result (first-finite-delta
                                state (nullable-candidates state l r) active' resolved)]
                    (if (tree-result? result)
                      [:tree {:tag :choice
                              :branch (if (= (nth result 2) l) :left :right)
                              :child (second result)}]
                      result))
          :merge (let [[_ l r] node
                       result (first-finite-delta
                               state (nullable-candidates state l r) active' resolved)]
                   (if (tree-result? result) [:tree (second result)] result))
          :zero-or-more [:tree {:tag :zero-or-more :children []}]
          :star-cons (delta-star-chain-result state resolved active)
          (:recursive :nonterminal-cont)
          (let [[_ label body] node
                result (delta-result state body active')]
            (if (tree-result? result)
              [:tree {:tag :nonterminal :label label :child (second result)}]
              result))
          :reference (let [[_ _ target] node] (delta-result state target active'))
          (throw (ex-info "delta called on non-nullable/unknown node"
                           {:id resolved :tag (first node)})))))))

(defn- delta [state id]
  (let [result (delta-result state id #{})]
    (if (tree-result? result)
      (second result)
      ;; Contradicts the nullable fixed point: a node cannot be nullable
      ;; without a finite proof. Be loud rather than invent a tree.
      (throw (ex-info "delta: nullable node has no finite witness"
                       {:id id :cycle-at (second result)})))))

;; ---------------------------------------------------------------------
;; parse — the only entry point a caller needs.
;; ---------------------------------------------------------------------

(defn parse
  ([compiled input] (parse compiled input {}))
  ([compiled input opts]
   (let [max-states (get opts :max-states 10000)
         scalars (decode-scalars input)
         init {:pool (:pool compiled) :next-id (:next-id compiled) :memo {}
               :nullable (:nullable compiled) :empty-id (:empty-id compiled)
               :current (:root compiled) :max-states max-states}
         step (fn [state cp]
                (when (> (:next-id state) (:max-states state))
                  (throw (ex-info "clz.parsers.derivative/state-limit-exceeded"
                                   {:limit (:max-states state)})))
                (let [[state1 new-current] (derive1 state (:current state) cp)
                      state2 (assoc state1 :current new-current)
                      pool (:pool state2)
                      nullable' (loop [nullable (:nullable state2)]
                                  (let [[nullable2 changed?]
                                        (reduce (fn [[nul ch] id]
                                                  (let [old (get nul id false)
                                                        new (nullable-of pool nul id)]
                                                    (if (not= old new) [(assoc nul id new) true] [nul ch])))
                                                [nullable false]
                                                (range (:next-id state2)))]
                                    (if changed? (recur nullable2) nullable2)))]
                  (assoc state2 :nullable nullable')))
         final (reduce step init scalars)]
     (if (nullable? final (:current final))
       (delta final (:current final))
       nil))))

;; stats — visible allocation control: how many pool nodes this parse
;; actually allocated, cheap O(1) to read off the final state.
(defn parse-stats
  ([compiled input] (parse-stats compiled input {}))
  ([compiled input opts]
   (let [max-states (get opts :max-states 10000)
         scalars (decode-scalars input)
         init {:pool (:pool compiled) :next-id (:next-id compiled) :memo {}
               :nullable (:nullable compiled) :empty-id (:empty-id compiled)
               :current (:root compiled) :max-states max-states}
         step (fn [state cp]
                (let [[state1 new-current] (derive1 state (:current state) cp)
                      state2 (assoc state1 :current new-current)
                      pool (:pool state2)
                      nullable' (loop [nullable (:nullable state2)]
                                  (let [[nullable2 changed?]
                                        (reduce (fn [[nul ch] id]
                                                  (let [old (get nul id false)
                                                        new (nullable-of pool nul id)]
                                                    (if (not= old new) [(assoc nul id new) true] [nul ch])))
                                                [nullable false]
                                                (range (:next-id state2)))]
                                    (if changed? (recur nullable2) nullable2)))]
                  (assoc state2 :nullable nullable')))
         final (reduce step init scalars)]
     {:accepted (nullable? final (:current final))
      :compiled-pool-size (:next-id compiled)
      :final-pool-size (:next-id final)
      :nodes-allocated (- (:next-id final) (:next-id compiled))
      :input-length (count scalars)})))
