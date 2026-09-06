(ns corevector.parsers.packrat
  "Portable packrat parser: memoized parsing expression grammars (PEG).

   Runs unmodified on JVM Clojure, Babashka and clz. No dependencies beyond
   `clojure.core`, no atoms, no mutable refs: a compiled grammar is an
   integer-id node pool (an immutable map), and the parser is an explicit
   stack machine that threads its memo table through return values — no
   native recursion at parse time, so input length and recursion depth are
   bounded by the heap, not by any runtime's frame ceiling.

   Grammar expressions are canonical EDN vectors, sharing the derivative
   engine's shapes where the two families overlap:

     [:epsilon]  [:any]  [:terminal scalar]  [:sequence left right]
     [:choice left right]  [:zero-or-more grammar]  [:and grammar]
     [:not grammar]  [:recursive label body]  [:reference label]

   PEG semantics: `:choice` is ORDERED (the right branch is tried only when
   the left FAILS — never to find a longer match), `:zero-or-more` is greedy
   and never gives iterations back, `:and`/`:not` are lookahead predicates
   that consume nothing. Every composite node's result is memoized per input
   position, so a parse is linear in input length times grammar size.

   `parse` returns an immutable EDN derivation tree or `nil` for rejection."
  (:refer-clojure :exclude [sequence])
  (:require [corevector.parsers.unicode :as unicode]))

;; ── Error types ───────────────────────────────────────────────────────
;; Spelled out in full, never via `::` — clz's auto-resolved-keyword reader
;; does not qualify to the enclosing namespace (art/clz#201).

(def ^:private invalid-grammar-type
  :corevector.parsers.packrat/invalid-grammar)

(def ^:private left-recursion-type
  :corevector.parsers.packrat/left-recursion)

;; Docstrings go in comments, never in a `def` form: clz's `def` has no
;; docstring arity and silently binds the string as the value.

;; Ceiling on a grammar expression's static AST nesting. The parser itself
;; never recurses natively, so this bounds only `compile-grammar`'s
;; `intern-node`, whose per-frame cost matches the derivative engine's
;; `intern-node` — the value is inherited from that calibration
;; (art/clz#210: survives 11912, fails at 11913; 5000 keeps ~2.4x margin).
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
  "Expression matching the empty input."
  []
  [:epsilon])

(defn any
  "Expression matching any single Unicode scalar."
  []
  [:any])

(defn terminal
  "Expression matching exactly `scalar`, a one-Unicode-scalar string."
  [scalar]
  [:terminal scalar])

(defn sequence
  "Expression matching `left` followed by `right`."
  [left right]
  [:sequence left right])

(defn choice
  "Ordered choice: `left`, or `right` only if `left` fails."
  [left right]
  [:choice left right])

(defn zero-or-more
  "Greedy repetition of `grammar`, zero or more times."
  [grammar]
  [:zero-or-more grammar])

(defn and-predicate
  "Positive lookahead: succeeds without consuming when `grammar` matches."
  [grammar]
  [:and grammar])

(defn not-predicate
  "Negative lookahead: succeeds without consuming when `grammar` fails."
  [grammar]
  [:not grammar])

(defn recursive
  "Expression binding `label` to `body`; `body` may refer to itself via
   `(reference label)`."
  [label body]
  [:recursive label body])

(defn reference
  "Occurrence of the enclosing `recursive` binder named `label`."
  [label]
  [:reference label])

;; ── Derived constructors ──────────────────────────────────────────────

;; Balanced, not a left (or right) fold: a linear-chain `literal` has AST
;; depth O(n) in string length, so any string past `max-grammar-depth`
;; would be permanently uncompilable (art/clz#198). Balanced halving keeps
;; depth O(log n).
(defn- balanced-cat [terms]
  (let [n (count terms)]
    (if (= n 1)
      (nth terms 0)
      (let [mid (quot n 2)]
        (sequence (balanced-cat (subvec terms 0 mid))
                  (balanced-cat (subvec terms mid n)))))))

(defn literal
  "Expression matching the string `s`, one terminal per Unicode scalar."
  [s]
  (let [scalars (unicode/decode-scalars s)]
    (if (empty? scalars)
      (epsilon)
      (balanced-cat (mapv terminal scalars)))))

(defn optional
  "Expression matching `grammar` if it matches, else the empty input."
  [grammar]
  (choice grammar (epsilon)))

(defn one-or-more
  "Greedy repetition of `grammar`, one or more times."
  [grammar]
  (sequence grammar (zero-or-more grammar)))

(defn end-of-input
  "Expression matching only at the end of the input; consumes nothing."
  []
  (not-predicate (any)))

;; ── Node pool ─────────────────────────────────────────────────────────

(defn- add-node [ctx node]
  (let [id (:next-id ctx)]
    [(-> ctx (update :pool assoc id node) (update :next-id inc)) id]))

;; ── Static analysis over the pool ─────────────────────────────────────
;; Three least fixed points from `false`, each scanning every id until
;; nothing changes. Pool nodes only ever reference earlier ids or, through
;; `:recursive`, a binder that encloses them, so the scans converge.

(defn- lfp [pool next-id step]
  (loop [facts {}]
    (let [[facts' changed?]
          (reduce (fn [[fs ch] id]
                    (let [old (get fs id false)
                          new (step pool fs id)]
                      (if (not= old new) [(assoc fs id new) true] [fs ch])))
                  [facts false]
                  (range next-id))]
      (if changed? (recur facts') facts'))))

;; MAY succeed without consuming input. An over-approximation on purpose: a
;; predicate always counts (it never consumes), and a `:sequence` is nullable
;; when both halves are, whether or not those two facts can hold at once.
;; Every consumer of this fact — repetition safety and left-recursion
;; detection — is a rejection check, so over-approximating errs toward
;; rejecting a grammar that would have been fine, never toward accepting one
;; that loops.
(defn- nullable-step [pool nullable id]
  (let [node (get pool id)]
    (case (first node)
      :epsilon true
      :zero-or-more true
      :and true
      :not true
      :sequence (let [[_ l r] node] (and (get nullable l false) (get nullable r false)))
      :choice (let [[_ l r] node] (or (get nullable l false) (get nullable r false)))
      :recursive (let [[_ _ body] node] (get nullable body false))
      :reference (let [[_ _ target] node] (get nullable target false))
      false)))

;; NEVER fails, on any input at any position. Under-approximated: `:not` is
;; reported as fallible even over a body that itself always fails. The one
;; consumer is `:unreachable-branch`, so under-approximating errs toward
;; accepting a grammar with a dead branch, never toward rejecting a live one.
(defn- always-step [pool always id]
  (let [node (get pool id)]
    (case (first node)
      :epsilon true
      :zero-or-more true
      :and (let [[_ body] node] (get always body false))
      :sequence (let [[_ l r] node] (and (get always l false) (get always r false)))
      :choice (let [[_ l r] node] (or (get always l false) (get always r false)))
      :recursive (let [[_ _ body] node] (get always body false))
      :reference (let [[_ _ target] node] (get always target false))
      false)))

;; Children an expression may invoke at the SAME input position it was
;; invoked at — the edges along which a nonterminal can re-enter itself
;; without consuming, i.e. left recursion. `:sequence`'s right half counts
;; only when its left half may succeed empty.
(defn- same-position-children [pool nullable id]
  (let [node (get pool id)]
    (case (first node)
      :sequence (let [[_ l r] node] (if (get nullable l false) [l r] [l]))
      :choice (let [[_ l r] node] [l r])
      :zero-or-more [(second node)]
      :and [(second node)]
      :not [(second node)]
      :recursive [(nth node 2)]
      :reference [(nth node 2)]
      [])))

;; Iterative DFS from `start` along same-position edges; true when `start`
;; is reachable from itself. Explicit stack, never native recursion: this
;; runs at compile time on grammars that may be as deep as
;; `max-grammar-depth` allows.
(defn- reaches-itself? [pool nullable start]
  (loop [stack (seq (same-position-children pool nullable start))
         seen #{}]
    (if (nil? stack)
      false
      (let [id (first stack)
            stack (next stack)]
        (cond
          (= id start) true
          (contains? seen id) (recur stack seen)
          :else (recur (seq (concat (same-position-children pool nullable id) stack))
                       (conj seen id)))))))

;; ── compile-grammar ───────────────────────────────────────────────────

(def ^:private grammar-tags
  {:epsilon 1 :any 1 :terminal 2 :sequence 3 :choice 3
   :zero-or-more 2 :and 2 :not 2 :recursive 3 :reference 2})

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
    (let [remember (fn [c id] (update c :sources assoc id [form path]))
          unary (fn [] (let [[c1 body] (intern-node ctx scope a (conj path 1))
                             [c2 id] (add-node c1 [tag body])]
                         [(remember c2 id) id]))
          binary (fn [] (let [[c1 l] (intern-node ctx scope a (conj path 1))
                              [c2 r] (intern-node c1 scope b (conj path 2))
                              [c3 id] (add-node c2 [tag l r])]
                          [(remember c3 id) id]))]
      (case tag
        :epsilon (let [[c id] (add-node ctx [:epsilon])] [(remember c id) id])
        :any (let [[c id] (add-node ctx [:any])] [(remember c id) id])
        :terminal (do
                    (when-not (unicode/one-scalar-string? a)
                      (throw-invalid-grammar :malformed-terminal form path {}))
                    (let [[c id] (add-node ctx [:terminal a])] [(remember c id) id]))
        :sequence (binary)
        :choice (binary)
        :zero-or-more (unary)
        :and (unary)
        :not (unary)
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

;; PEG well-formedness (Ford 2004 §3.6), as compile-time rejections:
;;   :nullable-repetition — `(zero-or-more g)` with `g` possibly empty loops
;;                          forever, since an iteration must consume to stop.
;;   :left-recursion      — a nonterminal that can re-enter itself at the
;;                          same position recurses forever; packrat memoizes
;;                          completed results only, so it cannot help.
;;   :unreachable-branch  — ordered choice whose left branch never fails
;;                          makes its right branch dead code.
(defn- check-well-formed [ctx nullable always]
  (let [pool (:pool ctx)
        sources (:sources ctx)]
    (doseq [id (range (:next-id ctx))]
      (let [node (get pool id)
            [form path] (get sources id)]
        (when form
          (case (first node)
            :zero-or-more (when (get nullable (second node) false)
                            (throw-invalid-grammar :nullable-repetition form path {}))
            :choice (when (get always (second node) false)
                      (throw-invalid-grammar :unreachable-branch form path {}))
            :recursive (when (reaches-itself? pool nullable id)
                         (throw-invalid-grammar :left-recursion form path
                                                {:label (second node)}))
            nil))))))

(defn compile-grammar
  "Validate a grammar expression and compile it to an opaque, immutable,
   reusable grammar value. Throws `ex-info` of type
   `:corevector.parsers.packrat/invalid-grammar` on any rejection."
  [expr]
  (check-depth expr)
  (let [[ctx root] (intern-node {:pool {} :next-id 0 :sources {}} {} expr [])
        pool (:pool ctx)
        next-id (:next-id ctx)
        nullable (lfp pool next-id nullable-step)
        always (lfp pool next-id always-step)]
    (check-well-formed ctx nullable always)
    {:pool pool
     :next-id next-id
     :root root}))

;; ── Parse machine ─────────────────────────────────────────────────────
;; An explicit-stack evaluator. `stack` is a cons list of frames (a list,
;; not a vector: clz's vector `pop` and `empty?` are O(n) — measured at
;; ~0.5ms per `pop` at 400 elements — which turned this loop quadratic in
;; input length there). The top frame is either `[:eval id pos]` — evaluate node `id` at input position
;; `pos` — or a continuation waiting for the result just produced. A result
;; is `[:ok tree end]` or `:fail`, held in `result` between frames; `nil`
;; while the top frame is an `:eval`.
;;
;; Memoization keys on `[id pos]` for every composite node — the classic
;; packrat table, with every subexpression treated as its own parsing
;; function. Leaves (`:epsilon`, `:terminal`, `:any`) are O(1) and are not
;; memoized; `:reference` is an indirection to a `:recursive` node, which
;; is. A slot holds `:in-progress` from the moment evaluation starts until
;; its `[:memo id pos]` continuation stores the answer, so re-entry at the
;; same position — left recursion — is caught as a typed error rather than
;; a spin. `check-well-formed` rejects every grammar that could reach it,
;; so this is a guard on an invariant, not a supported path.
;;
;; `:furthest` is the greatest position at which a `:terminal`/`:any` failed
;; to match — the standard PEG error-position heuristic. Failures inside a
;; lookahead predicate are excluded: the predicate frames snapshot
;; `:furthest` on entry and restore it on exit, since a `:not` body failing
;; is the predicate SUCCEEDING, not an error.

(defn- fail-at [state pos]
  (let [f (:furthest state)]
    (if (or (nil? f) (> pos f)) (assoc state :furthest pos) state)))

(defn- memoize-result [state id pos result]
  (assoc state :memo (assoc (:memo state) [id pos] result)))

(defn- run
  "Evaluate node `root` at position 0 over `state`. Returns [state result]."
  [state root]
  (let [pool (:pool state)
        input (:input state)
        n (count input)]
    (loop [state state
           stack (cons [:eval root 0] nil)
           result nil]
      (if (nil? stack)
        [state result]
        (let [frame (first stack)
              stack (next stack)]
          (case (nth frame 0)
            :eval
            (let [id (nth frame 1)
                  pos (nth frame 2)
                  node (get pool id)]
              (case (first node)
                :epsilon (recur state stack [:ok {:tag :epsilon} pos])
                :terminal (let [s (second node)]
                            (if (and (< pos n) (= s (nth input pos)))
                              (recur state stack [:ok {:tag :terminal :value s} (inc pos)])
                              (recur (fail-at state pos) stack :fail)))
                :any (if (< pos n)
                       (recur state stack [:ok {:tag :any :value (nth input pos)} (inc pos)])
                       (recur (fail-at state pos) stack :fail))
                :reference (recur state (cons [:eval (nth node 2) pos] stack) nil)
                (let [hit (get (:memo state) [id pos])]
                  (cond
                    (nil? hit)
                    (let [state (memoize-result state id pos :in-progress)
                          stack (cons [:memo id pos] stack)]
                      (case (first node)
                        :sequence (recur state
                                         (cons [:eval (nth node 1) pos]
                                               (cons [:seq-left (nth node 2)] stack))
                                         nil)
                        :choice (recur state
                                       (cons [:eval (nth node 1) pos]
                                             (cons [:choice-left (nth node 2) pos] stack))
                                       nil)
                        :zero-or-more (recur state
                                             (cons [:eval (second node) pos]
                                                   (cons [:star (second node) pos []] stack))
                                             nil)
                        :and (recur state
                                    (cons [:eval (second node) pos]
                                          (cons [:and pos (:furthest state)] stack))
                                    nil)
                        :not (recur state
                                    (cons [:eval (second node) pos]
                                          (cons [:not pos (:furthest state)] stack))
                                    nil)
                        :recursive (recur state
                                          (cons [:eval (nth node 2) pos]
                                                (cons [:nonterminal (second node)] stack))
                                          nil)
                        (throw (ex-info "parse: unknown node tag in pool"
                                        {:id id :tag (first node)}))))

                    (= hit :in-progress)
                    (throw (ex-info "parse: left recursion at the same input position"
                                    {:type left-recursion-type
                                     :id id
                                     :label (when (= (first node) :recursive) (second node))
                                     :position pos}))

                    :else (recur state stack hit)))))

            :memo
            (recur (memoize-result state (nth frame 1) (nth frame 2) result) stack result)

            :seq-left
            (if (= result :fail)
              (recur state stack :fail)
              (recur state
                     (cons [:eval (nth frame 1) (nth result 2)]
                           (cons [:seq-right (nth result 1)] stack))
                     nil))

            :seq-right
            (if (= result :fail)
              (recur state stack :fail)
              (recur state stack [:ok {:tag :sequence
                                       :children [(nth frame 1) (nth result 1)]}
                                  (nth result 2)]))

            :choice-left
            (if (= result :fail)
              (recur state
                     (cons [:eval (nth frame 1) (nth frame 2)]
                           (cons [:choice-right] stack))
                     nil)
              (recur state stack [:ok {:tag :choice :branch :left :child (nth result 1)}
                                  (nth result 2)]))

            :choice-right
            (if (= result :fail)
              (recur state stack :fail)
              (recur state stack [:ok {:tag :choice :branch :right :child (nth result 1)}
                                  (nth result 2)]))

            ;; Greedy: iterate until the body fails. An iteration that
            ;; succeeded without consuming also stops the loop — statically
            ;; unreachable (`:nullable-repetition`), kept as the one-comparison
            ;; guard that turns a violated invariant into a finite answer.
            :star
            (let [body (nth frame 1)
                  pos (nth frame 2)
                  items (nth frame 3)]
              (if (or (= result :fail) (= (nth result 2) pos))
                (recur state stack [:ok {:tag :zero-or-more :children items} pos])
                (recur state
                       (cons [:eval body (nth result 2)]
                             (cons [:star body (nth result 2) (conj items (nth result 1))]
                                   stack))
                       nil)))

            :and
            (let [state (assoc state :furthest (nth frame 2))]
              (if (= result :fail)
                (recur state stack :fail)
                (recur state stack [:ok {:tag :and :child (nth result 1)} (nth frame 1)])))

            :not
            (let [state (assoc state :furthest (nth frame 2))]
              (if (= result :fail)
                (recur state stack [:ok {:tag :not} (nth frame 1)])
                (recur state stack :fail)))

            :nonterminal
            (if (= result :fail)
              (recur state stack :fail)
              (recur state stack [:ok {:tag :nonterminal :label (nth frame 1)
                                       :child (nth result 1)}
                                  (nth result 2)]))))))))

(defn- run-parse [compiled input]
  (let [scalars (unicode/decode-scalars input)
        state {:pool (:pool compiled)
               :input scalars
               :memo {}
               :furthest nil}
        [final result] (run state (:root compiled))]
    {:scalars scalars :state final :result result}))

;; ── parse ─────────────────────────────────────────────────────────────

(defn parse
  "Parse `input` against a compiled grammar. Returns the derivation tree
   when the grammar matches the WHOLE input, or `nil` when it fails or
   matches only a proper prefix (use `parse-stats` to tell the two apart)."
  [compiled input]
  (let [{:keys [scalars result]} (run-parse compiled input)]
    (when (and (not= result :fail) (= (nth result 2) (count scalars)))
      (nth result 1))))

(defn parse-stats
  "Like `parse`, but returns a diagnostic map instead of the tree:

     {:accepted         true iff `parse` would return a tree
      :consumed         end position of the root match, or nil on failure
      :furthest-failure greatest position where a terminal failed to match
                        (lookahead bodies excluded), or nil if none did
      :memo-entries     memo-table size — the work the parse did
      :input-length     number of Unicode scalars in `input`}

   `:consumed` less than `:input-length` with `:accepted` false means the
   grammar matched a prefix; `:furthest-failure` is the standard PEG
   error-position heuristic for either kind of rejection."
  [compiled input]
  (let [{:keys [scalars state result]} (run-parse compiled input)
        n (count scalars)
        consumed (when (not= result :fail) (nth result 2))]
    {:accepted (= consumed n)
     :consumed consumed
     :furthest-failure (:furthest state)
     :memo-entries (count (:memo state))
     :input-length n}))
