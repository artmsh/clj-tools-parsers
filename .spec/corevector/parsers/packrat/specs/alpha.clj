(ns corevector.parsers.packrat.specs.alpha
  "Optional clojure.spec.alpha (spec1) definitions for
   corevector.parsers.packrat. Same ground rules as the derivative engine's
   sibling file (corevector.parsers.derivative.specs.alpha): JVM Clojure +
   Babashka ONLY (clz has no clojure.spec.alpha), lives under `.spec/` off
   the project's `:paths`, never required by the library, loaded
   explicitly:

     clj -Sdeps '{:aliases {:spec {:extra-paths [\".spec\"]}}}' -M:spec ...
     bb --classpath src:.spec ...

   Models STATIC SHAPE only — grammar-expression arity/tag/scalar shape,
   the derivation tree's closed node maps, `parse-stats`' map, the ex-data
   maps. Whole-expression semantics (`:invalid-reference`,
   `:unreachable-branch`, `:nullable-repetition`, `:left-recursion`,
   `:excessive-nesting-depth`) are compile-grammar's runtime job and are
   deliberately not duplicated here.

   Every spec is registered under the SOURCE namespace's keywords
   (`:corevector.parsers.packrat/tree`), written `::p/...` here. Every map
   spec pairs `s/keys` with an `exact-keys` predicate because README pins
   each tree node as an exact map and `s/keys` is open by design.

   The `s/fdef`s at the bottom are opt-in: requiring this ns registers them
   but instruments nothing. Instrumenting `compile-grammar` preempts its own
   `:malformed-form`/`:malformed-terminal` rejections with a spec error —
   run the library's error tests uninstrumented."
  (:require [clojure.spec.alpha :as s]
            [corevector.parsers.packrat :as p]))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(defn- exact-keys
  "Predicate: m is a map whose key set is EXACTLY ks."
  [& ks]
  (let [ks (set ks)]
    (fn [m] (and (map? m) (= ks (set (keys m)))))))

;; One Unicode scalar, JVM/bb-only spelling; an unpaired surrogate half
;; counts as one, matching corevector.parsers.unicode/decode-scalars.
(defn one-scalar-string?
  [x]
  (and (string? x)
       (= 1 (.codePointCount ^String x 0 (.length ^String x)))))

;; ---------------------------------------------------------------------------
;; Grammar expressions (README "Packrat"; ns docstring)
;; ---------------------------------------------------------------------------

(s/def ::p/scalar one-scalar-string?)

;; `s/tuple` pins `vector?` and the exact arity `grammar-tags` demands, so
;; `[:sequence x]` and `[:epsilon :extra]` are rejected here exactly as
;; `intern-node` rejects them with `:malformed-form`.
(s/def ::p/grammar
  (s/or :epsilon      (s/tuple #{:epsilon})
        :any          (s/tuple #{:any})
        :terminal     (s/tuple #{:terminal} ::p/scalar)
        :sequence     (s/tuple #{:sequence} ::p/grammar ::p/grammar)
        :choice       (s/tuple #{:choice} ::p/grammar ::p/grammar)
        :zero-or-more (s/tuple #{:zero-or-more} ::p/grammar)
        :and          (s/tuple #{:and} ::p/grammar)
        :not          (s/tuple #{:not} ::p/grammar)
        :recursive    (s/tuple #{:recursive} keyword? ::p/grammar)
        :reference    (s/tuple #{:reference} keyword?)))

;; ---------------------------------------------------------------------------
;; Compiled grammar — OPAQUE
;; ---------------------------------------------------------------------------

;; Asserts only "this is the value compile-grammar returned"; the key names
;; are the internal node-pool representation and carry NO contract.
(defn compiled-grammar?
  [x]
  (and (map? x)
       (every? #(contains? x %) [:pool :next-id :root])))

(s/def ::p/compiled-grammar compiled-grammar?)

;; ---------------------------------------------------------------------------
;; Derivation tree (README "Packrat" / "Parsing")
;; ---------------------------------------------------------------------------

;; Closed on purpose: these eight are every tag the parse machine emits.
(s/def ::p/tag #{:epsilon :any :terminal :sequence :choice :zero-or-more
                 :and :not :nonterminal})

(s/def ::p/value ::p/scalar)
(s/def ::p/branch #{:left :right})
(s/def ::p/label keyword?)

;; ::p/child and ::p/children alias ::p/tree and are defined AFTER it — a
;; bare-keyword `s/def` resolves eagerly, combinators resolve lazily.

(s/def ::p/epsilon-tree
  (s/and (exact-keys :tag)
         (s/keys :req-un [::p/tag])
         #(= :epsilon (:tag %))))

(s/def ::p/terminal-tree
  (s/and (exact-keys :tag :value)
         (s/keys :req-un [::p/tag ::p/value])
         #(= :terminal (:tag %))))

(s/def ::p/any-tree
  (s/and (exact-keys :tag :value)
         (s/keys :req-un [::p/tag ::p/value])
         #(= :any (:tag %))))

;; Binary: exactly [left right].
(s/def ::p/sequence-tree
  (s/and (exact-keys :tag :children)
         (s/keys :req-un [::p/tag ::p/children])
         #(= :sequence (:tag %))
         #(= 2 (count (:children %)))))

(s/def ::p/choice-tree
  (s/and (exact-keys :tag :branch :child)
         (s/keys :req-un [::p/tag ::p/branch ::p/child])
         #(= :choice (:tag %))))

(s/def ::p/zero-or-more-tree
  (s/and (exact-keys :tag :children)
         (s/keys :req-un [::p/tag ::p/children])
         #(= :zero-or-more (:tag %))))

;; A positive lookahead keeps the derivation it matched (consuming nothing).
(s/def ::p/and-tree
  (s/and (exact-keys :tag :child)
         (s/keys :req-un [::p/tag ::p/child])
         #(= :and (:tag %))))

;; A negative lookahead has nothing to keep: its body FAILED.
(s/def ::p/not-tree
  (s/and (exact-keys :tag)
         (s/keys :req-un [::p/tag])
         #(= :not (:tag %))))

(s/def ::p/nonterminal-tree
  (s/and (exact-keys :tag :label :child)
         (s/keys :req-un [::p/tag ::p/label ::p/child])
         #(= :nonterminal (:tag %))))

(s/def ::p/tree
  (s/or :epsilon      ::p/epsilon-tree
        :any          ::p/any-tree
        :terminal     ::p/terminal-tree
        :sequence     ::p/sequence-tree
        :choice       ::p/choice-tree
        :zero-or-more ::p/zero-or-more-tree
        :and          ::p/and-tree
        :not          ::p/not-tree
        :nonterminal  ::p/nonterminal-tree))

(s/def ::p/child ::p/tree)
(s/def ::p/children (s/coll-of ::p/tree :kind vector?))

;; ---------------------------------------------------------------------------
;; parse-stats
;; ---------------------------------------------------------------------------

(s/def ::p/accepted boolean?)
(s/def ::p/consumed (s/nilable nat-int?))
(s/def ::p/furthest-failure (s/nilable nat-int?))
(s/def ::p/memo-entries nat-int?)
(s/def ::p/input-length nat-int?)

;; `:accepted` is by definition `(= consumed input-length)`.
(s/def ::p/stats
  (s/and (exact-keys :accepted :consumed :furthest-failure :memo-entries :input-length)
         (s/keys :req-un [::p/accepted ::p/consumed ::p/furthest-failure
                          ::p/memo-entries ::p/input-length])
         #(= (:accepted %) (= (:consumed %) (:input-length %)))
         #(or (nil? (:consumed %)) (<= (:consumed %) (:input-length %)))
         #(or (nil? (:furthest-failure %)) (<= (:furthest-failure %) (:input-length %)))))

;; ---------------------------------------------------------------------------
;; Public vars
;; ---------------------------------------------------------------------------

(s/def ::p/max-grammar-depth pos-int?)

;; ---------------------------------------------------------------------------
;; Errors (README "Errors")
;; ---------------------------------------------------------------------------

;; Closed: `:left-recursion` (the runtime guard, distinct from
;; invalid-grammar's `:left-recursion` REASON) is unreachable from the
;; public API but is part of the documented type set.
(s/def ::p/error-type
  #{:corevector.parsers.packrat/invalid-grammar
    :corevector.parsers.packrat/left-recursion})

(s/def ::p/type ::p/error-type)

(def invalid-grammar-reasons
  #{:malformed-form :malformed-terminal :invalid-reference
    :unreachable-branch :nullable-repetition :left-recursion
    :excessive-nesting-depth})

(s/def ::p/invalid-grammar-reason invalid-grammar-reasons)

;; Child indices, 1-based, appended by `intern-node` as it descends; `[]`
;; at the root.
(s/def ::p/path (s/coll-of pos-int? :kind vector?))
(s/def ::p/depth pos-int?)
(s/def ::p/max-depth pos-int?)

;; Three exact shapes keyed by :reason — the base four keys, plus :label for
;; `:invalid-reference` and `:left-recursion`, plus :depth/:max-depth for
;; `:excessive-nesting-depth`.
(s/def ::p/invalid-grammar-data
  (s/and map?
         (fn [m] (contains? #{#{:type :reason :form :path}
                              #{:type :reason :form :path :label}
                              #{:type :reason :form :path :depth :max-depth}}
                            (set (keys m))))
         #(= :corevector.parsers.packrat/invalid-grammar (:type %))
         #(contains? invalid-grammar-reasons (:reason %))
         (fn [m] (case (:reason m)
                   (:invalid-reference :left-recursion) (contains? m :label)
                   :excessive-nesting-depth (and (contains? m :depth)
                                                 (contains? m :max-depth))
                   (= #{:type :reason :form :path} (set (keys m)))))
         (s/keys :req-un [::p/type ::p/path] :opt-un [::p/label ::p/depth ::p/max-depth])))

;; `:label` is the re-entered binder's label, or nil when the re-entered
;; node is not a `:recursive` node (reachable only from a synthetic pool).
(s/def ::p/id nat-int?)
(s/def ::p/position nat-int?)

(s/def ::p/left-recursion-data
  (s/and (exact-keys :type :id :label :position)
         #(= :corevector.parsers.packrat/left-recursion (:type %))
         #(or (nil? (:label %)) (keyword? (:label %)))
         (s/keys :req-un [::p/type ::p/id ::p/position])))

;; Shape of every ex-info this library throws.
(s/def ::p/ex-data
  (s/or :invalid-grammar ::p/invalid-grammar-data
        :left-recursion  ::p/left-recursion-data))

;; ---------------------------------------------------------------------------
;; fdefs — opt-in. Fully-qualified through the `p` alias because this
;; namespace does NOT exclude clojure.core's `sequence`.
;; ---------------------------------------------------------------------------

(s/fdef p/epsilon :args (s/cat) :ret ::p/grammar)
(s/fdef p/any :args (s/cat) :ret ::p/grammar)
(s/fdef p/terminal :args (s/cat :scalar ::p/scalar) :ret ::p/grammar)
(s/fdef p/sequence :args (s/cat :left ::p/grammar :right ::p/grammar) :ret ::p/grammar)
(s/fdef p/choice :args (s/cat :left ::p/grammar :right ::p/grammar) :ret ::p/grammar)
(s/fdef p/zero-or-more :args (s/cat :grammar ::p/grammar) :ret ::p/grammar)
(s/fdef p/and-predicate :args (s/cat :grammar ::p/grammar) :ret ::p/grammar)
(s/fdef p/not-predicate :args (s/cat :grammar ::p/grammar) :ret ::p/grammar)
(s/fdef p/recursive :args (s/cat :label keyword? :body ::p/grammar) :ret ::p/grammar)
(s/fdef p/reference :args (s/cat :label keyword?) :ret ::p/grammar)
(s/fdef p/literal :args (s/cat :s string?) :ret ::p/grammar)
(s/fdef p/optional :args (s/cat :grammar ::p/grammar) :ret ::p/grammar)
(s/fdef p/one-or-more :args (s/cat :grammar ::p/grammar) :ret ::p/grammar)
(s/fdef p/end-of-input :args (s/cat) :ret ::p/grammar)

;; Same open question as the derivative spec: `::p/grammar` here reads the
;; documented input domain strictly, so under instrument the
;; `:malformed-*` rejections become spec errors. Widen to `any?` for the
;; "compile-grammar IS the validator" reading.
(s/fdef p/compile-grammar
  :args (s/cat :expr ::p/grammar)
  :ret ::p/compiled-grammar)

;; `nil` :ret is the documented rejection value, not an unmodeled hole.
(s/fdef p/parse
  :args (s/cat :compiled ::p/compiled-grammar :input string?)
  :ret (s/nilable ::p/tree))

(s/fdef p/parse-stats
  :args (s/cat :compiled ::p/compiled-grammar :input string?)
  :ret ::p/stats)
