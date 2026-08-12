(ns corevector.parsers.derivative.specs.alpha
  "Optional clojure.spec.alpha (spec1 — NOT `clojure.alpha.spec`/spec2, which
   is git-dep-only and never released to Maven Central) definitions for
   corevector.parsers.derivative.

   JVM Clojure + Babashka ONLY. clz has no clojure.spec.alpha implementation
   at all, and the library itself must keep running there — so this file lives
   under `.spec/` (off the project's `:paths`), is never required by
   corevector.parsers.derivative, and is never named on the test runner's
   command line. Load it explicitly:

     clj -Sdeps '{:aliases {:spec {:extra-paths [\".spec\"]}}}' -M:spec ...
     bb --classpath src:.spec ...          ; verified on babashka v1.12.218

   WHAT IS AND IS NOT MODELED. The library has two validation layers and this
   file only duplicates the first:

     - STATIC SHAPE — a grammar expression's vector arity/tag/terminal-scalar
       shape, the derivation tree's closed node maps, the options map, the
       ex-data maps. All of that is a value shape, which is exactly what a
       spec is for; ::d/grammar covers it.
     - WHOLE-EXPRESSION SEMANTICS — scope validity (`:invalid-reference`),
       reachability (`:unreachable-branch`), nullable repetition
       (`:nullable-repetition`) and nesting depth
       (`:excessive-nesting-depth`). These are compile-grammar's runtime job,
       not a static shape concern, and ::d/grammar deliberately does not
       duplicate them (same split the sibling corevector.anthropic.spec draws
       when it declines to require credentials in its ::client-opts because
       `client` resolves them at call time).

   KEYWORD NAMESPACE. Every spec here is registered under the SOURCE
   namespace's keywords, so callers find them where they expect
   (`:corevector.parsers.derivative/tree`, not `…specs.alpha/tree`). Inside
   THIS file that means `::d/tree` — a bare `::tree` would auto-resolve to
   this spec namespace and register in the wrong place.

   EXACT CLOSED MAPS. README pins every derivation-tree node as an exact map.
   `s/keys` alone cannot express that — it is open by design and accepts any
   extra key — so every map spec below pairs `s/keys` with an explicit
   `exact-keys` key-set predicate. Dropping the predicate would silently
   accept `{:tag :epsilon :whatever 1}`.

   NOTE: unlike `defn`/`def`, `s/def` and `s/fdef` are 2-arg macros (key,
   spec-form) with no docstring slot — the explanatory comments below sit
   ABOVE each s/def rather than inside it.

   The `s/fdef`s at the bottom are opt-in: requiring this ns registers them
   but instruments nothing. Call `(stest/instrument)` yourself. Note that
   instrumenting `compile-grammar`/`parse` preempts their own
   `:malformed-form`/`:malformed-terminal`/`:invalid-options` rejections with
   a spec error instead — run the library's error tests uninstrumented."
  (:require [clojure.spec.alpha :as s]
            [corevector.parsers.derivative :as d]))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(defn- exact-keys
  "Predicate: m is a map whose key set is EXACTLY ks. The building block of
   every closed-map spec below, since `s/keys` accepts extra keys."
  [& ks]
  (let [ks (set ks)]
    (fn [m] (and (map? m) (= ks (set (keys m)))))))

;; The library's own `one-scalar-string?` is private, and its decoder is
;; deliberately written to be portable across JVM/bb (UTF-16, `nth` is
;; code-unit indexed) and clz (UTF-8, `nth` is byte indexed). This file only
;; ever runs on JVM/bb, so `codePointCount` expresses the same "exactly one
;; Unicode scalar" test without duplicating that decoder — an astral scalar
;; ("😀") counts as one on both sides.
;;
;; UNPAIRED SURROGATES: both halves count as one scalar here, and the library
;; now agrees. `decode-scalars` used to `(subs s i (+ i 2))` on any high
;; surrogate, so a lone one died with a raw StringIndexOutOfBoundsException
;; (compile-grammar, parse and literal all crashed, none with the `ex-info`
;; the README promises for "all failures") and one followed by another
;; character swallowed it into a bogus two-unit "scalar". Both are fixed: a
;; high surrogate only pairs when a low surrogate actually follows, so an
;; unpaired half decodes as a single code unit — which is what an unpaired LOW
;; surrogate ("\udc00") always did. `codePointCount` reports 1 for either half,
;; matching that, so this predicate needs no special case.
(defn one-scalar-string?
  [x]
  (and (string? x)
       (= 1 (.codePointCount ^String x 0 (.length ^String x)))))

;; ---------------------------------------------------------------------------
;; Grammar expressions (README "Grammars"; ns docstring art/clz#175)
;; ---------------------------------------------------------------------------

;; A `terminal`'s payload: one Unicode scalar, per both the constructor's
;; docstring and compile-grammar's `:malformed-terminal` rejection.
(s/def ::d/scalar one-scalar-string?)

;; The canonical EDN grammar expression, recursive via its own registered
;; keyword. `s/tuple` is load-bearing twice over: it pins `vector?` and it
;; pins the exact arity compile-grammar's `grammar-tags` table demands, so
;; `[:sequence x]` and `[:epsilon :extra]` are both rejected here exactly as
;; `intern-node` rejects them with `:malformed-form`.
(s/def ::d/grammar
  (s/or :epsilon      (s/tuple #{:epsilon})
        :empty        (s/tuple #{:empty})
        :terminal     (s/tuple #{:terminal} ::d/scalar)
        :sequence     (s/tuple #{:sequence} ::d/grammar ::d/grammar)
        :choice       (s/tuple #{:choice} ::d/grammar ::d/grammar)
        :zero-or-more (s/tuple #{:zero-or-more} ::d/grammar)
        :recursive    (s/tuple #{:recursive} keyword? ::d/grammar)
        :reference    (s/tuple #{:reference} keyword?)))

;; ---------------------------------------------------------------------------
;; Compiled grammar — OPAQUE
;; ---------------------------------------------------------------------------

;; README: "compile-grammar ... returns an opaque, immutable, reusable
;; compiled grammar". This predicate asserts only "this is the value
;; compile-grammar returned" — the key names are the internal node-pool
;; representation and carry NO contract; nothing outside the library may read
;; them, and this spec makes no claim about their values.
(defn compiled-grammar?
  [x]
  (and (map? x)
       (every? #(contains? x %) [:pool :next-id :root :empty-id :nullable])))

(s/def ::d/compiled-grammar compiled-grammar?)

;; ---------------------------------------------------------------------------
;; Derivation tree (README "Parsing"; ns docstring art/clz#176)
;; ---------------------------------------------------------------------------

;; Closed on purpose: these six are every tag `delta` can emit. The internal
;; pool tags (:merge, :star-cons, :eps-tree, :alias, :pending,
;; :nonterminal-cont) never reach the output tree.
(s/def ::d/tag #{:epsilon :terminal :sequence :choice :zero-or-more :nonterminal})

;; A `:terminal` node's matched scalar — always one scalar, since it comes
;; straight from the input decoder.
(s/def ::d/value ::d/scalar)

;; `delta` emits :left when the left branch is nullable, :right otherwise.
(s/def ::d/branch #{:left :right})

(s/def ::d/label keyword?)

;; ::d/child and ::d/children are aliases of ::d/tree and are defined AFTER it,
;; below — `s/def` with a bare keyword resolves that keyword EAGERLY at load
;; time (spec-impl calls reg-resolve! on an ident pred), unlike every
;; combinator (s/or, s/and, s/tuple, s/coll-of, s/keys), all of which resolve
;; lazily and so may refer forward. That laziness is what lets the node specs
;; here and ::d/grammar above be self-referential at all.

(s/def ::d/epsilon-tree
  (s/and (exact-keys :tag)
         (s/keys :req-un [::d/tag])
         #(= :epsilon (:tag %))))

(s/def ::d/terminal-tree
  (s/and (exact-keys :tag :value)
         (s/keys :req-un [::d/tag ::d/value])
         #(= :terminal (:tag %))))

;; Binary: `delta` always emits exactly [left right].
(s/def ::d/sequence-tree
  (s/and (exact-keys :tag :children)
         (s/keys :req-un [::d/tag ::d/children])
         #(= :sequence (:tag %))
         #(= 2 (count (:children %)))))

(s/def ::d/choice-tree
  (s/and (exact-keys :tag :branch :child)
         (s/keys :req-un [::d/tag ::d/branch ::d/child])
         #(= :choice (:tag %))))

(s/def ::d/zero-or-more-tree
  (s/and (exact-keys :tag :children)
         (s/keys :req-un [::d/tag ::d/children])
         #(= :zero-or-more (:tag %))))

(s/def ::d/nonterminal-tree
  (s/and (exact-keys :tag :label :child)
         (s/keys :req-un [::d/tag ::d/label ::d/child])
         #(= :nonterminal (:tag %))))

(s/def ::d/tree
  (s/or :epsilon      ::d/epsilon-tree
        :terminal     ::d/terminal-tree
        :sequence     ::d/sequence-tree
        :choice       ::d/choice-tree
        :zero-or-more ::d/zero-or-more-tree
        :nonterminal  ::d/nonterminal-tree))

;; The single-child slot of :choice / :nonterminal nodes.
(s/def ::d/child ::d/tree)

;; Shared by :sequence (exactly two children — the arity is pinned in
;; ::d/sequence-tree above) and :zero-or-more (zero or more iterations).
(s/def ::d/children (s/coll-of ::d/tree :kind vector?))

;; ---------------------------------------------------------------------------
;; parse options
;; ---------------------------------------------------------------------------

;; `validate-options` requires an integer >= 1 (`integer?`, not `int?`: a
;; BigInt or a Long both pass there).
(s/def ::d/max-states (s/and integer? #(>= % 1)))

;; Closed, and the closedness is the library's own behavior rather than a
;; stylistic choice: any key other than :max-states throws
;; `:invalid-options`/`:unknown-key`. `map?` must come first — `keys` on a
;; non-map throws rather than returning false, and spec does not catch
;; predicate exceptions.
(s/def ::d/parse-opts
  (s/and map?
         #(every? #{:max-states} (keys %))
         (s/keys :opt-un [::d/max-states])))

;; ---------------------------------------------------------------------------
;; Public vars
;; ---------------------------------------------------------------------------

;; Both are bounds, not magic numbers; positivity is their whole invariant.
(s/def ::d/default-max-states pos-int?)
(s/def ::d/max-grammar-depth pos-int?)

;; ---------------------------------------------------------------------------
;; Errors (README "Errors")
;; ---------------------------------------------------------------------------

;; Closed on purpose: an ex-data :type this library did not document throwing
;; is exactly the case worth catching in a spec, not accepting as "some
;; keyword or other".
(s/def ::d/error-type
  #{:corevector.parsers.derivative/invalid-grammar
    :corevector.parsers.derivative/state-limit-exceeded
    :corevector.parsers.derivative/invalid-options})

(s/def ::d/type ::d/error-type)

;; README states this set explicitly, and `throw-invalid-grammar`'s six call
;; sites are exactly it.
(def invalid-grammar-reasons
  #{:malformed-form :malformed-terminal :invalid-reference
    :unreachable-branch :nullable-repetition :excessive-nesting-depth})

(s/def ::d/invalid-grammar-reason invalid-grammar-reasons)

;; NOT documented in README (which only tabulates invalid-grammar's reasons)
;; — read off `validate-options`' four throw sites.
(def invalid-options-reasons #{:unknown-key :non-integer :non-positive})

(s/def ::d/invalid-options-reason invalid-options-reasons)

;; `:reason` and `:value` are the two ex-data keys that CANNOT be registered
;; flat under this namespace: `:reason` means two different closed sets
;; depending on the error type, and `:value` is already the terminal tree
;; node's one-scalar payload while in `invalid-options` it is the caller's
;; own rejected option value of arbitrary type. Both are therefore constrained
;; inline, per error type, below; their presence is pinned by `exact-keys`
;; rather than by `s/keys :req-un`. `:form` gets the same treatment for a
;; different reason: it is by definition the REJECTED form, so it is arbitrary
;; and any registered spec for it would be a lie.

;; Child indices, 1-based, appended by `intern-node` as it descends
;; (`(conj path 1)` / `(conj path 2)`); `[]` at the root.
(s/def ::d/path (s/coll-of pos-int? :kind vector?))

(s/def ::d/depth pos-int?)
(s/def ::d/max-depth pos-int?)

;; Three exact shapes, keyed by :reason — the base four keys, plus :label for
;; `:invalid-reference`, plus :depth/:max-depth for `:excessive-nesting-depth`.
(s/def ::d/invalid-grammar-data
  (s/and map?
         (fn [m] (contains? #{#{:type :reason :form :path}
                              #{:type :reason :form :path :label}
                              #{:type :reason :form :path :depth :max-depth}}
                            (set (keys m))))
         #(= :corevector.parsers.derivative/invalid-grammar (:type %))
         #(contains? invalid-grammar-reasons (:reason %))
         (fn [m] (case (:reason m)
                   :invalid-reference (contains? m :label)
                   :excessive-nesting-depth (and (contains? m :depth)
                                                 (contains? m :max-depth))
                   (= #{:type :reason :form :path} (set (keys m)))))
         (s/keys :req-un [::d/type ::d/path] :opt-un [::d/label ::d/depth ::d/max-depth])))

;; `add-node` raises this only while parsing (compile-grammar's ctx carries no
;; :max-states, so the check is skipped there), which is why :step is always
;; present and always the 0-based index of the input scalar being derived.
(s/def ::d/states-allocated pos-int?)
(s/def ::d/step nat-int?)

(s/def ::d/state-limit-data
  (s/and (exact-keys :type :states-allocated :max-states :step)
         #(= :corevector.parsers.derivative/state-limit-exceeded (:type %))
         (s/keys :req-un [::d/type ::d/states-allocated ::d/max-states ::d/step])))

;; Two shapes. `validate-options`' first throw site — opts is not a map at all
;; — reports `:option` as the whole rejected opts value and carries NO :value
;; key; the other three report `:option` as a keyword option name plus the
;; rejected `:value`. The `s/or` must come LAST in this `s/and`: `s/and`
;; threads each spec's CONFORMED value into the next, and `s/or` conforms to a
;; tagged pair, so any predicate after it would be looking at a vector.
(s/def ::d/invalid-options-data
  (s/and map?
         #(= :corevector.parsers.derivative/invalid-options (:type %))
         #(contains? invalid-options-reasons (:reason %))
         (s/keys :req-un [::d/type])
         (s/or :non-map-opts (s/and (exact-keys :type :reason :option)
                                    #(= :unknown-key (:reason %))
                                    #(not (map? (:option %))))
               :option-fault (s/and (exact-keys :type :reason :option :value)
                                    #(keyword? (:option %))))))

;; Shape of every ex-info this library throws: (s/valid? ::d/ex-data (ex-data e)).
(s/def ::d/ex-data
  (s/or :invalid-grammar      ::d/invalid-grammar-data
        :state-limit-exceeded ::d/state-limit-data
        :invalid-options      ::d/invalid-options-data))

;; ---------------------------------------------------------------------------
;; fdefs — opt-in, see ns docstring. Fully-qualified through the `d` alias
;; because this namespace does NOT exclude clojure.core's `empty`/`sequence`,
;; which the source namespace shadows.
;; ---------------------------------------------------------------------------

(s/fdef d/epsilon
  :args (s/cat)
  :ret ::d/grammar)

(s/fdef d/empty
  :args (s/cat)
  :ret ::d/grammar)

(s/fdef d/terminal
  :args (s/cat :scalar ::d/scalar)
  :ret ::d/grammar)

(s/fdef d/sequence
  :args (s/cat :left ::d/grammar :right ::d/grammar)
  :ret ::d/grammar)

(s/fdef d/choice
  :args (s/cat :left ::d/grammar :right ::d/grammar)
  :ret ::d/grammar)

(s/fdef d/zero-or-more
  :args (s/cat :grammar ::d/grammar)
  :ret ::d/grammar)

(s/fdef d/recursive
  :args (s/cat :label keyword? :body ::d/grammar)
  :ret ::d/grammar)

(s/fdef d/reference
  :args (s/cat :label keyword?)
  :ret ::d/grammar)

;; Any string, including "" (which yields `[:epsilon]`).
(s/fdef d/literal
  :args (s/cat :s string?)
  :ret ::d/grammar)

(s/fdef d/optional
  :args (s/cat :grammar ::d/grammar)
  :ret ::d/grammar)

(s/fdef d/one-or-more
  :args (s/cat :grammar ::d/grammar)
  :ret ::d/grammar)

;; OPEN QUESTION (flagged to the user, recommended reading persisted). Unlike
;; the constructors — whose docstrings DESCRIBE their argument, so a strict
;; :args merely transcribes a stated contract — compile-grammar's docstring
;; PROMISES to reject: "Throws ex-info of type …/invalid-grammar on any
;; rejection". Two defensible readings follow:
;;   (a) :args ::d/grammar — the documented input domain is grammar
;;       expressions; malformed input is a precondition violation. Persisted.
;;   (b) :args any? — compile-grammar IS the validator, so arbitrary input is
;;       inside its domain and rejecting it is the contract, not a violation.
;; The cost of (a): under instrument all six `:malformed-form`/
;; `:malformed-terminal` paths become spec errors instead, so the library's own
;; error tests must run uninstrumented. Switch to (b) by widening this one line.
(s/fdef d/compile-grammar
  :args (s/cat :expr ::d/grammar)
  :ret ::d/compiled-grammar)

;; Same open question for `:opts`: strict ::d/parse-opts preempts all four of
;; `validate-options`' own `:invalid-options` rejections — note that the
;; ::d/invalid-options-data `:non-map-opts` branch above describes an ex-data
;; shape an instrumented `parse` can no longer produce.
;;
;; `:input` is `string?`, NOT `(s/nilable string?)`: nil is undocumented, but
;; observably accepted — `(parse g nil)` returns `{:tag :zero-or-more
;; :children []}` rather than throwing, because `decode-scalars` counts nil as
;; zero scalars. Flagged to the user; `string?` is the documented reading.
;;
;; `nil` :ret is the documented rejection value ("or `nil` if the input is not
;; in the grammar's language"), not an unmodeled hole.
;;
;; No `:fn` on any fdef here: nothing in README or the source fixes a relation
;; between args and ret that isn't already stated by :args/:ret alone.
(s/fdef d/parse
  :args (s/cat :compiled ::d/compiled-grammar
               :input string?
               :opts (s/? ::d/parse-opts))
  :ret (s/nilable ::d/tree))
