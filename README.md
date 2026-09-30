# tools.parsers

Portable Clojure parser engines, extracted from clz. Each runs unmodified on
**JVM Clojure**, **Babashka**, and **clz**
(cyk and earley take clz's native engines there — see
[Native fast path on clz](#native-fast-path-on-clz)).
The engines have no dependencies beyond `clojure.core` and no atoms or
mutable refs; the one exception is the optional
[`tools.parsers.derivative-incremental`](#toolsparsersderivative-incremental).

| Namespace | Engine | Grammar class |
| --- | --- | --- |
| [`tools.parsers.derivative`](#toolsparsersderivative) | Brzozowski-style derivatives | context-free, ambiguity resolved deterministically |
| [`tools.parsers.packrat`](#toolsparserspackrat) | packrat (memoized PEG) | parsing expression grammars, ordered choice |
| [`tools.parsers.cyk`](#toolsparserscyk) | CYK (Cocke–Younger–Kasami) | context-free, CNF or automatic literal CFG conversion |
| [`tools.parsers.earley`](#toolsparsersearley) | Earley chart parser | any context-free grammar |
| [`tools.parsers.llk`](#toolsparsersllk) | strong-LL(k) predictive | strong-LL(k) grammars over any token type |
| [`tools.parsers.swarm`](#toolsparsersswarm) | differential fuzzing harness | cross-checks cyk / earley / llk |
| [`tools.parsers.lalr`](#toolsparserslalr) | SLR(1) table generation (no driver) | LR grammars; conflicts reported as data |
| [`tools.parsers.combinators`](#toolsparserscombinators) | parsec-style combinators | hand-written recursive descent, ordered choice |
| [`tools.parsers.derivative-incremental`](#toolsparsersderivative-incremental) | derivative engine + self-adjusting computation | as `derivative`, per form, re-parsed on edit |

The two share grammar-expression shapes and derivation-tree node maps where
their constructs overlap, so a grammar written for one reads the same in the
other — but `choice` means something different in each (see the packrat
section).

# tools.parsers.derivative

A derivative-parser engine — string parsing via Brzozowski-style derivatives.

## Grammars

Grammar expressions are canonical EDN vectors, built with descriptive
constructors:

```clojure
(require '[tools.parsers.derivative :as d])

(d/epsilon)                    ; [:epsilon]        matches the empty input
(d/empty)                      ; [:empty]          matches nothing
(d/terminal "a")               ; [:terminal "a"]   one Unicode scalar
(d/sequence left right)        ; [:sequence l r]   binary
(d/choice left right)          ; [:choice l r]     binary
(d/zero-or-more g)             ; [:zero-or-more g]
(d/recursive :S body)          ; [:recursive :S body]
(d/reference :S)               ; [:reference :S]
```

plus three derived constructors that expand to the core forms: `literal`
(splits a string by Unicode scalar), `optional`, `one-or-more`.

`compile-grammar` validates the whole expression and returns an opaque,
immutable, reusable compiled grammar. There is no release operation.

```clojure
(def g (d/compile-grammar (d/one-or-more (d/terminal "a"))))
```

## Parsing

`parse` returns a canonical, immutable EDN derivation tree, or `nil` if the
input is not in the grammar's language.

```clojure
(d/parse g "aa")
;; {:tag :sequence
;;  :children [{:tag :terminal :value "a"}
;;             {:tag :zero-or-more :children [{:tag :terminal :value "a"}]}]}

(d/parse g "b")   ;; => nil
```

Tree nodes are exact closed maps:

```clojure
{:tag :epsilon}
{:tag :terminal :value "a"}
{:tag :sequence :children [left-tree right-tree]}
{:tag :choice :branch :left :child chosen-tree}
{:tag :zero-or-more :children [iteration-tree ...]}
{:tag :nonterminal :label :S :child body-tree}
```

Ambiguity never fails: it is resolved deterministically by the first complete
cycle-pruned derivation under a stable structural order — left `choice`
branches before right, `sequence` split points from greatest left consumption
to least.

The 3-arity takes an options map whose only key is `:max-states`, the number of
grammar-pool nodes a single derivative step may allocate (default 10,000, reset
for each input scalar):

```clojure
(d/parse g "aa" {:max-states 500})
```

`parse-stats` takes the same arguments and enforces `:max-states` identically,
but returns a diagnostic map instead of the tree — `{:accepted :nodes-allocated
:input-length}` — for measuring grammar-pool growth without discarding the
cap check:

```clojure
(d/parse-stats g "aa")
;; {:accepted true :nodes-allocated 12 :input-length 2}
```

## Errors

All failures are `ex-info`s carrying a fully-qualified `:type`:

| `:type` | Raised by | `ex-data` |
| --- | --- | --- |
| `:tools.parsers.derivative/invalid-grammar` | `compile-grammar` | `:reason`, `:form`, `:path` (+ `:label`, `:depth`/`:max-depth`) |
| `:tools.parsers.derivative/state-limit-exceeded` | `parse` | `:states-allocated`, `:max-states`, `:step` |
| `:tools.parsers.derivative/invalid-options` | `parse` | `:reason`, `:option`, `:value` |

`invalid-grammar` `:reason` is a closed set: `:malformed-form`,
`:malformed-terminal`, `:invalid-reference`, `:unreachable-branch`,
`:nullable-repetition`, `:excessive-nesting-depth`.

## Performance

Acceptably fast for real use, and not pathological — not a claim of Zig
throughput parity with clz's native derivative engine (out of scope for this
extraction). See [BENCHMARKS.md](BENCHMARKS.md) for the swept-corpus numbers,
regenerated by `bench/derivative_bench.clj --write` before each tag.

# tools.parsers.packrat

A packrat parser: parsing expression grammars (PEG) with every composite
expression's result memoized per input position, so a parse is linear in
input length × grammar size. The parser is an explicit stack machine — no
native recursion at parse time — so neither a deeply recursive grammar nor
a long input is bounded by any runtime's frame ceiling.

## Grammars

The same canonical EDN vectors and constructors as the derivative engine,
minus `empty`, plus PEG's own constructs:

```clojure
(require '[tools.parsers.packrat :as p])

(p/epsilon)                    ; [:epsilon]        matches the empty input
(p/any)                        ; [:any]            any one Unicode scalar
(p/terminal "a")               ; [:terminal "a"]   one Unicode scalar
(p/sequence left right)        ; [:sequence l r]   binary
(p/choice left right)          ; [:choice l r]     ORDERED, binary
(p/zero-or-more g)             ; [:zero-or-more g] greedy
(p/and-predicate g)            ; [:and g]          positive lookahead
(p/not-predicate g)            ; [:not g]          negative lookahead
(p/recursive :S body)          ; [:recursive :S body]
(p/reference :S)               ; [:reference :S]
```

Derived constructors expanding to the core forms: `literal`, `optional`,
`one-or-more`, and `end-of-input` (`(not-predicate (any))`).

PEG semantics, which is where a grammar's meaning diverges from the
derivative engine's:

- **`choice` is ordered.** The right branch is tried only when the left
  *fails* — never to find a longer or "better" match. `(choice (terminal "a")
  (literal "ab"))` on `"ab"` matches `a`, stops, and `parse` rejects the
  input because a scalar is left over.
- **`zero-or-more` is greedy** and never gives an iteration back:
  `(sequence (zero-or-more (terminal "a")) (terminal "a"))` matches nothing.
- **Predicates consume nothing.** `(sequence (not-predicate (terminal "x"))
  (any))` is the "any scalar but `x`" idiom; its repetition is well-formed
  because `any` consumes.

A `recursive` label is visible only inside its own body. A nonterminal used
twice as siblings is bound once to a var and inlined at each use — two pool
nodes, memoized separately, one language:

```clojure
(def factor (p/recursive :factor (p/choice (p/sequence (p/sequence (p/terminal "(") (p/reference :expr))
                                                       (p/terminal ")"))
                                           (p/one-or-more (p/terminal "1")))))
(def term (p/recursive :term (p/sequence factor (p/zero-or-more (p/sequence (p/terminal "*") factor)))))
(def expr (p/recursive :expr (p/sequence term (p/zero-or-more (p/sequence (p/terminal "+") term)))))
(def g (p/compile-grammar expr))
```

`compile-grammar` validates the expression and rejects it when it is not
a well-formed PEG (Ford 2004 §3.6) — see Errors.

## Parsing

`parse` returns the derivation tree when the grammar matches the *whole*
input, or `nil` when it fails or matches only a prefix.

```clojure
(p/parse g "1+1*1")
;; {:tag :nonterminal :label :expr :child {:tag :sequence :children [...]}}

(p/parse g "1+")  ;; => nil
```

Tree nodes are exact closed maps — the derivative engine's six, plus three
of PEG's own:

```clojure
{:tag :epsilon}
{:tag :terminal :value "a"}
{:tag :any :value "a"}
{:tag :sequence :children [left-tree right-tree]}
{:tag :choice :branch :left :child chosen-tree}
{:tag :zero-or-more :children [iteration-tree ...]}
{:tag :and :child matched-tree}          ; the lookahead's derivation, unconsumed
{:tag :not}
{:tag :nonterminal :label :S :child body-tree}
```

`parse-stats` runs the same parse and returns a diagnostic map instead:

```clojure
(p/parse-stats g "1+")
;; {:accepted false          ; true iff parse would return a tree
;;  :consumed nil            ; end of the root match, nil on failure
;;  :furthest-failure 2      ; deepest terminal miss (lookahead bodies excluded)
;;  :memo-entries 9          ; the parse's work: ≤ one per (composite node, position)
;;  :input-length 2}
```

`:consumed` below `:input-length` with `:accepted` false means the grammar
matched a prefix. `:furthest-failure` is the standard PEG error-position
heuristic.

## Errors

| `:type` | Raised by | `ex-data` |
| --- | --- | --- |
| `:tools.parsers.packrat/invalid-grammar` | `compile-grammar` | `:reason`, `:form`, `:path` (+ `:label`, `:depth`/`:max-depth`) |
| `:tools.parsers.packrat/left-recursion` | `parse` | `:id`, `:label`, `:position` — a guard on an invariant; `compile-grammar` rejects every grammar that could reach it |

`invalid-grammar` `:reason` is a closed set: `:malformed-form`,
`:malformed-terminal`, `:invalid-reference`, `:excessive-nesting-depth`, and
the three PEG well-formedness rejections:

- `:nullable-repetition` — `zero-or-more` over an expression that may
  succeed without consuming (including any predicate) would loop forever.
- `:left-recursion` — a nonterminal that can re-enter itself at the same
  position, directly, through a nullable prefix, or through a nested
  binder. Packrat memoizes completed results only, so left recursion is
  rejected rather than supported.
- `:unreachable-branch` — a `choice` whose left branch never fails
  (`epsilon`, `zero-or-more`, `optional`, …) makes its right branch dead.

## Performance

Linear in input length × grammar size by construction; the memo table size
reported by `parse-stats` is the witness. See
[BENCHMARKS-PACKRAT.md](BENCHMARKS-PACKRAT.md), regenerated by
`bench/packrat_bench.clj --write` before each tag.

# tools.parsers.cyk

CYK recognizer + single-tree reconstruction for grammars in Chomsky Normal
Form. On clz, `parse` runs clz's native Zig engine (see
[Native fast path on clz](#native-fast-path-on-clz)); on JVM and Babashka it
runs the portable port of that engine (art/clz#456), which the differential
gate pins to the native engine's exact output. `parse-portable` forces the
portable engine on any host.

```clojure
(require '[tools.parsers.cyk :as cyk])

(def g (cyk/compile {:start :S
                     :rules [[:S :A :C] [:S :A :B] [:C :S :B]   ; aⁿbⁿ
                             [:A \a] [:B \b]]}))

(cyk/parse g "ab")
;; {:nt :S :children [{:nt :A :leaf \a} {:nt :B :leaf \b}]}
(cyk/parse g "aab")   ;; => nil
```

Rules are a vector: `[:A :B :C]` (binary), `[:A t]` with `t` a char or a
one-scalar string (terminal), `[:S]` (ε — start symbol only, and then the
start must not appear on any right-hand side). `compile` returns an opaque
immutable value; there is no release operation. It shadows
`clojure.core/compile`, so require it with an alias.

Trees: `{:nt :A :children [left right]}`, `{:nt :A :leaf c}`, and
`{:nt :S :children []}` for an accepted empty input. Ambiguity resolves
first-production-wins: smallest split point first, then the earliest binary
rule in spec order.

Errors are `ex-info`s of `:type :tools.parsers.cyk/invalid-grammar`, one
message and `:reason` per CNF violation: `:missing-start`, `:empty-rule`,
`:rhs-too-long`, `:unit-rule`, `:mixed-rhs`, `:epsilon-not-start`,
`:epsilon-start-on-rhs`, `:bad-symbol`. A non-string input to `parse` throws
`:tools.parsers.cyk/invalid-input` with the native message, `"cyk-parse:
second argument must be a string"`.

Cost: O(n³·|binary rules|) time, O(n²·|N|) space.

## Converting a literal CFG

`cyk/compile-cfg` takes Earley's map-of-production-vectors shape and converts it
before compiling. Terminals may be characters or strings; strings split into
Unicode scalars. Epsilon productions, unit rules, mixed terminals/nonterminals,
long right-hand sides, and recursion are accepted:

```clojure
(def g (cyk/compile-cfg {:start :S :rules {:S [["a" :S "b"] []]}}))
(some? (cyk/parse g "aabb")) ;; => true
(some? (cyk/parse g ""))     ;; => true
(cyk/parse g "aab")         ;; => nil
```

`cyk/to-cnf` returns the generated flat-rule spec, which the unchanged CNF
`cyk/compile` also accepts. Conversion applies START, TERM, BIN, DEL and UNIT
in that order. Fresh symbols avoid declared-name collisions. BIN precedes DEL,
so nullable expansion has at most four variants per binary rule. Unit closures
terminate even with cycles. Empty input remains accepted exactly when the
original start was nullable; only the isolated start has an epsilon rule.

This preserves **recognition**. Trees belong to the converted grammar and can
contain generated nonterminals; recovery of original CFG derivations is outside
this API. Earley's class-terminal extensions (`:range`, `:in`, `:not-in`) remain
Earley-only; conversion requires literal terminals. CFG validation reports the
existing Earley errors, and class terminals report
`:tools.parsers.cnf/invalid-grammar` with reason `:unsupported-terminal-class`.

# tools.parsers.earley

Earley chart parser for **arbitrary CFGs**: left recursion, ambiguity, ε
anywhere. On clz, `parse-grammar` runs clz's native Zig engine (see
[Native fast path on clz](#native-fast-path-on-clz)); on JVM and Babashka it
runs the portable port of that engine (art/clz#456) — same trees.
`parse-portable` forces the portable engine on any host. A non-string input
throws `:tools.parsers.earley/invalid-input`, `"earley-parse: second argument
must be a string"`.

```clojure
(require '[tools.parsers.earley :as e])

(def g (e/compile-grammar {:start :S
                           :rules {:S [[]                     ; S → ε
                                       ["(" :S ")" :S]]}}))   ; S → ( S ) S
(e/parse-grammar g "()")
;; {:nt :S :children [{:leaf \(} {:nt :S :children []} {:leaf \)} {:nt :S :children []}]}
(e/parse-grammar g "(()")   ;; => nil
```

- `:rules` is a **map** `nonterminal → vector of productions`; a production
  is a vector of symbols: a keyword (nonterminal), a char (one terminal), a
  non-empty string (sugar: one terminal per Unicode scalar), or a class
  terminal matching one scalar. `[]` is ε.
- `compile-grammar` returns an opaque immutable value; no release.
- Trees: `{:nt :A :children [...]}` (one child per RHS symbol), terminal
  child `{:leaf c}`, ε node `{:nt :A :children []}` — truthy, so `some?`
  tells accept-ε from reject `nil`.
- Ambiguity yields **one deterministic** tree (first-write-wins item dedup
  per chart set — which is also what terminates left recursion). Nullable
  nonterminals use the Aycock–Horspool fix, on both the predict and the
  complete side.
- Class terminals (same forms and validation as clz's native engine):

  ```clojure
  [:range \0 \9]          ; inclusive codepoint range; bounds are chars or integers
  [:range 0 0x10FFFF]     ;   in 0..0x10FFFF, lo <= hi (integers reach astral scalars)
  [:in "_*/!?.=<>&%$"]    ; any scalar in the (non-empty) string
  [:not-in "\n"]          ; any scalar NOT in the string (covers non-ASCII)
  ```

  Any other vector — unknown head, wrong arity, lo > hi, empty string,
  non-char/non-integer bound, bound > 0x10FFFF — is `:bad-symbol`.

Errors are `ex-info`s of `:type :tools.parsers.earley/invalid-grammar`:
`:missing-start`, `:start-not-keyword`, `:rules-not-map`,
`:productions-not-vector`, `:production-not-vector`, `:bad-symbol`,
`:unknown-nonterminal` (message and `:nt` name the offender),
`:start-has-no-productions`. With several violations in one spec, which is
reported can depend on `:rules` map iteration order.

Cost: O(n³·|G|) worst case, O(n²·|G|) unambiguous.

## Leaf characters across hosts

Leaves are host characters. An astral scalar (e.g. `"😀"`) is one terminal
everywhere, but JVM/bb have no single `char` for it, so there its `:leaf` is
the one-scalar string; on clz it is a character. `(str (:leaf node))` is
portable.

# tools.parsers.llk

Strong-LL(k): `first-set`, `follow-set`, `build-table` (`{:ok true :k k
:table {[NT window] alt-idx}}` or `{:ok false :conflicts [...]}`), and
`parse grammar k tokens`, which returns a vector tree `[:NT child ...]` or
throws `ex-info` with `:pos`/`:expected`/`:found`. Grammar shape as
earley's; terminals are arbitrary tokens compared with `=`.

```clojure
(require '[tools.parsers.llk :as llk])
(llk/parse {:start :S :rules {:S [[:a :a] [:a :b]]}} 2 [:a :b])  ;; => [:S :a :b]
```

# tools.parsers.swarm

Differential-fuzzing (swarm testing, Groce/Regehr et al.) harness over
earley, cyk and llk. Each *round* samples its own random feature vector
(alphabet size, nonterminal count, alternatives, recursion shape, terminal
probability), then generates CNF grammars + inputs from it — diversity in the
population of configs surfaces feature-interaction bugs that fixed-probability
fuzzing misses.

- earley + cyk must agree; llk participates when `build-table` at k=1
  succeeds, and is `:skip` otherwise.
- One canonical grammar `{:start kw :productions [{:lhs kw :rhs [...]}]}`,
  rendered to each engine's wire shape by `render-cyk` / `render-map-shape`.
- `run-engines grammar input k` → `{:cyk r :earley r :llk r}`;
  `divergent?`; `swarm-round! n-grammars inputs-per-grammar` → every
  divergence with a full repro.
- Input strings are tokenized for llk one host character per Unicode scalar,
  never by index (`nth` on a clz string is a byte offset).

`examples/swarm_demo.clj` runs a bigger unbounded campaign.

`generate-cfg` complements the existing CNF generator. It takes a feature map
and integer seed, returning the same canonical production shape. Every generated
CFG includes epsilon, a unit cycle, a mixed long rule, and terminal base cases.
The local integer PRNG is reproducible across all three runtimes.
`run-cfg-engines` compares converted CYK with the original Earley grammar;
`derive-input` accepts an optional maximum expansion depth (use `2` for small
CFG oracle inputs). The regression gate compares twelve seeds over every
`a`/`b` string through length three plus an out-of-alphabet rejection.


# tools.parsers.lalr

Parser-generator tables from a small grammar map, for grammar analysis and
table inspection. Despite the name it is **SLR(1)**: LR(0) item sets plus
FOLLOW-set lookahead. No canonical LR(1) lookaheads, no LALR state merging,
no runtime parse driver. Pure data work; malformed specs are not validated.

## Grammars

```clojure
(require '[tools.parsers.lalr :as lalr])

{:start :expr
 :productions [{:lhs :expr :rhs [:term :expr-tail]}
               {:lhs :expr-tail :rhs [:plus :term :expr-tail]}
               {:lhs :expr-tail :rhs []}
               {:lhs :term :rhs [:num]}]}
```

Symbols are keywords. Every `:lhs` is a nonterminal; RHS symbols that are not
are terminals. An empty RHS `[]` is epsilon.

## API

| Function | Input | Output |
| --- | --- | --- |
| `grammar` | grammar spec map | normalized grammar map |
| `first-sets` | normalized grammar | `{symbol [first-symbol ...]}` |
| `first-rhs` | FIRST map, RHS vector | FIRST vector for the RHS |
| `follow-sets` | normalized grammar, FIRST map | `{nonterminal [follow-symbol ...]}` |
| `lr0-states` | normalized grammar | vector of LR(0) states |
| `build-table` | grammar spec map | full table result map |

```clojure
(def g (lalr/grammar {:start :s
                      :productions [{:lhs :s :rhs [:a :b]}
                                    {:lhs :a :rhs []}
                                    {:lhs :a :rhs [:x]}
                                    {:lhs :b :rhs [:y]}]}))
(get (lalr/first-sets g) :a)                   ;; => [:epsilon :x]
(lalr/first-rhs (lalr/first-sets g) [:a :b])   ;; => [:x :y]

(def table (lalr/build-table {:start :s :productions [{:lhs :s :rhs [:n]}]}))
(get (:action table) [0 :n])    ;; => {:op :shift :state 1}
(get (:goto table) [0 :s])      ;; => 2
(get (:action table) [2 :$end]) ;; => {:op :accept}
(:conflicts table)              ;; => []
```

Normalized grammar fields: `:start`, `:augmented-start`
(`:tools.parsers.lalr/start`), `:productions` (augmented; index 0 is
`augmented-start -> start`), `:nonterminals` (discovery order), `:terminals`
(sorted), `:by-lhs`.

`build-table` returns `:grammar :first :follow :states :transitions :action
:goto :conflicts`. Actions are `{:op :shift :state n}`, `{:op :reduce :prod
i}`, `{:op :accept}`. FIRST sets use `:epsilon` for nullable; `:$end` is the
end-of-input lookahead.

Conflicts are data, not exceptions: `build-table` keeps the action already in
the table and appends

```clojure
{:state 3 :symbol :a :existing {:op :shift :state 1} :incoming {:op :reduce :prod 1}}
```

[`examples/lalr_table_demo.clj`](examples/lalr_table_demo.clj) prints a
worked example on any host.

# tools.parsers.combinators

Parsec-style parser combinators. A parser is a function from state
`{:input elements :pos i}` to `{:ok true :value v :pos i}` or
`{:ok false :pos i :expected [label ...]}`.

```clojure
(require '[tools.parsers.combinators :as p])

(p/parse (p/sep-by1 (p/satisfy #{\a \b \c} "letter") (p/char \,)) "a,b,c")
;; => {:ok true :value [\a \b \c] :pos 5}

(p/parse-prefix (p/choice (p/then (p/char \a) (p/char \b)) (p/char \c)) "ax")
;; => {:ok false :pos 1 :expected ["'b'"]}   ; furthest failure wins
```

`parse-prefix` runs a parser from position 0; `parse` additionally requires
the whole input to be consumed. Primitives: `pure`, `fail`, `item`,
`satisfy`, `char`, `string`, `eof`. Combinators: `bind`, `map`, `then`
(keep right), `skip` (keep left), `choice` (ordered; on total failure merges
`:expected` of the furthest failures), `many`, `many1`, `optional`,
`between`, `sep-by`, `sep-by1`. `many` stops on a success that consumes
nothing.

The input string is decoded once into Unicode scalars, so `:pos` counts
scalars on every host. An element is a character when the scalar fits in one
host char — always on clz, every BMP scalar on JVM/bb — and a one-scalar
string for an astral scalar on JVM/bb, whose chars are UTF-16 code units.

# tools.parsers.derivative-incremental

Incremental multi-form parsing over the derivative engine: one
self-adjusting computation with a parse cell per form source, assembled into
a vector of derivation trees. Editing one form re-runs exactly one `parse`
plus the O(log N) combiner cells above it.

**Optional**: it requires [corevector-incremental](https://github.com/artmsh/clj-tools-incremental),
the library's only dependency, and nothing else requires it. Its tests run
under a separate alias/task/runner (below) that is skipped when the sibling
checkout `../corevector-incremental` is absent.

```clojure
(require '[tools.parsers.derivative :as d]
         '[tools.parsers.derivative-incremental :as di])

(def st (di/create (d/zero-or-more (d/terminal "a")) ["a" "aa" "b"]))
(di/current-ast st)    ;; => [tree tree nil]  — a rejected form is nil
(di/edit! st 2 "aaa")  ;; => [tree tree tree] — reparses form 2 only
(di/reparse-count st)  ;; => 4
```

`create` compiles the grammar once (a `tools.parsers.derivative` expression;
its `invalid-grammar` error propagates). Invalid arguments — an empty or
non-vector `form-srcs`, a non-string source, an out-of-range `edit!` index —
throw `ex-info` with `:type :tools.parsers.derivative-incremental/invalid-argument`.
There is no release operation: the compiled grammar is immutable data.

# Examples

`examples/` holds runnable scripts with top-level output (not library code):
`cyk_examples.clj`, `cyk_demo.clj`, `earley_demo.clj` (+ its grammars in
`earley_examples.clj`), `swarm_demo.clj`. Run with `src` and `examples` on
the path, e.g. `clz -L src -L examples examples/earley_demo.clj` or
`bb --classpath src:examples examples/earley_demo.clj`.

# Native fast path on clz

clz ships native Zig CYK and Earley engines, hundreds of times faster than the
portable ones running in clz's interpreter (CYK on 200 chars: ~30 ms native
vs ~20 s portable). `tools.parsers.cyk` and `tools.parsers.earley` are
`.cljc`: under clz's `:clz` reader feature, `parse` / `parse-grammar` hand the
input to `clz/cyk-*` / `clz/earley-*`; everywhere else they run the portable
engine. The public contract is the same on every host:

- `compile` / `compile-grammar` always validate portably and return the
  portable immutable value, so compile errors are identical everywhere and
  there is still no release operation.
- On clz, each `parse` compiles the spec natively, parses, and releases the
  native handle in a `finally` — no handle outlives the call (the native
  registry is process-global). Native compile+release costs ~0.8 ms (CYK) /
  ~2 ms (Earley) per call on small grammars; a short parse costs far less,
  so for many tiny inputs that overhead dominates.
- Native throws (bare strings) are rethrown as the same `ex-info`s the
  portable path raises; portable validation makes them unreachable in
  practice.
- Inputs that are not well-formed UTF-8 (clz only) take the portable engine.
  The native path needs clz ≥ v52: earlier builds reconstruct trees
  recursively and segfault past ~3000 levels of depth (art/clz#457).

Note for `.cljc` authors: clz has **both** the `:clj` and `:clz` features, and
`#?(:clj a :clz b)` picks `a` on clz — put the `:clz` branch first.

## Differential gate (clz only)

`script/clz-differential.clj` keeps the two engines honest now that both
ship: on clz it runs the raw `clz/cyk-*` / `clz/earley-*` builtins, the
portable engine (`parse-portable`) and the public API side by side on random
CNF (incl. nullable start) and arbitrary CFGs (ε, left/right recursion,
ambiguity families, string sugar, non-ASCII incl. astral), invalid specs with
one violation each, and non-string parse inputs. It asserts all three `=` —
full tree, `nil`, or error message — and exits non-zero on any divergence.
`script/test-all.sh` runs it at 500 cases per engine with a fixed seed.

```sh
clz -L src script/clz-differential.clj [cases-per-engine] [seed]
CLZ=/path/to/clz script/clz-malformed-utf8.sh   # art/clz#427, malformed UTF-8 terminals
```

# Running the tests

```sh
script/test-all.sh
```

The optional derivative-incremental suite runs on its own:
`clojure -M:incremental`, `bb incremental`, and
`clz -L src -L test -L ../corevector-incremental/src script/clz-incremental.clj`.

Optional `clojure.spec.alpha` definitions for both public APIs live under
`.spec/` (JVM and Babashka only — clz has no spec implementation); load with
`-Sdeps '{:aliases {:spec {:extra-paths [".spec"]}}}'` or
`bb --classpath src:.spec`.

## License

Apache License 2.0.
