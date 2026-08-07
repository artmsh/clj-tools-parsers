# corevector.parsers.derivative

A portable Clojure derivative-parser engine — string parsing via
Brzozowski-style derivatives, extracted from clz.

Runs unmodified on **JVM Clojure**, **Babashka**, and
**clz**. No dependencies beyond `clojure.core`;
no atoms, no mutable refs.

## Grammars

Grammar expressions are canonical EDN vectors, built with descriptive
constructors:

```clojure
(require '[corevector.parsers.derivative :as d])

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

## Errors

All failures are `ex-info`s carrying a fully-qualified `:type`:

| `:type` | Raised by | `ex-data` |
| --- | --- | --- |
| `:corevector.parsers.derivative/invalid-grammar` | `compile-grammar` | `:reason`, `:form`, `:path` (+ `:label`, `:depth`/`:max-depth`) |
| `:corevector.parsers.derivative/state-limit-exceeded` | `parse` | `:states-allocated`, `:max-states`, `:step` |
| `:corevector.parsers.derivative/invalid-options` | `parse` | `:reason`, `:option`, `:value` |

`invalid-grammar` `:reason` is a closed set: `:malformed-form`,
`:malformed-terminal`, `:invalid-reference`, `:unreachable-branch`,
`:nullable-repetition`, `:excessive-nesting-depth`.

## Running the tests

```sh
script/test-all.sh
```

## License

Apache License 2.0.
