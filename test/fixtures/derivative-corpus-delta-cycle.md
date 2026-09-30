# `d/parse` overflows the stack on nullable left-recursive grammars

Found by differential-testing the visualization's generated corpus against
`tools.parsers.derivative`: 120 grammars, 478 probes — all 120 compile,
468 probes agree with four independent parsers (Earley, CYK, LL(1), LALR(1)),
10 raise `StackOverflowError`. Reproduced identically on babashka 1.12.218 and
JVM Clojure 1.12.0, so it is unbounded recursion, not a stack-size accident.

## Minimal repro

```clojure
(require '[tools.parsers.derivative :as d])

(def g [:recursive :S
        [:choice [:epsilon]
         [:sequence [:reference :S] [:zero-or-more [:terminal "a"]]]]])

(d/parse (d/compile-grammar g) "a")
;; => java.lang.StackOverflowError
```

Language is `a*`. Input is **one** scalar, so this is not the input-length axis
noted at `derivative.clj:50` (art/clz#198); grammar depth is 4, far under
`max-grammar-depth`.

## Cause

`compile-grammar` is fine. The overflow is in `delta` (`derivative.clj:502`):

```
tools.parsers.derivative$resolve_id   derivative.clj:182
tools.parsers.derivative$node_of      derivative.clj:185
tools.parsers.derivative$delta        derivative.clj:503   ; :sequence
tools.parsers.derivative$delta        derivative.clj:508   ; :choice
tools.parsers.derivative$delta        derivative.clj:514   ; :merge
tools.parsers.derivative$delta        derivative.clj:512   ; :merge
...  (1024 frames)
```

`derive1`'s knot-tying makes the derivative of a nullable left-recursive grammar
a **cyclic** pool graph — that is exactly what the placeholder/`:alias` machinery
exists for. `delta` then walks that graph with plain recursion and no visited
set, so `:sequence` → `:choice` → `:merge` → `:sequence` … never bottoms out.
`delta-star-chain` was already made iterative for the repetition axis; the
general `delta` walk has no equivalent guard.

Note `delta` is not only the final tree extraction: `derive-inner` calls it
mid-parse to build `:eps-tree` nodes on the nullable-left branches of
`:sequence` (`derivative.clj:431`) and `:star-cons` (`:452`). So the throw can
land on a string the grammar *rejects*, before any verdict is reached:

```clojure
(def g2 [:zero-or-more
         [:recursive :S
          [:choice [:sequence [:terminal "b"] [:terminal "b"]]
           [:sequence [:reference :S]
            [:zero-or-more [:choice [:sequence [:terminal "c"] [:terminal "c"]]
                            [:terminal "b"]]]]]]])
(def c (d/compile-grammar g2))
(d/parse c "bbc")    ;; => nil          (correct: reject)
(d/parse c "bbcc")   ;; => StackOverflowError  (should accept)
(d/parse c "bbccc")  ;; => StackOverflowError  (should reject)
```

`resolve-id` (`derivative.clj:181`) is a second, latent hazard on the same
graphs: it recurs through `:alias` chains with no cycle guard, so a placeholder
that ever aliases into a cycle loops forever.

## Corpus probes that hit it

| seed | inputs |
|---|---|
| 56 | `"cabababababab"`, `"aabababababab"`, `"cabababababa"` |
| 62 | `"cbaabbaabbaab"`, `"cbaabbaabbaa"` |
| 63 | `"cbbbbbbbbbbbbb"` |
| 106 | `"bbcccccccccccc"`, `"bbccccccccccc"` |
| 119 | `"bbbbbbbbabbbbbb"`, `"bbbbbbbbabbbbb"` |

Every one is left-recursive with a nullable escape branch and a nullable tail.

## Note for the visualization

The lab's JS port of the engine decides **acceptance only** — it never runs
`delta` — and its `resolve` is bounded, so it returns a verdict where the
Clojure engine overflows. The page states this limitation.

## Reproducing the sweep

```sh
node test-core.mjs                                    # writes corpus.edn
bb -cp <repo>/src verify.clj corpus.edn
```
