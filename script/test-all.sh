#!/usr/bin/env bash
# Run the suite on every supported runtime. Any failure fails the script.
set -euo pipefail
cd "$(dirname "$0")/.."

fail=0

echo "── JVM Clojure ────────────────────────────"
# `clojure`, not `clj`: the latter wraps the former in rlwrap, which aborts
# with "My terminal reports width=0" when there is no TTY — i.e. under CI.
clojure -M:test || fail=1

echo
echo "── Babashka ───────────────────────────────"
bb test || fail=1

echo
echo "── clz ────────────────────────────────────"
clz_out=$(clz -L src -L test test test/tools/parsers_scaffold_test.clj \
                                  test/tools/parsers/derivative_test.clj \
                                  test/tools/parsers/packrat_test.clj \
                                  test/tools/parsers/cyk_test.clj \
                                  test/tools/parsers/earley_test.clj \
                                  test/tools/parsers/llk_test.clj \
                                  test/tools/parsers/swarm_test.clj \
                                  test/tools/parsers/lalr_test.clj \
                                  test/tools/parsers/combinators_test.clj 2>&1) || fail=1
echo "$clz_out" | tail -4
# `clz test` reports a file that fails to read or compile and carries on
# with the rest, so a green summary alone does not prove every file ran.
if echo "$clz_out" | grep -Eq '^(Syntax|Compile) error'; then
  echo "$clz_out" | grep -E '^(Syntax|Compile) error'
  fail=1
fi
# The real gate is `clz test`'s exit code above: non-zero on a failing `is`,
# an error inside `is`, and a file that fails to load (measured, clz
# e2da07f2c302). The count grep only guards against a clz exit-code
# regression; do not match the "Ran N tests…" line — its wording changed
# once already (art/clz#326) and silently broke this gate (#6).
if ! echo "$clz_out" | grep -q ' 0 failures, 0 errors'; then
  fail=1
fi

echo
echo "── clz: native vs portable cyk/earley (differential gate) ──"
# On clz, tools.parsers.{cyk,earley} dispatch to the native Zig engines; this
# pins the portable engines (used on JVM/bb) to them — full trees, rejects and
# error messages. Fixed seed, CI-sized; run larger by hand (see the script).
gate_out=$(clz -L src script/clz-differential.clj 500 20260928 2>&1) || fail=1
echo "$gate_out" | grep -E '^(cyk|earley): |^divergences'
if ! echo "$gate_out" | grep -q '^divergences: 0$'; then
  echo "$gate_out" | tail -20
  fail=1
fi

echo
echo "── derivative: fuzzer corpus (regression gate) ──"
# 120 generated grammars, 478 probes with agreed accept/reject; the corpus
# that caught art/clz#231. Gates on all three runtimes via exit code.
clojure -M script/derivative-corpus.clj || fail=1
bb -cp src script/derivative-corpus.clj || fail=1
clz -L src script/derivative-corpus.clj || fail=1

echo
echo "── derivative-incremental (optional dep) ──"
# The one namespace with a dependency (corevector-incremental). Own alias,
# runner and legs, so a checkout without the sibling stays green: skipped,
# not failed, when it is absent.
inc_root=../corevector-incremental
if [ ! -d "$inc_root" ]; then
  echo "skipped — $inc_root not checked out"
else
  clojure -M:incremental || fail=1
  bb incremental || fail=1
  # Script mode: `clz test` ignores -L (art/clz#328). It also reports a
  # namespace that failed to load as 0 tests, hence the count check.
  clz_inc_out=$(clz -L src -L test -L "$inc_root/src" script/clz-incremental.clj 2>&1) || fail=1
  echo "$clz_inc_out" | tail -3
  if ! echo "$clz_inc_out" | grep -Eq '^Ran [1-9][0-9]* tests' ||
     ! echo "$clz_inc_out" | grep -q ' 0 failures, 0 errors'; then
    fail=1
  fi
fi

echo
echo "── benchmark corpus (informational only, art/clz#195 §3) ──"
clz -L src bench/derivative_bench.clj || true
clz -L src bench/packrat_bench.clj || true

echo
if [ "$fail" -eq 0 ]; then
  echo "all runtimes green"
else
  echo "FAILURES — see above"
fi
exit "$fail"
