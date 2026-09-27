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
                                  test/tools/parsers/swarm_test.clj 2>&1) || fail=1
echo "$clz_out" | tail -4
# `clz test` reports a file that fails to read or compile and carries on
# with the rest, so a green summary alone does not prove every file ran.
if echo "$clz_out" | grep -Eq '^(Syntax|Compile) error'; then
  echo "$clz_out" | grep -E '^(Syntax|Compile) error'
  fail=1
fi
if ! echo "$clz_out" | grep -Eq '^Ran [1-9][0-9]* tests[ .]' ||
   ! echo "$clz_out" | grep -q ' 0 failures, 0 errors'; then
  fail=1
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
