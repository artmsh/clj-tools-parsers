#!/usr/bin/env bash
# art/clz#231 — runs the reproducer on every installed runtime. The ticket's
# claim is "both bb and JVM", i.e. unbounded recursion rather than a
# stack-size artifact, so both must agree. clz is run too: its StackOverflow
# is uncatchable (the art/clz#182 divergence), so pre-fix the script aborts
# mid-run there instead of printing a verdict — the control section has
# already printed green by then, so the abort is still attributable. Post-fix
# it must run to completion and exit 0 like the others.
#
#   0  fixed everywhere   1  reproduces on >=1 runtime   2  harness failure
set -u
cd "$(dirname "$0")/.."

worst=0
ran=0

run() {  # name, command...
  local name="$1"; shift
  echo "===== $name"
  "$@"
  local code=$?
  echo "===== $name exit=$code"
  echo
  ran=$((ran + 1))
  [ "$code" -gt "$worst" ] && worst=$code
  return 0
}

if command -v bb >/dev/null 2>&1; then
  run "babashka $(bb --version)" bb -cp src repro/231_delta_cycle_guard.clj
else
  echo "babashka not installed — skipped"
fi

if command -v clojure >/dev/null 2>&1; then
  run "jvm clojure" clojure -Sdeps '{:paths ["src"]}' -M repro/231_delta_cycle_guard.clj
else
  echo "clojure not installed — skipped"
fi

if command -v clz >/dev/null 2>&1; then
  # --skip-hang-probe: clz's deref timeout does not preempt a tight loop,
  # so the resolve-id alias-cycle probe would wedge rather than report.
  run "clz $(clz --version)" clz -L src repro/231_delta_cycle_guard.clj --skip-hang-probe
else
  echo "clz not installed — skipped"
fi

# The ticket's claim is specifically "both bb AND JVM" — that pairing is what
# distinguishes unbounded recursion from a stack-size artifact. Certifying a
# fix from a single runtime would throw that away, so fewer than two is a
# harness failure, not a pass.
if [ "$ran" -lt 2 ]; then
  echo "only $ran runtime(s) available — need at least babashka and JVM clojure"
  exit 2
fi

echo "worst exit across $ran runtime(s) = $worst"
exit "$worst"
