#!/usr/bin/env bash
# clz-only check for art/clz#427: a terminal string holding malformed UTF-8
# (only constructible on clz, via `slurp` of raw bytes) must compile-fail
# with "invalid symbol in production" in both ports, like the native engines.
# Needs a clz whose builtins carry the #427 fix; v51 as released panics in
# the native engine instead.
#
#   CLZ=/path/to/clz script/clz-malformed-utf8.sh
set -euo pipefail
cd "$(dirname "$0")/.."
clz=${CLZ:-clz}
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
printf 'a\xF0\x9F' > "$tmp/truncated-lead.txt"
printf '\xF0\x9F' > "$tmp/lone-lead.txt"
printf '\x80' > "$tmp/stray-continuation.txt"
"$clz" -L src -e "
(require '[tools.parsers.earley :as earley] '[tools.parsers.cyk :as cyk])
(defn msg [f] (try (f) :compiled (catch Exception e (or (ex-message e) e))))
(def bad (atom 0))
(doseq [f [\"$tmp/truncated-lead.txt\" \"$tmp/lone-lead.txt\" \"$tmp/stray-continuation.txt\"]]
  (let [s (slurp f)
        rows [[:earley-native (msg #(clz/earley-compile {:start :S :rules {:S [[s]]}}))]
              [:earley-port (msg #(earley/compile-grammar {:start :S :rules {:S [[s]]}}))]
              [:cyk-native (msg #(clz/cyk-compile {:start :S :rules [[:S s]]}))]
              [:cyk-port (msg #(cyk/compile {:start :S :rules [[:S s]]}))]]]
    (doseq [[k m] rows]
      (println f k (pr-str m))
      (when-not (= m \"invalid symbol in production\") (swap! bad inc)))))
(println (if (zero? @bad) \"malformed-utf8: all rejected\" (str \"malformed-utf8: \" @bad \" FAILED\")))
(when (pos? @bad) (throw (ex-info \"malformed-utf8 failed\" {})))"
