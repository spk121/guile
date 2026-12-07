#!/bin/sh
# Print the interesting parts of the build and test logs to the job
# log, so that failures can be diagnosed without downloading artifacts.

section () { echo; echo "======== $1 ========"; }

for f in `find . -name config.log -not -path './app/*' 2>/dev/null`; do
  section "$f: errors"
  grep -n -i -B8 'error' "$f" | tail -n 200
  section "$f: cache variables"
  sed -n '/^## Cache variables/,/^## Output variables/p' "$f"
done

if test -f check-guile.log; then
  section "check-guile.log: failures"
  grep -E '^(FAIL|ERROR|XPASS|UNRESOLVED):' check-guile.log
  section "check-guile.log: tail"
  tail -n 60 check-guile.log
fi

# Automake deletes test-suite.log when a test fails, so also print the
# logs of the failed tests themselves.
for t in `grep -l -E '^:test-result: (FAIL|ERROR|XPASS)' \
            \`find . -name '*.trs' -not -path './app/*' 2>/dev/null\` 2>/dev/null`; do
  f="${t%.trs}.log"
  section "$f"
  test -f "$f" && tail -c 100000 "$f"
done

# A test that crashes leaves a log but no .trs result.
for f in `find . -path ./app -prune -o -name '*.log' -print 2>/dev/null`; do
  case "$f" in */test-suite.log|*/config.log|./*.log) continue ;; esac
  if test ! -f "${f%.log}.trs"; then
    section "$f (no result: crashed or timed out)"
    tail -c 20000 "$f"
  fi
done

for f in `find . -name test-suite.log -not -path './app/*' 2>/dev/null`; do
  section "$f"
  head -c 200000 "$f"
done
exit 0
