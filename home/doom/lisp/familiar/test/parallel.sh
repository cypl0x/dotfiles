#!/usr/bin/env bash
# The ERT tests loaded by the arguments (as for `emacs --batch'), in as many
# Emacsen as there are processors, four at most: each takes the tests whose
# name hashes to its number.  A part that fails is shown whole, of the
# others only the count.
set -euo pipefail
# From a git hook GIT_DIR may be set, and the tests' own repositories would
# be the one it names.
# shellcheck disable=SC2046  # one name per word is meant
unset $(git rev-parse --local-env-vars 2>/dev/null)
emacs=${EMACS:-emacs}
parts=$(nproc 2>/dev/null || echo 1)
((parts > 4)) && parts=4
out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT
pids=()
failed=0
for ((i = 0; i < parts; i++)); do
  "$emacs" -Q --batch "$@" \
    --eval "(ert-run-tests-batch-and-exit '(satisfies (lambda (test) (= $i (mod (sxhash-equal (symbol-name (ert-test-name test))) $parts)))))" \
    >"$out/$i" 2>&1 &
  pids+=($!)
done
for ((i = 0; i < parts; i++)); do
  if wait "${pids[$i]}"; then
    grep '^Ran ' "$out/$i"
  else
    failed=1
    cat "$out/$i"
  fi
done
exit $failed
