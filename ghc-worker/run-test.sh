#!/usr/bin/env bash
# Runs the test executable, given as the first argument, in a temporary
# directory of its own.
set -euo pipefail
exe=$1
shift
# Needed so test output displays correctly
export LANG=C.UTF-8

TMPBASE=$(mktemp --tmpdir=/tmp -d buck_test_sandbox.XXXXXX)
export TMPDIR="$TMPBASE"
export TMP="$TMPBASE"
export TEMP="$TMPBASE"

"$exe" "$@"
