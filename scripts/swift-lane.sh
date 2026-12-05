#!/usr/bin/env bash
set -euo pipefail

# The guard of the Swift lanes in .mdl/defs/tests.md: without swift a lane fails on Linux and
# is skipped (exit 0, the command is not run) elsewhere; with swift the command replaces this
# process.

if [[ $# -lt 2 ]]; then
  echo "Usage: $0 <skip-message> <command...>" >&2
  exit 1
fi

SKIP_MESSAGE="$1"
shift

if ! command -v swift &> /dev/null; then
  if [[ "$(uname)" == "Linux" ]]; then
    echo "Swift is required on Linux but was not found in PATH" >&2
    exit 1
  fi
  echo "$SKIP_MESSAGE"
  exit 0
fi

exec "$@"
