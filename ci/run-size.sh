#!/usr/bin/env bash
# `make size`: a report, never a gate. `make size-check` (--check) also fails
# when the report clears a ceiling in [size]: max-lines on the total, max-large
# on how many modules reach the large threshold. Without a ceiling there is
# nothing to fail.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
. "$HERE/lib/util.sh"
ROOT="$(ci_repo_root)"
CHECK=""
for arg in "$@"; do
    case "$arg" in
        --check) CHECK="--check" ;;
        *) ci_die "unknown argument: $arg" ;;
    esac
done
TOOLS="$(ci_tools_bin "$HERE")" || ci_die "could not build ci-tools"
"$TOOLS" size --root "$ROOT" --suite "$HERE" $CHECK
