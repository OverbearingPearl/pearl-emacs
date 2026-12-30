#!/usr/bin/env bash
# `make coverage`: a report. `make coverage-check` (--check) also fails when
# the line coverage falls below `[coverage] min-percent`, through llvm-cov's
# own `--fail-under-lines`. Uses cargo-llvm-cov when present; otherwise prints
# how to get it.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
. "$HERE/lib/util.sh"
ROOT="$(ci_repo_root)"
CHECK=0
for arg in "$@"; do
    case "$arg" in
        --check) CHECK=1 ;;
        *) ci_die "unknown argument: $arg" ;;
    esac
done

if ! ci_have cargo-llvm-cov; then
    printf 'coverage: cargo-llvm-cov is not installed.\n'
    printf '  install: cargo install cargo-llvm-cov  (or: ci/deps.sh)\n'
    exit 0
fi

TOOLS="$(ci_tools_bin "$HERE")" || ci_die "could not build ci-tools"
FLOOR=""
if [ "$CHECK" = 1 ]; then
    FLOOR="$("$TOOLS" config get --root "$ROOT" --suite "$HERE" coverage-min)"
    if [ -z "$FLOOR" ]; then
        printf 'coverage-check: [coverage] min-percent is not set; nothing to gate.\n'
        CHECK=0
    fi
fi
ARGS=(llvm-cov --workspace --manifest-path "$ROOT/Cargo.toml" --summary-only)
[ "$CHECK" = 0 ] || ARGS+=(--fail-under-lines "$FLOOR")
exec cargo "${ARGS[@]}"
