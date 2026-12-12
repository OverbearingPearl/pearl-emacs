#!/usr/bin/env bash
# Shared shell helpers. Bash 3.2 compatible (macOS ships it): no associative
# arrays, no mapfile. Parsing-heavy work lives in the ci-tools binary; this
# file is only the glue every script sources.

# The suite directory: where these scripts live, regardless of the caller.
ci_suite_dir() {
    local src="${BASH_SOURCE[0]}"
    cd "$(dirname "$src")/.." && pwd
}

# The consumer repository root.
ci_repo_root() {
    git rev-parse --show-toplevel 2>/dev/null || pwd
}

# Path to the ci-tools binary, building it on first use. The build is cached
# by cargo; subsequent calls are a no-op rebuild check.
ci_tools_bin() {
    local suite="$1"
    local bin="$suite/tools/target/release/ci-tools"
    if [ ! -x "$bin" ]; then
        bin="$suite/tools/target/debug/ci-tools"
    fi
    # Rebuild when the tool's own sources are newer than the binary. A binary
    # that is merely present runs the rules it was built with and says nothing,
    # so a change to a check is invisible until something deletes it -- and the
    # suite has no project of its own to notice.
    local stale=""
    if [ -x "$bin" ]; then
        stale="$(find "$suite/tools/src" "$suite/tools/Cargo.toml" -newer "$bin" 2>/dev/null | head -1)"
    fi
    if [ ! -x "$bin" ] || [ -n "$stale" ]; then
        (cd "$suite/tools" && cargo build --quiet >&2) || return 1
        bin="$suite/tools/target/debug/ci-tools"
    fi
    printf '%s\n' "$bin"
}

# Run the tool's own formatting check and tests. The suite has no project of
# its own, so a check left to whoever remembers to run it is a check nobody
# runs. Silent unless it fails.
ci_tools_self_check() {
    local suite="$1" out
    if ! out="$(cd "$suite/tools" && cargo fmt --check 2>&1 && cargo test --quiet 2>&1)"; then
        printf '%s\n' "$out" >&2
        return 1
    fi
}

# A scratch directory cleaned on exit. Caller sets CI_TMP.
ci_mktemp() {
    CI_TMP="$(mktemp -d "${TMPDIR:-/tmp}/ci-rust.XXXXXX")"
    trap 'rm -rf "$CI_TMP"' EXIT
}

ci_die() {
    printf 'ci: %s\n' "$*" >&2
    exit 2
}

# Is a command available?
ci_have() {
    command -v "$1" >/dev/null 2>&1
}