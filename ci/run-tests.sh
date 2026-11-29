#!/usr/bin/env bash
# `make test`: the test gate. Runs the workspace's tests; a failure fails the
# run. Uses cargo-nextest when present (nicer output, per-test process
# isolation), otherwise plain cargo test.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
. "$HERE/lib/util.sh"
ROOT="$(ci_repo_root)"

# A shard names the packages it owns; empty means the whole workspace. One
# platform can be slow enough that running its suites in a row costs more
# than the work they measure, so the workflow may hand each job a part.
SELECT=(--workspace)
if [ -n "${CI_TEST_PACKAGES:-}" ]; then
    SELECT=()
    for package in $CI_TEST_PACKAGES; do
        SELECT+=(-p "$package")
    done
fi

# A probe names one family of stories. While a platform's sandbox is being
# measured, twenty-five minutes per answer is too much to pay for a question
# about two of them. Empty runs everything.
if ci_have cargo-nextest; then
    # A run with nothing to run has nothing to run, and that is the answer
    # rather than a failure. Two ways to get there: a shard that does not own
    # the family a probe names, and a shard whose member has no stories at all
    # -- a proc-macro crate's stories live in the crates that use it, and
    # nextest calls its empty binary a failure.
    if [ -n "${CI_TEST_ONLY:-}" ]; then
        exec cargo nextest run "${SELECT[@]}" -E "$CI_TEST_ONLY" --no-tests=pass \
            --manifest-path "$ROOT/Cargo.toml"
    fi
    exec cargo nextest run "${SELECT[@]}" --no-tests=pass \
        --manifest-path "$ROOT/Cargo.toml"
fi
# Every failure at once. A run that stops at the first red suite hides the
# rest, and on a slow platform each hidden failure costs another whole run.
exec cargo test "${SELECT[@]}" --no-fail-fast --manifest-path "$ROOT/Cargo.toml"
