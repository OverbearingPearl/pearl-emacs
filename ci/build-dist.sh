#!/usr/bin/env bash
# `make dist`: build release artifacts into dist/. For a library workspace
# this packages each publishable crate; for a binary workspace it builds
# release binaries. Report what landed; never publish.
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
. "$HERE/lib/util.sh"
ROOT="$(ci_repo_root)"
DIST="$ROOT/dist"
mkdir -p "$DIST"

# Release binaries, when the workspace builds any. A portable loop, not
# `find -perm`: BSD and GNU disagree on the syntax, and Windows binaries carry
# a .exe suffix. Copy regular executable files, skipping build byproducts.
# `--bins` is a no-op for a library workspace, so packaging its crates does
# not pay for a release build of libraries nobody runs. The target comes from
# CARGO_BUILD_TARGET when a runner builds another architecture than its own,
# and the binaries then sit in that target's directory.
TARGET="${CARGO_BUILD_TARGET:-}"
if [ -n "$TARGET" ]; then
    cargo build --workspace --release --bins --manifest-path "$ROOT/Cargo.toml" \
        --target "$TARGET"
    BIN_DIR="$ROOT/target/$TARGET/release"
else
    cargo build --workspace --release --bins --manifest-path "$ROOT/Cargo.toml"
    BIN_DIR="$ROOT/target/release"
fi
for bin in "$BIN_DIR"/*; do
    [ -f "$bin" ] && [ -x "$bin" ] || continue
    case "$bin" in
        *.d|*.so|*.dylib|*.dll|*.lib|*.exp|*.pdb|*.rlib) continue ;;
    esac
    cp "$bin" "$DIST/"
done

# Package crates that are not publish=false.
for manifest in "$ROOT"/crates/*/Cargo.toml "$ROOT"/Cargo.toml; do
    [ -f "$manifest" ] || continue
    if grep -q 'publish *= *false' "$manifest"; then
        continue
    fi
    dir="$(dirname "$manifest")"
    if ! (cd "$dir" && cargo package --allow-dirty --no-verify --target-dir "$ROOT/target" \
        >/dev/null 2>"$DIST/.package-err"); then
        printf 'warning: could not package %s:\n' "$(basename "$dir")" >&2
        sed 's/^/  /' "$DIST/.package-err" >&2
    fi
    rm -f "$DIST/.package-err"
done
find "$ROOT/target/package" -maxdepth 1 -name '*.crate' -exec cp {} "$DIST/" \; 2>/dev/null || true

printf 'dist artifacts:\n'
ls -1 "$DIST" 2>/dev/null | sed 's/^/  /' || printf '  (none)\n'