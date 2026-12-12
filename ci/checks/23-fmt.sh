#!/usr/bin/env bash
# 23-fmt: the tree is what rustfmt would write
set -euo pipefail
if [ "${1:-}" = "--meta" ]; then
    printf '%s\t%s\t%s\t%s\n' "fmt" "global" "main business test tooling" "the tree is what rustfmt would write"
    exit 0
fi
TOOLS=""; ROOT="."; SUITE="ci"; FILES=()
while [ $# -gt 0 ]; do
    case "$1" in
        --tools) TOOLS="$2"; shift 2 ;;
        --root) ROOT="$2"; shift 2 ;;
        --suite) SUITE="$2"; shift 2 ;;
        *) FILES+=("$1"); shift ;;
    esac
done
# Formatting is one act per workspace, so a tree with no manifest at its
# root owes nothing here.
[ -f "$ROOT/Cargo.toml" ] || exit 0
ABS="$(cd "$ROOT" && pwd)"
OUT="$(cd "$ROOT" && cargo fmt --all -- --check 2>&1)" && exit 0
# rustfmt names the first differing line of each file as `Diff in PATH:LINE:`.
# A failure with no such line is the formatter itself (a missing component, a
# manifest it cannot read), and it must still trip the gate.
FOUND=0
while IFS= read -r line; do
    case "$line" in
        "Diff in "*)
            rest="${line#Diff in }"
            rest="${rest%:}"
            line_no="${rest##*:}"
            file="${rest%:*}"
            case "$file" in "$ABS"/*) file="${file#"$ABS"/}" ;; esac
            printf 'ERROR\t%s\t%s\t%s\t%s\n' "fmt" "$file" "$line_no" "run 'cargo fmt --all': the tree is not what rustfmt would write"
            FOUND=1
            ;;
    esac
done < <(printf '%s\n' "$OUT")
if [ "$FOUND" -eq 0 ]; then
    first="$(printf '%s\n' "$OUT" | head -1 | tr '\t\n' '  ')"
    printf 'ERROR\t%s\t%s\t%s\t%s\n' "fmt" "<fmt>" "1" "${first:-rustfmt failed with no message}"
fi
exit 0
