#!/usr/bin/env bash
# `make perf` (--report) and `make perf-check` (the nightly gate).
#
# Runs criterion benches and reads target/criterion/<name>/new/estimates.json.
# --report prints the timings and never fails. Without --report, each budget
# in [perf] is enforced: the estimate must be <= max (and >= min when given). A
# bench with no budget is reported, not gated. No benches at all is a clean
# exit. --estimates-only skips the run and reads the estimates already on disk
# (a lint-time check that wants the last run, not a new one).
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
. "$HERE/lib/util.sh"
ROOT="$(ci_repo_root)"
REPORT=0
ESTIMATES_ONLY=0
for arg in "$@"; do
    case "$arg" in
        --report) REPORT=1 ;;
        --estimates-only) ESTIMATES_ONLY=1 ;;
        *) ci_die "unknown argument: $arg" ;;
    esac
done

if [ "$ESTIMATES_ONLY" = 0 ]; then
    if ! ls "$ROOT"/crates/*/benches/*.rs >/dev/null 2>&1 && ! ls "$ROOT"/benches/*.rs >/dev/null 2>&1; then
        printf 'perf: no benches found; nothing to measure.\n'
        exit 0
    fi

    cargo bench --workspace --manifest-path "$ROOT/Cargo.toml" >/dev/null 2>&1 || true
fi

TOOLS="$(ci_tools_bin "$HERE")" || ci_die "could not build ci-tools"

python3 - "$ROOT" "$HERE" "$TOOLS" "$REPORT" <<'PY'
import json, os, subprocess, sys
root, here, tools, report = sys.argv[1], sys.argv[2], sys.argv[3], sys.argv[4] == "1"
crit = os.path.join(root, "target", "criterion")
means = {}
if os.path.isdir(crit):
    for name in sorted(os.listdir(crit)):
        est = os.path.join(crit, name, "new", "estimates.json")
        if os.path.isfile(est):
            try:
                with open(est) as fh:
                    means[name] = json.load(fh)["mean"]["point_estimate"]
            except (ValueError, KeyError):
                pass
if not means:
    print("perf: no criterion estimates produced.")
    sys.exit(0)
print("perf report (estimate ns, lower is better):")
for name, ns in means.items():
    print("  %-32s %12.1f ns" % (name, ns))
if report:
    sys.exit(0)

# Gate mode: enforce configured budgets.
#
# `budget()` returns None only when the tool says there is no such budget
# (`unknown perf budget: <name>` on stderr). Every other failure -- the binary
# missing or not executable, a malformed [perf] table, an unexpected exit --
# is raised: an unreadable budget is a broken gate, not an unconfigured bench,
# and skipping it would be a green run that checked nothing.
class Unreadable(Exception):
    pass

def budget(name):
    try:
        out = subprocess.run([tools, "config", "get", "perf." + name,
                              "--root", root, "--suite", here],
                             capture_output=True, text=True)
    except OSError as exc:
        raise Unreadable(str(exc))
    if out.returncode != 0:
        if "unknown perf budget:" in out.stderr:
            return None
        raise Unreadable((out.stderr or out.stdout).strip() or ("exit %d" % out.returncode))
    if "max=" not in out.stdout:
        raise Unreadable("unexpected output: %r" % out.stdout)
    kv = dict(p.split("=", 1) for p in out.stdout.split() if "=" in p)
    return kv

fail = 0
for name, ns in means.items():
    try:
        b = budget(name)
    except Unreadable as exc:
        print("FAILED: %s budget could not be read: %s" % (name, exc))
        fail += 1
        continue
    if not b:
        continue
    unit = b.get("metric") or "mean"
    if b.get("max") and ns > float(b["max"]):
        print("FAILED: %s %s %.1f ns exceeds max %s ns" % (name, unit, ns, b["max"]))
        fail += 1
    if b.get("min") and ns < float(b["min"]):
        print("FAILED: %s %s %.1f ns below min %s ns" % (name, unit, ns, b["min"]))
        fail += 1
sys.exit(1 if fail else 0)
PY
