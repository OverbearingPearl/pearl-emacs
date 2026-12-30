# The ci-rust manual

What each check wants, and how to satisfy it. The table of checks is generated
(`ci/run-checks.sh --list`), not committed; this file is the prose the table
cannot carry. A check named here behaves the same in every project that pulls
the suite — the project changes the *policy* in `config/ci.toml`, not the
check.

## How a run works

`run-checks.sh` discovers `checks/*.sh` sorted by filename. Each check answers
`--meta` with `name<TAB>scope<TAB>classes<TAB>description`. A `file`-scoped
check runs over the files whose class is in its class list; a `global` check
runs once over the repository. Every check emits TSV records on stdout:

```
SEVERITY<TAB>check<TAB>file<TAB>line<TAB>message
```

`SEVERITY` is `ERROR` or `WARN`. The orchestrator prints them as
`file:line: [check] message`, adds GitHub annotations under Actions, and exits
nonzero iff there is at least one `ERROR`. A check always exits 0 itself; the
gate is the orchestrator's, counted from the records. This is why a check can
report a hundred problems and still let the next check run.

## Classes

A file's class is decided by where it lives, not by what it says:

- `main` — the root crate's entry source, when `main-crate` names it.
- `business` — a `.rs` under `src-dir` (default `crates`) or `src/`.
- `test` — under `test-dir` (default `tests`), a `tests/` directory, or a
  `*-tests.rs` / `*_tests.rs` file.
- `tooling` — under `tooling-dir` (default `ci`) or `tools/`.
- `vendor` — under `vendor-dir` (default `vendor`).

A file in none of these is reported by `--files` as outside the package and
is not checked. `vendor` is exempt from every style rule; the one rule that
reaches it is `dependency-direction` (a vendored crate may depend only on
another vendored crate).

## The tool checks

### 00-rustdoc
`cargo doc --workspace --no-deps` with `RUSTDOCFLAGS="-D warnings"`. A missing
doc comment on a public item, a broken intra-doc link, or any rustdoc warning
is an ERROR. Satisfy it by documenting public items and fixing link targets.

### 01-cargo-lint
`cargo clippy --workspace --all-targets -- -D warnings`. Every clippy lint is
an ERROR at its primary span. Satisfy it by fixing the lint or, where a lint is
wrong for the code, `#[allow(...)]` with a reason. Do not blanket-allow.

### 02-build
`cargo build --workspace`. The workspace must compile. A hard failure with no
diagnostic becomes one ERROR record so the gate still trips.

## The structural checks

### 03-blank-lines
No file opens with a blank line; no three consecutive blank lines anywhere.
One blank line separates items; two is the most a gap ever needs.

### 04-header-comment
A `business` or `main` module opens with a `//!` module doc, not a plain `//`
comment and not bare code. `test` and `tooling` files may open with a plain
comment. `vendor` is exempt.

### 05-comment-width
Comment lines stay within `comment-width` columns (default 80). A line carrying
a URL is excused. A line is a comment when it opens with `//`, `/*`, `*/`, or a
`*` followed by a space, which is how a block comment continues. Code lines are
not this check's business — `rustfmt` owns those — so a `*` packed against an
expression (a dereference) is never read as a comment.

### 06-banned-construct
No line matches a `[[banned]]` regex from the policy. Each match shows the
configured suggestion. Empty by default; a project adds its own (for example
`dbg!`, or `unwrap` in business code). `vendor` is exempt.

### 07-meta-info
Every `[package]` manifest carries `name`, `version`, `license`, `description`
and `edition`. A pure workspace manifest (no `[package]`) owes nothing.

### 08-module-name
A `.rs` file's stem is lower snake_case (`[a-z0-9_-]+`). `mod.rs`, `lib.rs` and
`main.rs` pass. A CamelCase or spaced file name is an ERROR.

### 09-crate-prefix
When `crate-prefix` is set, every `business`/`main` crate's name starts with
it. This keeps a workspace's crates namespaced. Empty prefix disables it.

### 10-naming
Types (`struct`/`enum`/`trait`/`type`) are CamelCase; functions are snake_case.
A cheap regex pass — clippy catches the rest. `vendor` is exempt.

### 11-test-suffix
A file named `*-tests.rs` / `*_tests.rs` must live in the `test` class. A
business module must not wear the test suffix.

### 12-dependency-direction
A crate may depend only on crates whose class is in its profile's
`may-require`. Read from `cargo metadata` (workspace members only; external
crates are ignored). `vendor` may depend only on `vendor`. This is the rule
that reaches vendored code.

### 13-msrv
A crate's `rust-version` is at or above the repository's floor (`msrv`,
default: the suite's 1.85). A crate that declares an older floor fails rather
than lowering it.

A repository may raise its floor in `config/ci.toml` when its dependencies ask
for more than the suite does -- a program that pulls in a crate needing a newer
compiler, for instance. The `msrv` job compiles with that same number, so the
declaration and the compiler agree. The suite's own manifests under `ci/` are
not checked against it: they are built by the suite, not by the repository.

### 14-edition
A crate's `edition` equals the configured `edition` (default 2024). One edition
across the workspace.

### 15-text-hygiene
LF endings (no CRLF), exactly one final newline, no trailing whitespace. A tab
is a WARN (rustfmt uses spaces). `vendor` is exempt.

### 16-policy
The configuration is self-consistent: every class has a profile; every layer
in `order` has members; every crate named in a layer exists; every `[[banned]]`
regex compiles. A policy that contradicts itself is an ERROR before any code is
read.

### 17-project-neutral
The suite's own source (`ci/` and `tools/`) must not name the project it
happens to be checking — no occurrence of `crate-prefix` in suite `.rs`/`.sh`/
`.toml`. The suite is generic; a project name in it is a leak.

### 18-doc-links
Every relative Markdown link target exists, and every `#anchor` resolves to a
heading slug in the target file. External (`http`, `mailto`) links are not
checked. A page that moves takes its inbound links with it.

### 19-header-name
When a module opens with a `//! name --- description` header, `name` matches
the file stem. A header that names a different module is an ERROR. Modules
without that header shape are left alone.

### 20-adr-format
Each `docs/decisions/NNNN-*.md` (except `0000-*` and `superseded/`) keeps the
Nygard shape this suite expects: a `# N. Title` heading, a `Date:` line, and
`## Status`, `## Context`, `## Options considered`, `## Decision`,
`## Consequences` sections, the last ending with a line beginning `Cost:`. A
choice with no stated price is not a choice. No-op when `docs/decisions/` is
absent.

### 21-layer-order
When `[layers] order` is non-empty, every `business`/`main` crate must belong
to a layer (else "an undeclared crate is one nobody placed"), and may depend
only on crates in its own layer or a preceding one (or its `may-require`
override). Read from `cargo metadata`. No-op when no layers are declared.

### 22-stub-orphans
No `todo!()` or `unimplemented!()` left in `business`/`main` code. A stub is
invisible once the real module lands and the story passes against it; this
check reports the stub that should have been deleted. Test code may stub
freely.

### 23-fmt
`cargo fmt --all -- --check` finds nothing to change in the workspace at the
repository root. The formatter is the project's own: the check runs `cargo
fmt` from the repository, so the toolchain that builds is the one that
formats, and no `rustfmt.toml` is assumed. A tree with no `Cargo.toml` at its
root owes nothing. A formatter that cannot run — a missing component, a
manifest it cannot read — is an ERROR of its own rather than a silent pass.

## The reports (not checks)

`make size`, `make coverage` and `make perf` print and never fail. `make
perf-check`, `make size-check` and `make coverage-check` are the gated forms;
a ceiling absent from `config/ci.toml` (`[size] max-lines`/`max-large`,
`[coverage] min-percent`) means that gate has nothing to fail on. `ci/run-perf.sh --estimates-only`
skips the bench run and reads the estimates already in `target/criterion`, for
a lint-time check that wants the last measurement rather than a new one.

A `[perf.<name>]` budget's `metric` (`mean` by default, or `p99`) names what
the number is; the reader is `estimates.json`'s `mean.point_estimate` either
way, because a `harness = false` bench writes its own estimate into that same
field. The `policy` check reports a `metric` other than those two, a budget
with neither `max` nor `min`, one whose `min` is above its `max`, and a
`[size] skip` pattern that does not compile. `make release-check` fails when the
tag and the declared crate version disagree. These are gates and reports about
the whole workspace, not per-file findings, so they live outside `checks/`.

The `downloads.yml` workflow is a report on a schedule rather than a make
target. It asks crates.io for each published crate's daily counts, sums the
last seven days the registry reports, and mails one table beside the
registry's own ninety-day and all-time numbers. The daily endpoint returns
version counts and an `extra_downloads` list; both are summed, because
leaving the second out makes the week disagree with the registry's own
`recent_downloads`.

A 404 means the crate is not published yet. That is a state, so the job
stays green and the summary names the crate without claiming a count. A
timeout, a 5xx or a rate-limit answer is a failure: turning that into
"not published" would hide a broken probe behind a green run. Mail is
configured through `SMTP_HOST`, `SMTP_PORT` (465 for implicit TLS,
otherwise STARTTLS), `SMTP_USER`, `SMTP_PASS` and `NOTIFY_EMAIL`. Missing
mail secrets are a choice, not an error; an SMTP outage is logged by the
mail step's `continue-on-error` and does not fail the run. The crate list
comes from `main-crate`, or from every workspace member when that config
key is empty.

The `crates-status` action asks the same registry the same question without
mailing anybody. It writes outputs instead: `exists` is true when at least
one probed crate is published, `all_published` is true only when every one
is, and `published` and `unpublished` are comma-separated names. `focus` is
the main crate when it is published and otherwise the first published crate;
`page`, `version`, `recent` and `all_time` describe that crate, and `report`
and `text` describe the probe as a whole. A 404 is still a green state and a
failed request is still a red job. The action takes an optional explicit
`crates` input, so a caller can ask about a fixed set without touching the
project config. No workflow in the suite calls it yet; it is the shared
probe that a publish-notification workflow can build on.

## Decision records

`docs/decisions/NNNN-*.md` are issued and indexed by `ci/adr.sh`: `new [-s N]
"Title"` takes the next number from `.adr-sequence.lock` and writes the Nygard
skeleton `20-adr-format` checks, `list` (the default) rebuilds `decisions.md`
from the records. `superseded/` holds records that no longer apply and their
numbers are never handed out again. The script only needs a git repository to
find its root and works the same in every project that pulls the suite.

## Adding a check

Drop `checks/NN-name.sh` into the suite (a project that wants a private check
puts it in `config/targets.mk` wiring instead, since `ci/` is replaced on a
pull). Answer `--meta`, emit TSV records, exit 0. The table regenerates; there
is nothing to register by hand.