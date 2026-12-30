# ci-rust

A check suite for Rust workspaces, shared between projects as a git subtree.
It is the Rust sibling of [ci-elisp](https://github.com/OverbearingPearl/ci-elisp):
the same ownership model, the same generated check table, the same
report-versus-gate contract. What changes is
the tooling underneath — `cargo`, `clippy`, `rustfmt`, `cargo-deny`,
`cargo-audit`, `cargo-llvm-cov`, criterion — and a small Rust helper,
`ci-tools`, that does the parsing the shell should not.

## The one idea

A project does not fork this suite. It pulls it into `ci/` as a subtree and
runs `ci/bootstrap.sh` once. After that:

- **`ci/` is shared.** A `git subtree pull` replaces it wholesale. Nothing of
  the project's lives in it.
- **Everything bootstrap writes is the project's.** The `Makefile`,
  `config/ci.toml`, `.gitignore`, `.github/` and the
  hook config are written once and never overwritten by a pull. `--force`
  replaces only the hook config and `.github/`, and refuses to touch a file
  with uncommitted changes.

So a project keeps its own targets in `config/targets.mk` (which the template
`Makefile` includes) and its own policy in `config/ci.toml` (deep-merged over
`ci/config.toml`). The mechanical message shape is checked by
`ci/check-commit-message.sh`, and the prose prompt is fixed in
`ci/commit-message-prompt.md`.
A pull can bring new checks and new templates; it cannot take any of that away.

## Quick start

```sh
git subtree add --prefix=ci https://github.com/OverbearingPearl/ci-rust.git main --squash
ci/bootstrap.sh
$EDITOR config/ci.toml      # optional; nothing has to be set
make lint
```

To take a later version:

```sh
git subtree pull --prefix=ci https://github.com/OverbearingPearl/ci-rust.git main --squash
ci/bootstrap.sh             # reports template drift; replaces nothing it owns
```

## The targets

| target | what it does | gate? |
| --- | --- | --- |
| `make lint` | run every check over the files its class admits | yes |
| `make test` | `cargo test` (or `cargo nextest`) across the workspace | yes |
| `make perf` | run criterion benches, print the timing table (`--estimates-only` reads the last run) | no |
| `make perf-check` | the same measurement, failing on a `[perf]` budget | yes (nightly) |
| `make size` | significant lines, large modules, copy-paste runs | no |
| `make size-check` | the same report, failing on a `[size]` ceiling | yes (when set) |
| `make coverage` | `cargo llvm-cov` summary | no |
| `make coverage-check` | the same report, failing under `[coverage]` min-percent | yes (when set) |
| `make dist` | build release binaries / package crates into `dist/` | no |
| `make release-check` | the git tag must match the declared crate version | yes |
| `make hooks` | install the commit-msg, pre-commit and pre-push hooks | — |

`commit-msg`, `lint` and `test` are the gates a commit and a push must pass.
`perf-check` is the strict form, run nightly where a stray red mark costs
nobody a merge. The hook scripts check for `pre-commit` on every run, so
installing it after bootstrap is enough.

### What stays in the project

The suite is the mechanism; the facts about a project are the project's, and
`bootstrap.sh` writes them once and never again. That boundary is real:

- **`config/ci.toml`** carries the crate prefix, the layer table, banned
  patterns, and which directories size and coverage measure. A crate name or a
  dependency arrow is not something a shared suite can know, and
  `17-project-neutral` exists to keep such facts out of `ci/`.
- **`config/targets.mk`** holds targets of your own; the `Makefile` is
  replaced by a pull, so nothing of yours belongs in it.

Everything that is a mechanism belongs in the suite instead: the workflow
shape, the test matrix, the release job, the hooks. If a project finds itself
editing a file under `ci/`, that is a sign the mechanism is missing something
-- send it upstream and pull it back with `git subtree pull`, rather than
carrying a fork that the next pull has to merge.

### One platform, many jobs

A suite of shell stories can take twenty minutes on Windows and two on Linux,
because starting a process there costs seconds rather than milliseconds. The
workflow therefore runs Windows as a job per workspace member: `test-shards.sh`
reads the members out of `cargo metadata` and prints the matrix, so a crate
added tomorrow is a shard tomorrow with nothing edited by hand.
`CI_TEST_SHARD_SIZE` groups that many members into one job when a workspace of
small crates would pay more in cold builds than it gains in parallelism.

A job per member still runs that member's stories one after another, and a
member like the product suite can hold twenty minutes of them with four cores
idle. The Windows job therefore also hands `cargo-nextest` to `make test`
(`run-tests.sh` already prefers it when present), which runs the stories beside
each other and gives each a deadline: a story that never returns is named and
failed instead of holding the job until the platform is killed. One member is
still one job, because nextest spends the cores better than another cold build
does.

A shard names its packages in `CI_TEST_PACKAGES`; empty means the whole
workspace, which is what `make test` does on a developer's machine. A member
with no stories of its own -- a proc-macro crate, whose stories are the ones in
the crates that use it -- leaves its shard empty, and an emptied shard is the
answer rather than a failure, so the nextest path passes it. The plain
`cargo test` path also passes `--no-fail-fast`: on a slow platform a run that
stops at the first red suite hides the rest, and every hidden failure costs
another whole run to discover.
`size` and `coverage` are reports: a number is information, not a verdict, and
an empty report is a failure of the tool, not of the code. A project that wants
a ceiling sets `[size] max-lines` / `max-large` or `[coverage] min-percent` and
runs the `-check` form, which is a gate only when a ceiling is named.

`msrv` is the one job that installs an older compiler: it reads the floor out
of the suite's `config.toml` through `config-export.sh`, installs that
`rustc`, and runs `cargo check --workspace --all-targets --locked`. The
`msrv` check only reads the declaration in the manifest, so unless some job
compiles with it, `rust-version` is a claim nothing tests: it goes stale the
first time a dependency raises its own floor, and nothing says so. `--locked`
is what keeps the job honest -- it builds the versions a release is built
from, so a raised floor is reported instead of being re-resolved down to
something older that still compiles.

## Crate status

The suite also provides a `crates-status` composite action. It asks crates.io
which of the project's crates are published and exposes the answer as outputs:
`exists` for at least one, `all_published` for every one, plus the published
and unpublished names, a one-line `report`, and the focus crate's page,
version and counts. The crate list follows the same rule as the download
report: explicit input, then `main-crate`, then every workspace member.

A 404 is a state and stays green. A failed lookup fails the job, because a
broken probe must not look like an unpublished crate. No workflow in the
suite consumes the action yet; it is the shared probe for publish
notifications and any other stage that needs to know what the registry has.

## Weekly download mail

The suite also writes a `Downloads` workflow. Once a week it asks crates.io
for the download counts of this workspace's crates and mails one table:
the last seven days the registry reports, the last ninety days and all
time. The crate list comes from `main-crate` when the config names one,
otherwise from every workspace member, so a workspace of small libraries
needs no config edit. A crate the registry does not have is named as
unpublished and is not counted; a failed lookup is a red job, because a
broken probe must not look like an unpublished crate.

`SMTP_HOST`, `SMTP_PORT`, `SMTP_USER`, `SMTP_PASS` and `NOTIFY_EMAIL` are
optional. With no host or recipient the job still runs and says in the
step summary why no mail was sent. Like every other workflow, this one is
written by `bootstrap.sh` into `.github/`; a project's own jobs belong
there too, because `--force` replaces that directory as a whole.

## The checks

There is no committed list. The table is generated from the files in
`checks/`, sorted by name:

```sh
ci/run-checks.sh --list        # the check table and the class profiles
ci/run-checks.sh --files       # discovered files, by class
ci/run-checks.sh --explain crates/app-core/src/lib.rs
```

Each check is an executable that answers `--meta` (name, scope, classes,
description) and, when run, emits TSV finding records. The orchestrator
collects them, prints `file:line: [check] message`, and gates on the ERROR
count. WARN records never fail a run. Under GitHub Actions the same records
become workflow annotations.

Three checks shell out to cargo and translate its JSON diagnostics
(`rustdoc`, `cargo-lint`, `build`), and a fourth asks rustfmt whether the tree
is what it would write (`fmt`); the other twenty read Rust, TOML and Markdown
through `ci-tools` — blank lines, header comments, comment width, banned
constructs, crate metadata, module and crate naming, dependency direction,
MSRV, edition, text hygiene, policy self-consistency, project neutrality, doc
links, ADR shape, layer order, and orphaned stubs.

## Classes and layers

A file's **class** says what it is — `main`, `business`, `test`, `tooling`,
`vendor` — decided by where it lives. A class's **profile** says what rules
reach it and what classes a crate of it may depend on. `vendor` is exempt
from style and may depend only on `vendor`; that one rule still reaches it.

A project with an architecture declares **layers** in `config/ci.toml`,
bottom-up. A crate may depend on its own layer and the ones before it. Every
business crate must appear in some layer or `layer-order` reports it — an
undeclared crate is one nobody placed on purpose.

## Configuration

`ci/config.toml` is the generic default; `config/ci.toml` is the project's
override, deep-merged on top. Keys: `msrv`, `edition`, `src-dir`, `test-dir`,
`tooling-dir`, `vendor-dir`, `comment-width`, `crate-prefix`, `main-crate`,
`[layers]`, `[profiles.*]`, `[[banned]]`, `[size]`, `[coverage]`, `[perf.*]`.
See `templates/ci.toml` for a commented starting point and `MANUAL.md` for
what each check wants.

Two merge rules are worth knowing. A `skip` list in `[size]` extends the
suite's own list rather than replacing it, so a project adds a filter without
losing the suite's block-comment patterns; every other list is replaced whole.
`[[banned]]` carries a `dbg!` pattern by default -- a consumer that writes its
own `[[banned]]` table replaces that one, and should repeat it to keep it.
`[size]` also takes `max-lines` and `max-large`, and `[coverage]` a
`min-percent`; each is a ceiling for the `-check` target and absent by default.
`[perf.<name>]` takes `max`, `min` and a `metric` (`mean`, the default, or
`p99` for a `harness = false` bench that writes its own estimate); `make
perf-check` reads the field either way and the key says what the ceiling caps.

## Commit messages

Two halves. The shape is mechanical and checked by `check-commit-message.sh`:
a capital imperative subject, no `feat:`-style prefix, no trailing period, 60
columns soft and 80 hard, body lines within 80, no forbidden line-openers, no
emoji. The prose prompt is `commit-message-prompt.md`, kept verbatim in Linus
Torvalds' uEmacs style: narrative, first person where natural, explain the why
and the trade-offs, no marketing words, no AI attribution.

The prompt is deliberately a little stricter than the hook. It asks for a
72-column body wrap where the hook fails past 80, and for rules a script
cannot judge -- one logical change per commit, no prefix of any kind, no
marketing words. The hook only refuses what it can see for certain.

## Layout

```
.github/workflows/       this repository's own gate, not a template
bootstrap.sh            write the project-owned files, once
run-checks.sh           the lint orchestrator and the generated table
run-tests.sh            the test gate
test-shards.sh          the per-member test matrix for a slow platform
run-perf.sh             criterion budgets (report and gate)
run-coverage.sh         coverage report (--check gates on [coverage] min-percent)
run-size.sh             size report (--check gates on [size] ceilings)
adr.sh                  issue and index docs/decisions records
build-dist.sh           release artifacts
check-version-tag.sh    tag agrees with the crate version
check-commit-message.sh the mechanical commit rules
commit-message-prompt.md the default commit-message prose prompt
config-export.sh        resolved config as CI_* variables
deps.sh                 install the external cargo tools, build ci-tools
config.toml             generic default policy
lib/                    shell glue: util, project, report, registry, cargo
checks/                 the 24 checks, discovered by filename
tools/                  ci-tools, the Rust parsing helper
templates/              what bootstrap writes: Makefile, ci.toml, gitignore,
                        gitattributes, github/
MANUAL.md               what each check wants, and how to satisfy it
```

## License

MIT. See `LICENSE`.
