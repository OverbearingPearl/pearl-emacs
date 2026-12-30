.PHONY: lint test perf perf-check size size-check coverage coverage-check dist release-check hooks help

# Targets this project adds, and the ones that should run with `make lint'.
# They live outside this file so that bootstrap can replace the file without
# taking them: `lint: contracts' in targets.mk is enough to wire one in, and
# `help-extra' adds its line to the help output.
-include config/targets.mk

help:
	@echo "make lint              run the check suite"
	@echo "make test              run the cargo test suite"
	@echo "make perf              measure the hot paths and print the table"
	@echo "make perf-check        the same measurement, failing on a budget"
	@echo "make size              what each module costs and repeats"
	@echo "make size-check        the same report, failing on a [size] ceiling"
	@echo "make coverage          what the tests reach, as a report"
	@echo "make coverage-check    the same report, failing under [coverage] min-percent"
	@echo "make hooks             install the commit-msg, pre-commit and pre-push hooks"
	@echo "make dist              build release artifacts from HEAD"
	@echo "make release-check     verify the git tag matches the crate version"
	@$(if $(HELP_EXTRA),$(MAKE) --no-print-directory $(HELP_EXTRA))

# Git sets GIT_DIR and GIT_WORK_TREE for hooks. A test or a check that builds a
# throwaway repository must not inherit either: `git -C elsewhere` still
# writes into the hook's repository when GIT_DIR is exported. The checks only
# need the working tree, which they discover on their own.
lint:
	@env -u GIT_DIR -u GIT_WORK_TREE ci/run-checks.sh

test:
	@env -u GIT_DIR -u GIT_WORK_TREE ci/run-tests.sh

hooks:
	@ci/install-hooks.sh

perf:
	@ci/run-perf.sh --report

# The strict form, and the one the nightly run calls. A budget that is over is
# worth a mail, not a red mark on a shared runner, which is why `make perf'
# above prints the same table and never fails.
perf-check:
	@ci/run-perf.sh

# A report, like size: instrumentation changes what the code does, so a run
# here can be red for a reason that is not a fault. `make test' owns
# correctness.
coverage:
	@ci/run-coverage.sh

# The gated form: it only fails when config/ci.toml sets [coverage]
# min-percent, and reports otherwise.
coverage-check:
	@ci/run-coverage.sh --check

# A number, not a fault: this prints and never fails, and the directories and
# the run length come from the [size] table of config/ci.toml when a project
# sets one.
size:
	@ci/run-size.sh

# The gated form, like perf-check: it only fails when config/ci.toml names a
# ceiling ([size] max-lines or max-large), and reports otherwise.
size-check:
	@ci/run-size.sh --check

dist:
	@ci/build-dist.sh

release-check:
	@ci/check-version-tag.sh