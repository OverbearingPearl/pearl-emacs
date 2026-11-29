# Instructions for pi

This repository holds one crate of the family PEARL is written from, kept
here so it can be used, versioned and released on its own. It is not the
product: there is no queue, no renderer and no runner here.

## What a change owes

A capability is a story in `crates/<name>/tests/`, named
`given_<state>_when_<action>_then_<outcome>`. It starts where the person is,
its `when` is exactly one action, and it ends in what that person observes.
`pearl-gwt`'s `gwt!` writes such a story out of its clauses.

`make lint` and `make test` are the bar, and a story is written before the
code it describes.

## The suite is shared

`ci/` is a subtree of `ci-rust`, the same suite the rest of the family runs.
A change to it is made there and pulled in with `git subtree pull`; it is
never edited here. `config/ci.toml` is this repository's own: the layers,
the banned constructs, the budgets.

## Commits

`.pi/ai-git-commit.json` binds from the first message-shaped thing written:
uEmacs style, capitalised imperative subject with no prefix, and a body that
says why.

## Decisions

A choice that departs from the ecosystem, reverses an earlier decision, or
that a competent engineer would make the other way is recorded in PEARL's
`docs/decisions/` next door, because it is a decision about the family and
not about this crate alone.
