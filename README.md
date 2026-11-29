# pearl-emacs

The keys a person writing prose reaches for without looking, as a state
machine.

It is not the whole of Emacs and does not pretend to be: motions, kills, the
mark, and one undo. What it is, is complete about the difference between an
editor and a text field: `C-k` kills into a ring the same editor puts back
with `C-y`, `C-Space` plants a mark the next kill takes, and `C-/` walks the
undo stack the buffer keeps.

The buffer it edits is `pearl-text`'s; the terminal that shows it belongs to
whoever drives this crate.

## Building

```
make lint     # the check suite in ci/
make test     # the stories in crates/*/tests/
```

The suite arrives as a subtree in `ci/` and is shared with the other crates of
this family; `config/ci.toml` is this repository's own.
