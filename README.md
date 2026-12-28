# pearl-emacs

Emacs's text-editing keys as a state machine, over `pearl-text`'s buffer.

Motions, kills, the mark and one undo live here; terminals and event loops
belong to the host. `C-k` kills into a ring that `C-y` puts back, `M-y` walks
back through kills, and `C-x (` / `C-x E` record and play a macro, and `C-x e` opens the system editor.

```sh
make lint     # the check suite in ci/
make test     # the stories in crates/*/tests/
```

`ci/` is a subtree of `ci-rust`, shared with the rest of the family.
`config/ci.toml` is this repository's own policy.

## Details

| Document | What it holds |
|----------|---------------|
| [docs/keys.md](docs/keys.md) | Motions, kills, marks, search, substitution, rectangles, macros |
| [docs/versions.md](docs/versions.md) | What a `0.1.x` release promises |

A plain terminal spends `C-s` and `C-r` on flow control; `unreachable()` says in
words what the live terminal cannot do.

## In the family

- **Built on:** [pearl-text](https://github.com/OverbearingPearl/pearl-text) —
  the buffer and key vocabulary live there.
- **Used by:** [pearl-input](https://github.com/OverbearingPearl/pearl-tui),
  [pearl-ui](https://github.com/OverbearingPearl/pearl-agent),
  [pearl-keys-playground](https://github.com/OverbearingPearl/pearl-keys-playground)
  and the editor surface in [pearl-agent](https://github.com/OverbearingPearl/pearl-agent).

See [the family map](https://github.com/OverbearingPearl/pearl-agent#the-family)
for the whole set.
