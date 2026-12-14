# pearl-emacs

The keys a person writing prose reaches for without looking, as a state
machine.

It is not the whole of Emacs and does not pretend to be: motions, kills, the
mark, and one undo. What it is, is complete about the difference between an
editor and a text field: `C-k` kills into a ring the same editor puts back
with `C-y`, and `M-y` walks back to the kill before that one. `C-Space`
plants a mark the next kill takes and keeps older marks in a ring;
`C-u C-Space` walks back through them, leaving a mark at the place it left.
`C-/` walks the undo
stack the buffer keeps with `M-_` to put back what an undo took away,
`C-x (` records a keyboard macro that `C-x e` plays back, `C-x z` does the
last command that wrote to the buffer again, and `C-u` takes a number that
repeats the next command -- `C-u 3 C-d` deletes three characters,
`C-u C-f` moves four forward. A number before `C-x z` replaces the one the
command was first given.

The buffer it edits is `pearl-text`'s; the terminal that shows it belongs to
whoever drives this crate.

`C-s` and `C-r` open an incremental search. Letters grow the query and move
the caret to each match, `C-w` adds the word after the current match, a
second `C-s` or `C-r` walks on, `Enter` keeps the match and `C-g` returns to
where the search began. Inside a live search `M-p` and `M-n` walk the queries
that were confirmed with `Enter`, newest first, so an earlier search need not
be typed again; a recalled query keeps the current direction. A query is
literal by default. Starting it with `\v` switches to `pearl-text`'s shared
lite pattern dialect; the prefix stays in the drawn prompt, and `M-%` uses
the same switch. A query never writes to the buffer. A host reads `query()`
to draw the prompt: the editor owns the query, the host owns the screen.

`M-%` asks for the same two halves, with `/` between them, and then walks the
matches: `y` writes one and moves on, `n` leaves it, `!` writes all the rest,
`q` stops. `C-g` and `Esc` call the whole substitution off and bring the hand
back to where it began. The replacement lives in `Query` beside the search,
so a host reads `text()` and `replacement()` and draws both without guessing
at a separator.

A plain terminal spends `C-s` and `C-r` on XOFF and XON before the editor sees
them, so an enhanced keyboard is needed for search; `unreachable()` says so in
words a host can print.

Three keys of emacs's own live here and not in `pearl-text`: `M-u`,
`M-l` and `M-c` turn a word's case over and step past it, or, when a mark
is set, change the case of the whole region and consume it. `M-t` trades a
word with the next one, `M-^` joins the line above onto this one, and
`M-a`/`M-e` move to the start and the end of the sentence the caret sits in,
a count crossing that many sentences. A stop is `.`, `!` or `?` followed by
a blank or the end of the draft, so a decimal point does not end a sentence.
`M-{`/`M-}` move to the first line of the previous and next paragraph, their
blank runs skipped, and a count crosses that many. `M-\` takes the spaces and
tabs around the caret away, `M-SPC` leaves one blank in their place; neither
touches a line break.
`C-x h` marks the whole draft; `M-@` marks the word at the caret and `M-h`
the caret's paragraph. A second `M-@` takes one more word without moving the
mark, and any other key starts a fresh run. `C-M-@` marks the balanced pair
under the caret, falling back to a word where there is no pair. `C-x C-x`
trades the two ends of a mark and `C-x C-t` trades this line with the one
above; the letter after `C-x` needs no second Ctrl. `C-x u` walks the same
undo stack as `C-/`. `C-x r` reads the mark and the caret as a rectangle:
`d` deletes its columns, `k` kills them into the ring, and `t` asks for a
string and writes it on every row. `C-x r y` puts the last killed rectangle
back, one row per line from the caret's column; a kill stored the rows with
breaks between them, so what comes back is the same shape, and lines past
the end of the draft are left alone.

A chord is the editor's state, not the key table's: `C-x`, `C-x r` and `M-g`
wait for a finishing key, and a host reads `pending()` to say so on screen.
A two-key verb cannot be rebound one half at a time.

## Versions

`0.1.0` is the first release, and the shape is meant to hold. A `0.1.x`
release adds; it does not change what is already here.

`Command` is the vocabulary, and it grows every time an editor learns a
verb; it is `#[non_exhaustive]`, so a host writes one `_` arm once and a
new verb arrives without a new release of the host.

A change that cannot be an addition is `0.2.0`, and its notes say the one line
a host edits.

## Building

```
make lint     # the check suite in ci/
make test     # the stories in crates/*/tests/
```

The suite arrives as a subtree in `ci/` and is shared with the other crates of
this family; `config/ci.toml` is this repository's own.

## In the family

- **Built on:** [pearl-text](https://crates.io/crates/pearl-text) -- the buffer
  and the key vocabulary live there.
- **Used by:** [pearl-keys-playground](https://crates.io/crates/pearl-keys-playground)
  and the editor surface in [pearl-agent](https://crates.io/crates/pearl-agent).

See [the family map](https://github.com/OverbearingPearl/pearl-agent#the-family) for the whole set.
