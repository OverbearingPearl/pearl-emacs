# pearl-emacs

The keys a person writing prose reaches for without looking, as a state
machine.

It is not the whole of Emacs and does not pretend to be: motions, kills, the
mark, and one undo. What it is, is complete about the difference between an
editor and a text field: `C-k` kills into a ring the same editor puts back
with `C-y`, and `M-y` walks back to the kill before that one. `C-M-w` makes
the next kill join the one before it. `C-Space`
plants a mark the next kill takes and keeps older marks in a ring;
`C-u C-Space` walks back through them, leaving a mark at the place it left.
A run of self-inserted characters is one undo step, and each other command
is one too; `C-g` or `Esc` cancels a half-typed chord before it reaches the
host.

`C-/` walks the undo
stack the buffer keeps with `M-_` to put back what an undo took away,
`C-x (` records a keyboard macro that `C-x E` plays back, and `C-x e` hands
the draft to the host's editor, `C-x z` does the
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

`C-M-s` and `C-M-r` open the same search with the lite pattern
dialect already on, and `C-M-%` does the same for query-replace.

A plain terminal spends `C-s` and `C-r` on XOFF and XON before the editor sees
them, so an enhanced keyboard is needed for search; `unreachable()` says so in
words a host can print.

Three keys of emacs's own live here and not in `pearl-text`: `M-u`,
`M-l` and `M-c` turn a word's case over and step past it, or, when a mark
is set, change the case of the whole region and consume it. `M-t` trades a
word with the next one, `M-^` joins the line above onto this one, and
`M-a`/`M-e` move to the start and the end of the sentence the caret sits in,
a count crossing that many sentences. `M-k` kills from the caret to the same
end `M-e` would reach, even with a count. A stop is `.`, `!` or `?` followed by
a blank or the end of the draft, so a decimal point does not end a sentence.
`M-{`/`M-}` move to the first line of the previous and next paragraph, their
blank runs skipped, and a count crosses that many. `M-\` takes the spaces and
tabs around the caret away, `M-SPC` leaves one blank in their place; neither
touches a line break.

`M-m` moves to the first nonblank on the line. `C-M-f` and `C-M-b` move
forward and back over words, double-quoted strings and balanced lists. They
keep a planted mark. `C-M-SPC` leaves the caret still and extends the mark
forward by expression. `C-M-k` kills the same stretch `C-M-f` would cross;
`M-2 C-M-k` takes two expressions in one undo step. `M-z` reads a character
and kills through it, so `M-2 M-z ,` takes through the second comma. A
missing target leaves the draft alone.

`C-x h` marks the whole draft; `M-@` marks one word or several with a count.
Another `M-@` extends that selection; another command ends the run. `M-h`
marks the caret's paragraph. `C-M-@` marks the balanced pair
under the caret, falling back to a word where there is no pair. `C-x C-x`
trades the two ends of a mark and `C-x C-t` trades this line with the one
above; the letter after `C-x` needs no second Ctrl. `C-x u` walks the same
undo stack as `C-/`. `C-x r` reads the mark and the caret as a rectangle:
`d` deletes its columns, `k` kills them into the ring, and `t` asks for a
string and writes it on every row. `C-x r y` puts the last killed rectangle
back, one row per line from the caret's column; a kill stored the rows with
breaks between them, so what comes back is the same shape, and lines past
the end of the draft are left alone.

A chord is the editor's state, not the key table's: `C-x`, `C-x r`, `M-z`
and `M-g` wait for a finishing key, and a host reads `pending()` to show it.
A two-key verb cannot be rebound one half at a time.

`M-w` copies the region and `C-w` cuts it. `C-c` and `C-v` also copy and
paste. Where the terminal distinguishes Shift, `C-S-c`, `C-S-x` and `C-S-v`
copy, cut and paste. Plain `C-x` stays a prefix even with a selection. A host
can bind it to `Command::KillSelection` instead, giving up the prefix.

A confirmed search keeps its matches highlighted; `M-g h` turns the
highlight off and on. `M--` also makes `M-k` kill the previous sentence, and
`M-r` / `M-c` work in the `M-%` search half as well as in `C-s` / `C-r`.

`M--` makes the numeric argument negative, turning motions and word kills
around. In a live search `M-r` toggles the lite pattern dialect and `M-c`
folds case. `C-x C-o` collapses the blank lines around the caret, keeping one when the
caret stands on a blank line.

`C-x r m{a-z}` sets a bookmark and `C-x r b{a-z}` jumps to it; `C-x r SPC{a-z}`
stores a point register and `C-x r j{a-z}` returns to it.

`C-M-u` and `C-M-d` move out of and into a list, and `C-M-t`
trades the expressions around the caret. `C-x r` also takes `o` (open a
rectangle with blanks), `N` (number its rows) and `s`/`i` (copy the region
to, or insert, a character register). In `M-%` and `C-M-%`, `\1`..`\9` in
the replacement expand to capture groups and `\&` is the whole match.

The host owns the system clipboard. It can export `killed()` after a copy or
kill and call `feed_words()` with new clipboard text before a yank. `C-y`
replaces the marked region, and `M-y` replaces just that yank in one edit.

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
  and [pearl-ui](https://crates.io/crates/pearl-ui) in
  [pearl-agent](https://crates.io/crates/pearl-agent).

See [the family map](https://github.com/OverbearingPearl/pearl-agent#the-family) for the whole set.
