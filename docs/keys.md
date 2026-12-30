# The keys

The keys a person writing prose reaches for without looking, as a state
machine.

It is not the whole of Emacs and does not pretend to be: motions, kills, the
mark, and one undo. What it is, is complete about the difference between an
editor and a text field: `C-k` kills into a ring the same editor puts back with
`C-y`, and `M-y` walks back to the kill before that one. `C-M-w` makes the next
kill join the one before it. `C-Space` plants a mark
the next kill takes and keeps older marks in a ring; `C-u C-Space` walks back
through them. A run of self-inserted characters is one undo step, and each
other command is one too; `C-g` or `Esc` cancels a half-typed chord before it
reaches the host. `C-/` walks the undo stack with `C-M-_` (GNU emacs's `undo-redo`), `C-x (` records a keyboard
macro that `C-x e` plays back, `C-x z` repeats the last command that wrote to
the buffer, and `C-u` takes a number that repeats the next command — `C-u 3 C-d`
deletes three characters, `C-u C-f` moves four forward. `C-x g` is the editor's
own addition, on a chord emacs never gave a meaning to: it hands the draft to
the person's own editor, returning `Outcome::Host(Command::ExternalEditor)`. `M-<` and `M->` are the
exception: the number is a fraction of the draft instead, so `C-u M->` stops
six tenths in and `C-u 1 M->` at nine tenths.

The buffer it edits is `pearl-text`'s; the terminal that shows it belongs to
whoever drives this crate. `C-l` is the one key that reaches past the buffer:
it returns `Outcome::Host(Command::Recenter)` without moving the caret, leaving
the host to put that row in the middle of the view, then at the top, then at
the bottom on repeated presses. An editor with no screen cannot do this alone.

`C-s` and `C-r` open an incremental search. Letters grow the query and move the
caret to each match, `C-w` adds the word after the current match, a second
`C-s` or `C-r` walks on, `Enter` keeps the match and `C-g` returns to where the
search began. Inside a live search `M-p` and `M-n` walk confirmed queries, newest
first. A query never writes to the buffer; the host reads `query()` to draw the
prompt. A leading `\v` opts into `pearl-text`'s lite pattern dialect.

`M-%` asks for the same two halves with `/` between them, then walks matches:
`y` writes one, `n` leaves it, `!` writes all the rest, `q` stops. `C-g` and
`Esc` call the substitution off and bring the hand back. The replacement lives
in `Query` beside the search, so a host reads `text()` and `replacement()`.

`C-M-s` and `C-M-r` open the same search with the lite pattern
dialect already on, and `C-M-%` does the same for query-replace.

A plain terminal spends `C-s` and `C-r` on XOFF and XON before the editor sees
them, so an enhanced keyboard is needed for search; `unreachable()` says so in
words a host can print.

Three keys of emacs's own live here and not in `pearl-text`: `M-u`, `M-l` and
`M-c` turn a word's case over. `M-t` trades a word with the next one, `M-^` joins
the line above, and `M-a`/`M-e` move to the start and end of the sentence, a
count crossing that many. `M-k` kills through the same end as `M-e`.
`M-{`/`M-}` move by paragraph, `M-\` takes the spaces
around the caret, and `M-SPC` leaves one blank.

`M-m` moves to the first nonblank on the line. `C-M-f` and `C-M-b` move
forward and back over words, double-quoted strings and balanced lists. They
keep a planted mark. `C-M-SPC` leaves the caret still and extends the mark
forward by expression. `C-M-k` kills the same stretch `C-M-f` would cross;
`M-2 C-M-k` takes two expressions in one undo step. `M-z` reads a character
and kills through it, so `M-2 M-z ,` takes through the second comma. A
missing target leaves the draft alone.

`C-x h` marks the whole draft; `M-@` marks one word or several with a count.
Another `M-@` extends that selection; another command ends the run. `M-h`
marks the caret's paragraph. `C-M-@` marks the
balanced pair under the caret (or the word when there is no pair), and a plain
terminal cannot carry it because `C-@` folds into NUL. `C-x C-x` trades mark
ends; `C-x C-t` trades this line with the one above (the first with the second on the first line). `C-x u` is another door to
undo, taking a count the way `C-/` does. `C-x r` reads a rectangle: `d` deletes
its columns, `k` kills them, `t` writes a string on every row, and `y` puts the
last killed rectangle back.

The letter after `C-x` needs no second Ctrl, though holding one still works:
`C-x x` and `C-x C-x` are the same command, as are `C-x t` and `C-x C-t`.

Sequences are the editor's own state, not the key table's: `C-x`, `C-x r`,
`M-z` and `M-g` wait for a finishing key, and a host reads `pending()` to show
that a chord is half done. A two-key verb cannot be rebound one half at a time.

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
