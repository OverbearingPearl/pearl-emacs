//! The default key table and the host-facing descriptions of it.

use pearl_text::{Code, Command, Encoding, Key, KeyMap, Unreachable};

/// Emacs's default table.
pub fn map() -> KeyMap {
    let mut map = KeyMap::new();
    for (key, command) in [
        (Key::new(Code::Backspace), Command::Backspace),
        (Key::new(Code::Delete), Command::Delete),
        (Key::new(Code::Left), Command::Left),
        (Key::new(Code::Right), Command::Right),
        (Key::new(Code::Up), Command::Up),
        (Key::new(Code::Down), Command::Down),
        (Key::new(Code::Home), Command::LineStart),
        (Key::new(Code::End), Command::LineEnd),
        (Key::ch('a').ctrl(), Command::LineStart),
        (Key::ch('e').ctrl(), Command::LineEnd),
        (Key::ch('b').ctrl(), Command::Left),
        (Key::ch('f').ctrl(), Command::Right),
        (Key::ch('p').ctrl(), Command::Up),
        (Key::ch('n').ctrl(), Command::Down),
        (Key::ch('b').alt(), Command::WordLeft),
        (Key::ch('f').alt(), Command::WordRight),
        (Key::ch('d').ctrl(), Command::Delete),
        (Key::ch('k').ctrl(), Command::KillToLineEnd),
        (Key::ch('w').ctrl(), Command::KillSelection),
        (Key::ch('w').alt(), Command::CopySelection),
        (Key::ch('c').ctrl(), Command::CopySelection),
        (Key::ch('v').ctrl(), Command::Yank),
        (Key::ch('c').ctrl().shift(), Command::CopySelection),
        (Key::ch('x').ctrl().shift(), Command::KillSelection),
        (Key::ch('v').ctrl().shift(), Command::Yank),
        (Key::ch('y').ctrl(), Command::Yank),
        (Key::ch('y').alt(), Command::YankPop),
        (Key::ch('d').alt(), Command::KillWordForward),
        (Key::new(Code::Backspace).alt(), Command::KillWordBackward),
        (Key::ch('t').ctrl(), Command::Transpose),
        (Key::ch('o').ctrl(), Command::OpenLine),
        (Key::ch('<').alt(), Command::Start),
        (Key::ch('>').alt(), Command::End),
        (Key::ch(' ').ctrl(), Command::Mark),
        (Key::ch('/').ctrl(), Command::Undo),
        (Key::ch('_').ctrl(), Command::Undo),
        (Key::ch('_').alt(), Command::Redo),
        (Key::ch('l').ctrl(), Command::Recenter),
        (Key::escape(), Command::Cancel),
        (Key::ch('g').ctrl(), Command::Cancel),
    ] {
        map = map.bind(key, command);
    }
    map
}

/// The bindings this editor's table carries that the terminal cannot deliver
/// as written, with the reason for each. A host prints its hints through this:
/// a chord the terminal folds into another key is not a key.
pub fn unreachable(encoding: Encoding) -> Vec<Unreachable> {
    let mut found = map().unreachable(encoding);
    if encoding == Encoding::Plain {
        // C-s and C-r are search, read before the key table, so they are not
        // bindings the table can report. A plain terminal still spends them
        // on XOFF and XON before the application ever sees the key.
        for (character, why) in [
            ('s', "C-s is XOFF, which stops terminal output"),
            ('r', "C-r is XON, which starts terminal output again"),
        ] {
            let key = Key::ch(character).ctrl();
            if !found.iter().any(|seen| seen.key == key) {
                found.push(Unreachable { key, why });
            }
        }
        for character in ['c', 'x', 'v'] {
            found.push(Unreachable {
                key: Key::ch(character).ctrl().shift(),
                why: "a plain terminal drops Shift from a control letter",
            });
        }
        // `C-M-@` needs both modifiers on @; a plain terminal folds C-@ to
        // NUL, the byte it already spends on C-Space, before Alt can count.
        let key = Key::ch('@').ctrl().alt();
        if !found.iter().any(|seen| seen.key == key) {
            found.push(Unreachable {
                key,
                why: "C-@ arrives as NUL, like C-Space",
            });
        }
    }
    found
}

/// The keys this editor answers, in the order a hand meets them. They are the
/// editor's own document: a host decides whether to print them, and where.
pub fn help() -> Vec<(&'static str, &'static str)> {
    vec![
        ("C-a|C-e", "the start and the end of the line"),
        (
            "C-f|C-b|C-n|C-p",
            "one character forward and back, one line down and up",
        ),
        ("M-m", "the first nonblank on this line"),
        ("C-M-f|C-M-b", "cross expressions forward or back"),
        ("C-M-SPC", "extend the mark forward by expression"),
        (
            "C-M-k",
            "kill one expression or as many as the count asks for",
        ),
        (
            "M-z",
            "kill through the next typed character, counting occurrences",
        ),
        ("M-f|M-b", "one word forward and back"),
        (
            "M-a|M-e",
            "the start and the end of the sentence, with a count to cross more",
        ),
        (
            "M-{|M-}",
            "the start of the previous and next paragraph, blank runs skipped",
        ),
        (
            "M-\\|M-SPC",
            "take the horizontal space around the caret, or leave one blank",
        ),
        (
            "M-q",
            "fold the caret's paragraph into lines that fit the host's width",
        ),
        (
            "M-u|M-l|M-c",
            "upper, lower, or capitalize the region when marked, else the word",
        ),
        (
            "M-k",
            "kill through the end of the sentence, or several with a count",
        ),
        ("M-t", "trade the word here with the next one"),
        ("M-^", "join the line above onto this one"),
        (
            "C-k|C-y",
            "kill to the end of the line, and put what was killed back",
        ),
        ("C-M-w", "make the next kill join the one before it"),
        ("M-y", "put back the kill before the one just put back"),
        ("C-w|M-w", "cut and copy the marked words"),
        ("C-c|C-S-x|C-v", "copy, cut or paste through the kill ring"),
        ("M-d|M-\u{232b}", "kill the next word and the word behind"),
        (
            "M-@|M-h",
            "mark the next word, or the caret's paragraph; another M-@ takes one more word",
        ),
        (
            "C-M-@",
            "mark the balanced pair under the caret, or the word when there is none",
        ),
        (
            "C-u|C-3",
            "a number: do the next command that many times, or at M-< and M-> go N/10 of the way in",
        ),
        (
            "C-l",
            "put the caret's row mid-screen, then at the top and the bottom; the host owns the view",
        ),
        ("C-0 C-k", "kill back to the start of the line"),
        ("C-d", "delete the character under the caret"),
        ("C-t", "swap the two characters at the caret"),
        ("C-o", "open a line above, the caret staying where it is"),
        (
            "M-<|M->",
            "the start and the end of the draft; C-u puts the caret N/10 of the way from that end",
        ),
        (
            "M-g M-g|M-g g",
            "ask for a line number and go to that line's first character",
        ),
        (
            "C-s|C-r",
            "search forward or back; start the query with \\v for a pattern, C-w adds a word, C-s again for next, Enter keeps, C-g cancels",
        ),
        ("M-p|M-n", "in a search, recall older or newer queries"),
        (
            "M-%",
            "replace matches one at a time: y writes, n skips, ! all, q stops",
        ),
        (
            "C-M-s|C-M-r",
            "regexp search forward or back in the lite pattern dialect",
        ),
        (
            "C-M-%",
            "regexp query-replace: the same two halves, with a pattern",
        ),
        ("C-/|C-x u", "undo"),
        ("M-_", "put back what undo took"),
        ("C-x (|C-x )", "begin and end a keyboard macro"),
        ("C-x e", "play the last keyboard macro"),
        (
            "C-x z",
            "do the last writing command again, with a number of your own",
        ),
        (
            "C-Space",
            "plant the mark; C-u C-Space walks back through older marks",
        ),
        ("C-x h", "mark the whole draft"),
        (
            "C-x C-x",
            "put the caret where the mark is, and the mark where it was",
        ),
        ("C-x C-t", "trade this line with the one above"),
        (
            "C-x r d|k|t|y",
            "delete the marked rectangle, kill it, write on each row, or put it back",
        ),
        (
            "C-j",
            "break the line, where the terminal tells it from C-m",
        ),
        ("Tab|Esc", "leave the words, and put them down"),
    ]
}
