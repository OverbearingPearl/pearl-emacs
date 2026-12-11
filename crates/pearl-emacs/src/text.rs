//! Pure text and key helpers shared by the editor state machine.

use pearl_text::{Buffer, Code, Command, Key};

/// Where an absolute character index sits as a line and a column. Both are
/// zero-based, and a break belongs to the line it ends.
pub(crate) fn line_column(chars: &[char], at: usize) -> (usize, usize) {
    let at = at.min(chars.len());
    let line = chars[..at].iter().filter(|&&c| c == '\n').count();
    let start = chars[..at]
        .iter()
        .rposition(|&c| c == '\n')
        .map_or(0, |i| i + 1);
    (line, at - start)
}

/// The character bounds of line `line`, with its break excluded.
pub(crate) fn line_bounds(chars: &[char], line: usize) -> Option<(usize, usize)> {
    let mut start = 0;
    let mut current = 0;
    for (i, &c) in chars.iter().enumerate() {
        if current == line {
            let end = chars[i..]
                .iter()
                .position(|&c| c == '\n')
                .map_or(chars.len(), |at| i + at);
            return Some((start, end));
        }
        if c == '\n' {
            current += 1;
            start = i + 1;
        }
    }
    (current == line).then_some((start, chars.len()))
}

/// The rows and columns a mark covers, in ascending order. A rectangle has
/// no state of its own: the mark and the caret are its two corners.
pub(crate) fn rectangle_geometry(buffer: &Buffer) -> Option<(usize, usize, usize, usize)> {
    let mark = buffer.mark()?;
    let caret = buffer.caret();
    if mark == caret {
        return None;
    }
    let chars: Vec<char> = buffer.text().chars().collect();
    let (mark_line, mark_col) = line_column(&chars, mark);
    let (caret_line, caret_col) = line_column(&chars, caret);
    Some((
        mark_line.min(caret_line),
        mark_line.max(caret_line),
        mark_col.min(caret_col),
        mark_col.max(caret_col),
    ))
}

/// Turn the case of a stretch of text. `u` and `l` are whole-string; `c`
/// capitalizes every word in it, so one word and a whole region take the
/// same path. Characters with no case, and separators, are left alone.
pub(crate) fn turn_case(text: &str, which: char) -> String {
    match which {
        'u' => text.to_uppercase(),
        'l' => text.to_lowercase(),
        _ => {
            let mut out = String::new();
            let mut at_start = true;
            for c in text.chars() {
                if is_word(c) {
                    if at_start {
                        out.extend(c.to_uppercase());
                    } else {
                        out.extend(c.to_lowercase());
                    }
                    at_start = false;
                } else {
                    out.push(c);
                    at_start = true;
                }
            }
            out
        }
    }
}

/// What emacs means by a word when it turns a case over: letters, digits and
/// underscores. Punctuation is its own word, as in vim.
pub(crate) fn is_word(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

/// A key that takes a number for the next command: `C-u`, or a digit held
/// with a modifier. A bare digit is a letter to write, not an argument.
pub(crate) fn is_argument_key(key: Key) -> bool {
    match key.code {
        Code::Char('u') => key.ctrl && !key.alt,
        Code::Char('0'..='9') => key.ctrl || key.alt,
        _ => false,
    }
}

/// Whether a command puts words in the ring. Two of them in a row add to it,
/// which is the difference between killing a line and killing a paragraph.
pub(crate) fn is_kill(command: Command) -> bool {
    matches!(
        command,
        Command::KillToLineEnd
            | Command::KillToLineStart
            | Command::KillSelection
            | Command::KillWordForward
            | Command::KillWordBackward
            | Command::KillLine
    )
}
