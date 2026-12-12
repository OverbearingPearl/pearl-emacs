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

/// Whether a character ends a sentence: emacs treats `.`, `!` and `?` as the
/// stop, but only when it closes the sentence (followed by a blank or the
/// end of the draft), so a decimal point or `Mr.` does not end one.
fn is_sentence_stop(c: char) -> bool {
    matches!(c, '.' | '!' | '?')
}

/// Where the sentence that starts at or after `from` ends: just after its
/// closing stop, or at the end of the draft when there is none. A stop
/// inside a word or before more letters does not close a sentence.
pub(crate) fn sentence_end(chars: &[char], from: usize) -> usize {
    let mut at = from.min(chars.len());
    while at < chars.len() {
        if is_sentence_stop(chars[at]) {
            let after = at + 1;
            if after == chars.len() || chars[after].is_whitespace() {
                return after;
            }
        }
        at += 1;
    }
    chars.len()
}

/// Where the sentence holding `from` starts: just after the previous closing
/// stop, at the first non-blank. With no stop behind the caret, it is the
/// start of the draft.
pub(crate) fn sentence_start(chars: &[char], from: usize) -> usize {
    let from = from.min(chars.len());
    // Walk back to the last stop that closes a sentence before the caret,
    // skipping the blanks that follow it.
    let mut at = from;
    while at > 0 {
        at -= 1;
        if is_sentence_stop(chars[at]) {
            let after = at + 1;
            // A dot inside a word or before more letters does not close one.
            if after < chars.len() && !chars[after].is_whitespace() {
                continue;
            }
            // Only blank between this stop and the caret means the caret is
            // at the tail of this very sentence; keep looking further back.
            if chars[after..from].iter().all(|c| c.is_whitespace()) {
                continue;
            }
            let mut start = after;
            while start < chars.len() && chars[start].is_whitespace() {
                start += 1;
            }
            return start.min(from);
        }
    }
    // No stop behind: the draft's first non-blank.
    let mut start = 0;
    while start < chars.len() && chars[start].is_whitespace() {
        start += 1;
    }
    start
}

/// The first character of the next paragraph: the first non-blank line below
/// the one holding `from`, past its blank lines. No next paragraph means the
/// end of the draft. A blank line holds nothing but whitespace.
pub(crate) fn paragraph_forward(chars: &[char], from: usize) -> usize {
    let from = from.min(chars.len());
    let mut line = chars[from..]
        .iter()
        .position(|&c| c == '\n')
        .map_or(chars.len(), |at| from + at);
    while line < chars.len() {
        let next = line + 1;
        let end = chars[next..]
            .iter()
            .position(|&c| c == '\n')
            .map_or(chars.len(), |at| next + at);
        if chars[next..end].iter().any(|c| !c.is_whitespace()) {
            return next;
        }
        line = end;
    }
    chars.len()
}

/// The first character of the previous paragraph: the first non-blank line
/// above the one holding `from`, past its blank lines. No previous paragraph
/// means the start of the draft.
pub(crate) fn paragraph_backward(chars: &[char], from: usize) -> usize {
    let from = from.min(chars.len());
    let mut line = chars[..from]
        .iter()
        .rposition(|&c| c == '\n')
        .map_or(0, |at| at + 1);
    while line > 0 {
        let prev_end = line - 1;
        let prev_start = chars[..prev_end]
            .iter()
            .rposition(|&c| c == '\n')
            .map_or(0, |at| at + 1);
        if chars[prev_start..prev_end]
            .iter()
            .any(|c| !c.is_whitespace())
        {
            return prev_start;
        }
        line = prev_start;
    }
    0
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
