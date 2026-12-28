//! Pure text and key helpers shared by the editor state machine.

use pearl_text::{Buffer, Code, Command, Key};
use std::sync::OnceLock;
use unicode_width::UnicodeWidthChar;

/// How wide the terminal draws an East Asian Ambiguous glyph such as `╭` and
/// `─`. `unicode-width` counts one column; a Chinese Windows console set to
/// ambiguous-wide draws two, and a paragraph folded by the narrow count runs
/// past the glass. `PEARL_AMBIGUOUS_WIDTH=wide` says the console is one; any
/// other value, or none, keeps the narrow default the host's own frame uses.
fn ambiguous_wide() -> bool {
    static WIDE: OnceLock<bool> = OnceLock::new();
    *WIDE.get_or_init(|| {
        std::env::var("PEARL_AMBIGUOUS_WIDTH")
            .is_ok_and(|value| value.trim().eq_ignore_ascii_case("wide"))
    })
}

/// The columns a run of characters takes on a screen. Wide glyphs -- most CJK
/// characters among them -- cost two, and zero-width ones cost nothing.
pub(crate) fn display_width(chars: &[char]) -> usize {
    if ambiguous_wide() {
        chars
            .iter()
            .map(|&c| UnicodeWidthChar::width_cjk(c).unwrap_or(0))
            .sum()
    } else {
        chars
            .iter()
            .map(|&c| UnicodeWidthChar::width(c).unwrap_or(0))
            .sum()
    }
}

/// Reflow a paragraph's words into lines of at most `width` columns. The
/// first line's leading spaces are kept on every line; words are separated by
/// one space, so no line ends in one. Leading indent and trailing whitespace
/// are boundaries the caller owns, so only the words between them are folded.
pub(crate) fn reflow(chars: &[char], width: usize) -> Option<String> {
    let mut indent_end = 0;
    while indent_end < chars.len() && matches!(chars[indent_end], ' ' | '\t') {
        indent_end += 1;
    }
    let indent: String = chars[..indent_end].iter().collect();
    let room = width
        .saturating_sub(display_width(&chars[..indent_end]))
        .max(1);

    let mut fold_end = chars.len();
    while fold_end > indent_end && chars[fold_end - 1].is_whitespace() {
        fold_end -= 1;
    }
    let tail: String = chars[fold_end..].iter().collect();

    let mut words = Vec::new();
    let mut at = indent_end;
    while at < fold_end {
        while at < fold_end && chars[at].is_whitespace() {
            at += 1;
        }
        let from = at;
        while at < fold_end && !chars[at].is_whitespace() {
            at += 1;
        }
        if from < at {
            words.push((from, at));
        }
    }
    if words.is_empty() {
        return None;
    }

    let mut lines = Vec::new();
    let mut line = String::new();
    let mut used = 0;
    for (from, to) in words {
        let word: String = chars[from..to].iter().collect();
        let wide = display_width(&chars[from..to]);
        if line.is_empty() {
            line = word;
            used = wide;
        } else if used + 1 + wide <= room {
            line.push(' ');
            line.push_str(&word);
            used += 1 + wide;
        } else {
            lines.push(format!("{indent}{line}"));
            line = word;
            used = wide;
        }
    }
    lines.push(format!("{indent}{line}{tail}"));
    Some(lines.join("\n"))
}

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
    let chars = buffer.chars_snapshot();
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

/// The run of non-blank lines holding `from`, as `start..end` with `end` just
/// past the last line's break. Blank lines are the fences between paragraphs,
/// so a caret on one holds a paragraph of its own: that single blank line.
pub(crate) fn paragraph_span(chars: &[char], from: usize) -> (usize, usize) {
    fn line_start(chars: &[char], at: usize) -> usize {
        let mut at = at.min(chars.len());
        while at > 0 && chars[at - 1] != '\n' {
            at -= 1;
        }
        at
    }
    fn line_end(chars: &[char], at: usize) -> usize {
        let mut at = at.min(chars.len());
        while at < chars.len() && chars[at] != '\n' {
            at += 1;
        }
        at
    }
    let len = chars.len();
    if len == 0 {
        return (0, 0);
    }
    let from = from.min(len - 1);
    let blank = |a: usize, b: usize| {
        chars
            .get(a..b)
            .is_some_and(|line| line.iter().all(|c| c.is_whitespace()))
    };
    let caret_start = line_start(chars, from);
    let caret_end = line_end(chars, from);
    if blank(caret_start, caret_end) {
        return (caret_start, (caret_end + 1).min(len));
    }
    let mut start = caret_start;
    while start > 0 {
        let prev_end = start - 1;
        let prev_start = line_start(chars, prev_end);
        if blank(prev_start, prev_end) {
            break;
        }
        start = prev_start;
    }
    let mut end = caret_end;
    loop {
        let next_start = (end + 1).min(len);
        if next_start >= len {
            break;
        }
        let next_end = line_end(chars, next_start);
        if blank(next_start, next_end) {
            break;
        }
        end = next_end;
    }
    (start, (end + 1).min(len))
}

/// What a word is made of. This is `pearl-text`'s own classification, copied
/// because `M-b` and `M-f` go through its buffer and `M-@`, `M-t` and the case
/// commands have to stop where those two stop: letters, digits and `_` in a
/// run, punctuation a word of its own, and each Han character a word of one.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Class {
    Space,
    Punct,
    /// A character of a script written without spaces: no dictionary here, so
    /// one character is one word. Hangul is left out because Korean writes
    /// spaces, and Thai and its family are not handled yet.
    Han,
    Word,
}

fn class_of(c: char) -> Class {
    if c.is_whitespace() {
        Class::Space
    } else if is_han(c) {
        Class::Han
    } else if c.is_alphanumeric() || c == '_' {
        Class::Word
    } else {
        Class::Punct
    }
}

/// The same ranges `pearl-text` calls Han: the ideographs of Chinese and
/// Japanese and the kana around them.
fn is_han(c: char) -> bool {
    matches!(
        c as u32,
        0x3040..=0x30FF     // hiragana and katakana
            | 0x3400..=0x4DBF   // ideographs, extension A
            | 0x4E00..=0x9FFF   // ideographs
            | 0xF900..=0xFAFF   // compatibility ideographs
            | 0x20000..=0x2A6DF // extension B
            | 0x2A700..=0x2EBEF // extensions C through F
            | 0x2F800..=0x2FA1F // compatibility supplement
            | 0x30000..=0x3134F // extension G
    )
}

/// Whether a character belongs to a word for the case commands: anything that
/// is neither a space nor punctuation. A Han character is a word of one, so it
/// starts its own word and takes no case from its neighbour.
fn is_word(c: char) -> bool {
    !matches!(class_of(c), Class::Space | Class::Punct)
}

/// The older, narrower notion: letters, digits and underscores, with
/// punctuation standing on its own. Expression walking needs it, because a
/// bracket is a delimiter there and not part of a word.
fn is_word_char(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

/// The end of the run of one class starting at `at`, a Han character standing
/// alone. A space starts nothing, so it ends where it began.
fn run_end(chars: &[char], at: usize) -> usize {
    if at >= chars.len() || class_of(chars[at]) == Class::Space {
        return at;
    }
    let class = class_of(chars[at]);
    let mut to = at + 1;
    if class != Class::Han {
        while to < chars.len() && class_of(chars[to]) == class {
            to += 1;
        }
    }
    to
}

/// The word at or after `from`: the spaces are skipped, then one run of a
/// class is taken. `None` when no word stands there.
pub(crate) fn word_span(chars: &[char], from: usize) -> Option<(usize, usize)> {
    let mut at = from.min(chars.len());
    while at < chars.len() && class_of(chars[at]) == Class::Space {
        at += 1;
    }
    let to = run_end(chars, at);
    (to > at).then_some((at, to))
}

/// The end of the word at or after `from`, the way `M-@` walks: a caret
/// inside a word goes to that word's end, one on a space finds the next word
/// and goes to its end.
pub(crate) fn word_end(chars: &[char], from: usize) -> usize {
    word_span(chars, from).map_or(from.min(chars.len()), |(_, to)| to)
}

/// The balanced pair holding `from`, or the next one after it. A pair is the
/// closest thing a draft of prose and code has to emacs's sexp; a word stands
/// in when there is no pair.
pub(crate) fn sexp_span(chars: &[char], from: usize) -> Option<(usize, usize)> {
    let opener = |c: char| matches!(c, '(' | '[' | '{');
    let closer = |c: char| matches!(c, ')' | ']' | '}');

    // Crossing closers backwards, the first opener left unmatched holds the
    // caret. A caret outside every pair finds the next opener ahead.
    let mut depth = 0usize;
    let mut at = from.min(chars.len());
    while at > 0 {
        at -= 1;
        let c = chars[at];
        if closer(c) {
            depth += 1;
        } else if opener(c) {
            if depth == 0 {
                return matching_close(chars, at);
            }
            depth -= 1;
        }
    }
    let mut at = from.min(chars.len());
    while at < chars.len() {
        if opener(chars[at]) {
            return matching_close(chars, at);
        }
        at += 1;
    }
    None
}

/// Walk words, quoted strings and balanced lists in either direction. A
/// broken list has no destination: a kill must not take half an expression.
pub(crate) fn across_sexps(
    chars: &[char],
    from: usize,
    backward: bool,
    count: usize,
) -> Option<usize> {
    let mut at = from;
    let mut stack = Vec::new();
    let mut quoted = false;
    for _ in 0..count {
        let mut word = false;
        loop {
            let index = if backward {
                at.checked_sub(1)
            } else {
                Some(at)
            };
            let Some(i) = index.filter(|&i| i < chars.len()) else {
                return (stack.is_empty() && !quoted).then_some(at);
            };
            let c = chars[i];
            if word && !is_word_char(c) {
                break;
            }
            at = if backward { i } else { i + 1 };
            if c == '"'
                && chars[..i]
                    .iter()
                    .rev()
                    .take_while(|&&ch| ch == '\\')
                    .count()
                    % 2
                    == 0
            {
                quoted = !quoted;
                if !quoted && stack.is_empty() {
                    break;
                }
            } else if !quoted {
                match (backward, c) {
                    (false, '(') => stack.push(')'),
                    (false, '[') => stack.push(']'),
                    (false, '{') => stack.push('}'),
                    (true, ')') => stack.push('('),
                    (true, ']') => stack.push('['),
                    (true, '}') => stack.push('{'),
                    (_, '(' | ')' | '[' | ']' | '{' | '}') => {
                        if stack.pop()? != c {
                            return None;
                        }
                        if stack.is_empty() {
                            break;
                        }
                    }
                    _ => word = stack.is_empty() && is_word_char(c),
                }
            }
        }
    }
    Some(at)
}

fn matching_close(chars: &[char], open: usize) -> Option<(usize, usize)> {
    let expected = match chars[open] {
        '(' => ')',
        '[' => ']',
        _ => '}',
    };
    let mut depth = 0usize;
    let mut at = open + 1;
    while at < chars.len() {
        let c = chars[at];
        if matches!(c, '(' | '[' | '{') {
            depth += 1;
        } else if matches!(c, ')' | ']' | '}') {
            if depth == 0 {
                return (c == expected).then_some((open, at + 1));
            }
            depth -= 1;
        }
        at += 1;
    }
    None
}

/// A key that takes a number for the next command: `C-u`, or a digit held
/// with a modifier. A bare digit is a letter to write, not an argument.
pub(crate) fn is_argument_key(key: Key) -> bool {
    match key.code {
        Code::Char('u') => key.ctrl && !key.alt,
        Code::Char('0'..='9') => key.ctrl || key.alt,
        Code::Char('-') => key.alt && !key.ctrl,
        _ => false,
    }
}

/// Whether a command takes words away. Two of them in a row add to one ring
/// entry, which is the difference between killing a line and a paragraph.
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

/// Whether a command puts words in the kill ring. `M-w` leaves the words in
/// the draft, but Emacs still remembers what a person copied so `C-y` can
/// put it back and a host can share it with the system clipboard.
pub(crate) fn fills_ring(command: Command) -> bool {
    is_kill(command) || command == Command::CopySelection
}

/// `C-M-u`: the opening delimiter of the list that holds `from`.
pub(crate) fn up_sexp(chars: &[char], from: usize) -> Option<usize> {
    let opener = |c: char| matches!(c, '(' | '[' | '{');
    let closer = |c: char| matches!(c, ')' | ']' | '}');
    let mut depth = 0usize;
    let mut at = from.min(chars.len());
    while at > 0 {
        at -= 1;
        let c = chars[at];
        if closer(c) {
            depth += 1;
        } else if opener(c) {
            if depth == 0 {
                return Some(at);
            }
            depth -= 1;
        }
    }
    None
}

/// `C-M-d`: just after the next opening delimiter after `from`.
pub(crate) fn down_sexp(chars: &[char], from: usize) -> Option<usize> {
    let opener = |c: char| matches!(c, '(' | '[' | '{');
    let mut at = from.min(chars.len());
    while at < chars.len() {
        if opener(chars[at]) {
            return Some(at + 1);
        }
        at += 1;
    }
    None
}
