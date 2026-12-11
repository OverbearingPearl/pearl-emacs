//! emacs --- the keys a person writing prose reaches for without looking,
//! as a state machine.
//!
//! It is not the whole of Emacs and does not pretend to be: motions, kills,
//! the mark, and one undo. What it is, is complete about the difference
//! between an editor and a text field: `C-k` kills into a ring the same
//! editor puts back with `C-y`, `C-Space` plants a mark the next kill takes,
//! and `C-/` walks the undo stack the buffer keeps, with `M-_` to put back
//! what an undo took away. `C-x r` reads the mark and the caret as the two
//! corners of a rectangle: `d` takes the columns, `k` kills them into the
//! ring, and `t` writes one string on every row.
//!
//! `C-x (` begins a keyboard macro, `C-x )` ends it, and `C-x e` plays it
//! back. A macro is the keys, not the commands, so it replays through the
//! same door the hand came in by -- and a replay stops where a key produces
//! a command meant for the host, because a macro that submits a task is a
//! task nobody asked for. `C-x z` does the last command that wrote to the
//! buffer again, taking a fresh number if one is typed before it.
//!
//! `C-s` and `C-r` open an incremental search: letters move the caret to each
//! match, `C-w` adds the word after the current match, a second `C-s` walks
//! on, `Enter` keeps the match and `C-g` returns to where the search began.
//! The query lives in the editor and is read by a host through
//! [`Emacs::query`]; it never writes to the buffer. `M-%` uses the same two
//! halves for a substitution: `y` writes the match under the caret, `n`
//! leaves it, `!` writes the rest and `q` stops.
//!
//! The key table is the host's to rewrite. `pearl_emacs::map()` is a default,
//! not a law: bind `⏎` to [`Command::Submit`] and the editor hands that key
//! back to the host instead of editing.

use pearl_text::{
    Buffer, Code, Command, Encoding, Key, KeyMap, Outcome, Query, Unreachable, find, find_all,
};

/// Emacs's editing state that a buffer does not hold: what was killed, so
/// `C-y` can put it back.
/// The words kills have taken, newest first, and where a walk back has got
/// to. Emacs keeps a ring rather than a slot because `M-y` asks for the kill
/// before the one just put back.
#[derive(Debug, Clone, Default)]
pub struct KillRing {
    entries: Vec<String>,
    at: usize,
}

impl KillRing {
    /// How many kills are kept. A paragraph of work does not reach deeper,
    /// and a ring with no end would keep a session's whole history alive.
    pub const LIMIT: usize = 60;

    pub fn new() -> Self {
        Self::default()
    }

    /// The words a yank would put back.
    pub fn newest(&self) -> Option<&str> {
        self.entries.first().map(String::as_str)
    }

    /// Every kill, newest first, for a host that wants to show the ring.
    pub fn entries(&self) -> &[String] {
        &self.entries
    }

    /// How far a walk back has gone: `0` is the newest kill.
    pub fn at(&self) -> usize {
        self.at
    }

    /// Put words in. A kill that follows another adds to the newest entry --
    /// two `C-k` are one kill of two lines -- and a kill after any other
    /// command starts a new one.
    pub fn kill(&mut self, words: &str, joins: bool) {
        if words.is_empty() {
            return;
        }
        if joins {
            if let Some(newest) = self.entries.first_mut() {
                newest.push_str(words);
                self.at = 0;
                return;
            }
        }
        self.entries.insert(0, words.to_string());
        while self.entries.len() > Self::LIMIT {
            self.entries.pop();
        }
        self.at = 0;
    }

    /// Step back one kill and hand it back. `None` when there is only the
    /// newest one, which is the ring saying there is nothing behind it.
    pub fn back(&mut self) -> Option<&str> {
        if self.entries.len() < 2 {
            return None;
        }
        self.at = (self.at + 1) % self.entries.len();
        self.entries.get(self.at).map(String::as_str)
    }
}

/// A `C-x r t` string still being typed. The rows are insertion points in
/// descending order, so writing them in one pass cannot move a row below.
#[derive(Debug, Clone, Default)]
struct RectInsert {
    positions: Vec<usize>,
    text: String,
}

#[derive(Debug, Clone, Default)]
pub struct Emacs {
    /// The kills, newest first, and where `M-y` has walked to.
    ring: KillRing,
    /// The range a yank put words in, so `M-y` knows what to replace. `None`
    /// after any command that is not a yank, which is emacs's rule: `M-y` is
    /// only a walk back from the yank before it.
    yanked: Option<(usize, usize)>,
    /// Whether the last command took words away. Two kills in a row add to the
    /// same text, which is how `C-k C-k C-y` pastes two lines: the ring is
    /// replaced by any command that is not a kill.
    killing: bool,
    /// A chord waiting for the key that finishes it: `C-x` is one.
    pending: Option<char>,
    /// The keys typed since `C-x (`, when a macro is being recorded.
    recording: Option<Vec<Key>>,
    /// The keys of the last finished macro, which `C-x e` plays.
    last: Vec<Key>,
    /// How deep a replay may nest. A macro that plays itself is a hang.
    depth: usize,
    /// The number `C-u` and the digit keys took, which repeats the next
    /// command. `None` is no argument, which is once.
    argument: Option<usize>,
    /// Whether digits are still arriving, so `C-3` starts a number and a
    /// digit after it adds to it.
    digits: bool,
    /// The keys of the last command that wrote to the buffer, which `C-x z`
    /// plays back. Motions, undo and the repeat itself leave it alone.
    last_command: Vec<Key>,
    /// The keys of the command being typed: an argument or a `C-x` chord is
    /// still growing until its final key arrives.
    change: Vec<Key>,
    /// Whether `C-x z` is playing a command back, so its keys are neither a
    /// new command nor written into a macro recording at the same time.
    repeating: bool,
    /// The query being typed after `C-s` or `C-r`. A host reads it to draw
    /// the prompt; the editor owns the query and never writes it to the draft.
    query: Option<Query>,
    /// Where the caret stood when the query began, for `C-g` to come back.
    query_origin: usize,
    /// A `C-x r t` string, held until enter writes it on every row.
    rectangle: Option<RectInsert>,
    /// A `M-%` substitution: which half the hand fills, whether it is now
    /// answering for each match, and the matches still to answer for.
    in_replacement: bool,
    replacing: bool,
    replace_spans: Vec<(usize, usize)>,
}

/// How deep a replay may nest. A macro that plays itself is a hang, and a
/// stack the human did not ask for.
const REPLAY_LIMIT: usize = 32;

impl Emacs {
    pub fn new() -> Self {
        Self::default()
    }

    /// What the last kill took, for a host that wants to show it.
    pub fn killed(&self) -> &str {
        self.ring.newest().unwrap_or("")
    }

    /// The kills this editor remembers, newest first.
    pub fn ring(&self) -> &KillRing {
        &self.ring
    }

    /// The query being typed, for a host that wants to draw its prompt.
    pub fn query(&self) -> Option<&Query> {
        self.query.as_ref()
    }

    /// Answer one key. The wrapper keeps the keys of the last command that
    /// wrote to the buffer, so `C-x z` can do it again; keys arriving from a
    /// replay go straight to `handle_one` and never become a command of their
    /// own.
    pub fn handle(&mut self, key: Key, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if self.repeating
            || self.depth > 0
            || self.query.is_some()
            || self.rectangle.is_some()
        {
            return self.handle_one(key, buffer, map);
        }
        let before = buffer.text().to_string();
        let was_x = self.pending == Some('x');
        let outcome = self.handle_one(key, buffer, map);
        self.track(key, &before, was_x, buffer, map, &outcome);
        outcome
    }

    /// Decide whether a key belongs to the command being typed and keep the
    /// keys when it finishes by writing to the buffer. A motion, an undo, a
    /// host command and the `C-x z` repeat itself leave the last command be.
    fn track(
        &mut self,
        key: Key,
        before: &str,
        was_x: bool,
        buffer: &Buffer,
        map: &KeyMap,
        outcome: &Outcome,
    ) {
        if matches!(outcome, Outcome::Host(_)) {
            self.change.clear();
            return;
        }
        // The second key of a `C-x` chord that repeats is not a command to
        // remember; the first key of any chord is only half of one.
        if was_x && key.code == Code::Char('z') && !key.ctrl && !key.alt {
            self.change.clear();
            return;
        }
        if self.pending.is_some() {
            self.change.push(key);
            return;
        }
        // A number is the argument of the command still to come.
        if matches!(map.on(key), Some(Command::Undo | Command::Redo)) {
            self.change.clear();
            return;
        }
        self.change.push(key);
        if buffer.text() != before {
            self.last_command = std::mem::take(&mut self.change);
        } else {
            self.change.clear();
        }
    }

    fn handle_one(&mut self, key: Key, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if self.query.is_some() {
            return self.query_key(key, buffer);
        }
        if self.rectangle.is_some() {
            return self.rectangle_key(key, buffer);
        }
        if let Some(keys) = self.recording.as_mut() {
            keys.push(key);
        }
        if let Some(chord) = self.pending.take() {
            return if chord == 'r' {
                self.rectangle_command(key, buffer)
            } else {
                self.control_x(key, buffer, map)
            };
        }
        if key.code == Code::Char('x') && key.ctrl && !key.alt {
            self.pending = Some('x');
            return Outcome::Handled;
        }
        // C-s and C-r are the search entrance, read before the key table:
        // the table's C-r is undo, and that is not what it means in a query.
        if let Code::Char(c @ ('s' | 'r')) = key.code {
            if key.ctrl && !key.alt {
                return self.begin_query(c == 'r', buffer);
            }
        }
        if let Some(outcome) = self.argument(key) {
            return outcome;
        }
        // The verbs and the two `C-x` chords that the buffer's vocabulary
        // has no name for: emacs's case changes, the join, the whole draft's
        // mark, and the two ends of a mark trading places.
        if let Some(outcome) = self.own(key, buffer) {
            return outcome;
        }
        if let Some(command) = map.on(key) {
            return self.run(command, buffer);
        }
        match key.code {
            Code::Char(c) if !key.ctrl && !key.alt => {
                buffer.insert(&c.to_string());
                Outcome::Handled
            }
            _ => Outcome::Ignored,
        }
    }

    /// The keys emacs answers that the buffer's vocabulary does not name:
    /// `M-u`, `M-l` and `M-c` turn a word's case over and step past it,
    /// `M-^` joins the line above, and the two `C-x` chords that take the
    /// whole draft or swap the ends of a mark.
    fn own(&mut self, key: Key, buffer: &mut Buffer) -> Option<Outcome> {
        if !key.alt || key.ctrl {
            return None;
        }
        match key.code {
            Code::Char(c @ ('u' | 'l' | 'c')) if !key.shift => {
                Some(self.case(c, buffer))
            }
            Code::Char('t') if !key.shift => Some(self.transpose_words(buffer)),
            Code::Char('^') => Some(self.join_up(buffer)),
            Code::Char('%') => Some(self.begin_replace(buffer)),
            _ => None,
        }
    }

    /// `M-u`, `M-l`, `M-c`: with a mark, change the case of the region; with
    /// none, change the word at or after the caret and step past it. A count
    /// repeats the word form, as emacs's argument does.
    fn case(&mut self, which: char, buffer: &mut Buffer) -> Outcome {
        if let Some((from, to)) = buffer.selection() {
            let chars: Vec<char> = buffer.text().chars().collect();
            let turned = turn_case(&chars[from..to].iter().collect::<String>(), which);
            let end = from + turned.chars().count();
            buffer.cut(from, to);
            buffer.set_caret(from);
            buffer.insert(&turned);
            buffer.set_caret(end);
            return Outcome::Handled;
        }
        let times = std::mem::take(&mut self.argument).unwrap_or(1);
        let mut outcome = Outcome::Ignored;
        for _ in 0..times {
            let chars: Vec<char> = buffer.text().chars().collect();
            let mut from = buffer.caret();
            while from < chars.len() && !is_word(chars[from]) {
                from += 1;
            }
            let mut to = from;
            while to < chars.len() && is_word(chars[to]) {
                to += 1;
            }
            if from == to {
                break;
            }
            let word: String = chars[from..to].iter().collect();
            let turned = turn_case(&word, which);
            buffer.cut(from, to);
            buffer.set_caret(from);
            buffer.insert(&turned);
            buffer.set_caret(to);
            outcome = Outcome::Handled;
        }
        outcome
    }

    /// `M-t`: the word at or after the caret trades places with the next one.
    /// The blanks between them stay where they are, and the caret follows the
    /// word that moved into the second place.
    fn transpose_words(&mut self, buffer: &mut Buffer) -> Outcome {
        let times = std::mem::take(&mut self.argument).unwrap_or(1);
        let mut outcome = Outcome::Ignored;
        for _ in 0..times {
            if !self.transpose_words_once(buffer) {
                break;
            }
            outcome = Outcome::Handled;
        }
        outcome
    }

    fn transpose_words_once(&mut self, buffer: &mut Buffer) -> bool {
        let chars: Vec<char> = buffer.text().chars().collect();
        let mut from = buffer.caret();
        while from < chars.len() && !is_word(chars[from]) {
            from += 1;
        }
        let mut to = from;
        while to < chars.len() && is_word(chars[to]) {
            to += 1;
        }
        if from == to {
            return false;
        }
        let mut next_from = to;
        while next_from < chars.len() && !is_word(chars[next_from]) {
            next_from += 1;
        }
        let mut next_to = next_from;
        while next_to < chars.len() && is_word(chars[next_to]) {
            next_to += 1;
        }
        if next_from == next_to {
            return false;
        }
        let first: String = chars[from..to].iter().collect();
        let between: String = chars[to..next_from].iter().collect();
        let second: String = chars[next_from..next_to].iter().collect();
        let turned = format!("{second}{between}{first}");
        buffer.cut(from, next_to);
        buffer.set_caret(from);
        buffer.insert(&turned);
        buffer.set_caret(from + turned.chars().count());
        true
    }

    /// `M-^`: the blanks and breaks before the caret become one space, so the
    /// line above and this one are one line again.
    fn join_up(&mut self, buffer: &mut Buffer) -> Outcome {
        let caret = buffer.caret();
        let chars: Vec<char> = buffer.text().chars().collect();
        let mut start = caret;
        while start > 0 && (chars[start - 1] == ' ' || chars[start - 1] == '\t') {
            start -= 1;
        }
        if start == 0 || chars[start - 1] != '\n' {
            return Outcome::Ignored;
        }
        let mut from = start;
        while from > 0 && (chars[from - 1] == '\n' || chars[from - 1] == ' ' || chars[from - 1] == '\t') {
            from -= 1;
        }
        let space = if from > 0 { " " } else { "" };
        buffer.cut(from, caret);
        buffer.set_caret(from);
        buffer.insert(space);
        buffer.set_caret(from + space.chars().count());
        Outcome::Handled
    }

    /// The keys behind `C-x`: beginning a macro, ending one, playing one. A
    /// macro is keys, not commands, so it replays through the same door the
    /// hand came in by and a command meant for the host stops it.
    fn control_x(&mut self, key: Key, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        match key.code {
            Code::Char('(') => {
                self.recording = Some(Vec::new());
                Outcome::Handled
            }
            Code::Char(')') => {
                let Some(mut keys) = self.recording.take() else {
                    return Outcome::Ignored;
                };
                // The two keys that ended the macro were recorded as they
                // arrived, like every other key: C-x and the bracket.
                keys.pop();
                keys.pop();
                self.last = keys;
                Outcome::Handled
            }
            Code::Char('e') => {
                let keys = self.last.clone();
                self.replay(&keys, buffer, map)
            }
            Code::Char('z') => self.repeat_command(buffer, map),
            Code::Char('h') | Code::Char('H') => {
                // The whole draft, from its first letter to its last.
                buffer.set_caret(0);
                buffer.set_mark(0);
                buffer.last();
                Outcome::Handled
            }
            Code::Char('x') | Code::Char('X') if key.ctrl => {
                // C-x C-x: the caret and the mark trade places, which is how a
                // hand goes back to what it marked.
                let mark = buffer.mark().unwrap_or(buffer.caret());
                let caret = buffer.caret();
                buffer.set_caret(mark);
                buffer.set_mark(caret);
                Outcome::Handled
            }
            Code::Char('t') | Code::Char('T') if key.ctrl => self.transpose_lines(buffer),
            // `C-x r` is emacs's rectangle prefix; the third key says whether
            // to delete, kill, or write a string on every row.
            Code::Char('r') | Code::Char('R') => {
                self.pending = Some('r');
                Outcome::Handled
            }
            _ => Outcome::Ignored,
        }
    }

    /// The third key of `C-x r`: delete or kill the columns, or ask for the
    /// string to write on every row of the rectangle.
    fn rectangle_command(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        if key.ctrl || key.alt {
            return Outcome::Ignored;
        }
        match key.code {
            Code::Char('d') | Code::Char('D') => self.cut_rectangle(buffer, false),
            Code::Char('k') | Code::Char('K') => self.cut_rectangle(buffer, true),
            Code::Char('t') | Code::Char('T') => self.begin_rect_insert(buffer),
            _ => Outcome::Ignored,
        }
    }

    /// Take the marked columns from every row, in draft order. A kill goes
    /// to the ring as one entry, with breaks between the rows.
    fn cut_rectangle(&mut self, buffer: &mut Buffer, kill: bool) -> Outcome {
        let Some((first_line, last_line, first_col, last_col)) = rectangle_geometry(buffer) else {
            return Outcome::Ignored;
        };
        let chars: Vec<char> = buffer.text().chars().collect();
        let mut rows = Vec::new();
        for line in (first_line..=last_line).rev() {
            let Some((start, end)) = line_bounds(&chars, line) else {
                continue;
            };
            let from = (start + first_col).min(end);
            let to = (start + last_col + 1).min(end);
            if from >= to {
                continue;
            }
            rows.push(buffer.cut(from, to));
        }
        rows.reverse();
        if kill {
            self.ring.kill(&rows.join("\n"), false);
        }
        self.killing = false;
        self.yanked = None;
        buffer.clear_mark();
        Outcome::Handled
    }

    /// `C-x r t`: hold the string until enter, so an escape throws it away
    /// just as it would throw away a minibuffer answer.
    fn begin_rect_insert(&mut self, buffer: &mut Buffer) -> Outcome {
        let Some((first_line, last_line, first_col, _)) = rectangle_geometry(buffer) else {
            return Outcome::Ignored;
        };
        let chars: Vec<char> = buffer.text().chars().collect();
        let mut positions = Vec::new();
        for line in (first_line..=last_line).rev() {
            let Some((start, end)) = line_bounds(&chars, line) else {
                continue;
            };
            positions.push((start + first_col).min(end));
        }
        if positions.is_empty() {
            return Outcome::Ignored;
        }
        buffer.clear_mark();
        self.rectangle = Some(RectInsert {
            positions,
            text: String::new(),
        });
        Outcome::Handled
    }

    /// The characters of a rectangle string, until enter writes them or an
    /// escape calls the whole thing off.
    fn rectangle_key(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        let Some(rect) = self.rectangle.as_mut() else {
            return Outcome::Ignored;
        };
        match key.code {
            Code::Char(c) if !key.ctrl && !key.alt => {
                rect.text.push(c);
                Outcome::Handled
            }
            Code::Enter => {
                let rect = self.rectangle.take().expect("a rectangle string was open");
                self.finish_rect_insert(rect, buffer)
            }
            Code::Escape => {
                self.rectangle = None;
                Outcome::Handled
            }
            Code::Char('g') if key.ctrl && !key.alt => {
                self.rectangle = None;
                Outcome::Handled
            }
            _ => Outcome::Ignored,
        }
    }

    /// Write one string at every row's column. Positions are descending, so
    /// inserting on a lower row cannot move the one waiting above it.
    fn finish_rect_insert(&mut self, rect: RectInsert, buffer: &mut Buffer) -> Outcome {
        let RectInsert { positions, text } = rect;
        let mut caret = buffer.caret();
        for at in positions {
            buffer.set_caret(at);
            buffer.insert(&text);
            caret = at + text.chars().count();
        }
        buffer.set_caret(caret);
        Outcome::Handled
    }

    /// `C-x C-t`: this line trades places with the one above. The break that
    /// joined them stays in place, and the caret keeps its column in the line
    /// that moved up.
    fn transpose_lines(&mut self, buffer: &mut Buffer) -> Outcome {
        let caret = buffer.caret();
        let (from, to) = buffer.line_range(caret);
        if from == 0 {
            return Outcome::Ignored;
        }
        let (previous_from, _) = buffer.line_range(from - 1);
        let chars: Vec<char> = buffer.text().chars().collect();
        let content_end = if to > from && chars.get(to - 1) == Some(&'\n') {
            to - 1
        } else {
            to
        };
        let current: String = chars[from..content_end].iter().collect();
        let previous: String = chars[previous_from..from - 1].iter().collect();
        let turned = format!("{current}\n{previous}");
        let column = caret - from;
        buffer.cut(previous_from, content_end);
        buffer.set_caret(previous_from);
        buffer.insert(&turned);
        buffer.set_caret(previous_from + column.min(current.chars().count()));
        Outcome::Handled
    }

    /// `C-u` and the digits take a number, which is how emacs says "this
    /// many times". `C-u` alone is four, each further `C-u` multiplies it by
    /// four, and a digit either starts the number or adds to it.
    fn argument(&mut self, key: Key) -> Option<Outcome> {
        match key.code {
            Code::Char('u') if key.ctrl && !key.alt => {
                self.argument = Some(self.argument.map_or(4, |value| value * 4));
                self.digits = false;
                Some(Outcome::Handled)
            }
            Code::Char(digit @ '0'..='9')
                if key.ctrl != key.alt || (self.argument.is_some() && !key.alt) =>
            {
                let value = digit.to_digit(10).unwrap_or(0) as usize;
                self.argument = Some(if self.digits {
                    self.argument
                        .unwrap_or(0)
                        .saturating_mul(10)
                        .saturating_add(value)
                } else {
                    value
                });
                self.digits = true;
                Some(Outcome::Handled)
            }
            _ => None,
        }
    }

    /// `C-x z`: play back the keys of the last command that wrote to the
    /// buffer. A number typed before the z takes the place of the argument
    /// the command was made with, so `C-3 C-x z` after `C-2 M-d` kills three
    /// words and not six.
    /// `C-s` and `C-r`: start an incremental search. The caret where the
    /// query began is kept, so `C-g` can bring the hand back to it.
    fn begin_query(&mut self, backward: bool, buffer: &mut Buffer) -> Outcome {
        self.query = Some(Query::new(
            if backward {
                "I-search backward: "
            } else {
                "I-search: "
            },
            backward,
        ));
        self.query_origin = buffer.caret();
        Outcome::Handled
    }

    /// `M-%`: replace matches one at a time. The two halves are typed like a
    /// search with `/` between them; then each match is answered for.
    fn begin_replace(&mut self, buffer: &mut Buffer) -> Outcome {
        self.query = Some(Query::new_replace("Query replace: ", false));
        self.query_origin = buffer.caret();
        self.in_replacement = false;
        self.replacing = false;
        self.replace_spans.clear();
        Outcome::Handled
    }

    /// One key in a substitution. Before enter the two halves are filled in;
    /// after it each match waits for y, n, ! or q. C-g and escape call the
    /// whole thing off and bring the hand back to where it began.
    fn replace_key(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        if self.replacing {
            return self.answer_replace(key, buffer);
        }
        match key.code {
            Code::Char('/') if !key.ctrl && !key.alt && !self.in_replacement => {
                self.in_replacement = true;
                return Outcome::Handled;
            }
            Code::Enter => return self.start_replace(buffer),
            Code::Char('g') if key.ctrl && !key.alt => return self.finish_replace(buffer),
            Code::Escape => return self.finish_replace(buffer),
            Code::Backspace => {
                let query = self.query.as_mut().expect("a query is live");
                if self.in_replacement {
                    query.pop_replacement();
                } else {
                    query.pop();
                }
            }
            Code::Char(c) if !key.ctrl && !key.alt => {
                let query = self.query.as_mut().expect("a query is live");
                if self.in_replacement {
                    query.push_replacement(c);
                } else {
                    query.push(c);
                }
            }
            _ => return Outcome::Ignored,
        }
        if self.in_replacement {
            Outcome::Handled
        } else {
            self.search_query(buffer)
        }
    }

    /// Collect the matches and stand at the first one. An empty search
    /// writes nothing and leaves the draft alone.
    fn start_replace(&mut self, buffer: &mut Buffer) -> Outcome {
        let Some(query) = self.query.as_ref() else {
            return Outcome::Ignored;
        };
        let needle: Vec<char> = query.text().chars().collect();
        if needle.is_empty() {
            return self.finish_replace(buffer);
        }
        let chars: Vec<char> = buffer.text().chars().collect();
        self.replace_spans = find_all(&chars, &needle);
        if self.replace_spans.is_empty() {
            return self.finish_replace(buffer);
        }
        self.replacing = true;
        let (from, to) = self.replace_spans[0];
        buffer.set_caret(from);
        buffer.set_mark(to);
        Outcome::Handled
    }

    /// Answer for the match under the caret. `y` writes it and walks on, `n`
    /// leaves it and walks on, `!` writes all the rest, and `q` stops without
    /// writing the one under the caret.
    fn answer_replace(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        let answer = match key.code {
            Code::Char('y' | ' ') if !key.ctrl && !key.alt => 'y',
            Code::Char('n') if !key.ctrl && !key.alt => 'n',
            Code::Char('!') if !key.ctrl && !key.alt => '!',
            Code::Char('q') if !key.ctrl && !key.alt => 'q',
            Code::Char('g') if key.ctrl && !key.alt => 'q',
            Code::Escape => 'q',
            Code::Enter => 'y',
            _ => return Outcome::Ignored,
        };
        if answer == 'q' {
            return self.finish_replace(buffer);
        }
        let Some((from, to)) = self.replace_spans.first().copied() else {
            return self.finish_replace(buffer);
        };
        let replacement = self
            .query
            .as_ref()
            .and_then(Query::replacement)
            .unwrap_or("")
            .to_string();
        if answer == '!' {
            let mut all = vec![(from, to)];
            all.extend(self.replace_spans.iter().skip(1).copied());
            // Back to front: an earlier write cannot move a later range.
            for (start, end) in all.into_iter().rev() {
                buffer.cut(start, end);
                buffer.set_caret(start);
                buffer.insert(&replacement);
            }
            return self.finish_replace(buffer);
        }
        self.replace_spans.remove(0);
        let mut shift = 0isize;
        if answer == 'y' {
            buffer.cut(from, to);
            buffer.set_caret(from);
            buffer.insert(&replacement);
            shift = replacement.chars().count() as isize - (to - from) as isize;
        }
        for (start, end) in &mut self.replace_spans {
            *start = (*start as isize + shift).max(0) as usize;
            *end = (*end as isize + shift).max(0) as usize;
        }
        if self.replace_spans.is_empty() {
            return self.finish_replace(buffer);
        }
        let (start, end) = self.replace_spans[0];
        buffer.set_caret(start);
        buffer.set_mark(end);
        Outcome::Handled
    }

    /// Close the substitution, whatever answered it, and come back to where
    /// the hand was when `M-%` began.
    fn finish_replace(&mut self, buffer: &mut Buffer) -> Outcome {
        self.query = None;
        self.replacing = false;
        self.in_replacement = false;
        self.replace_spans.clear();
        buffer.set_caret(self.query_origin);
        buffer.clear_mark();
        Outcome::Handled
    }

    /// One key while a query is live. `C-s`/`C-r` again walks to the next
    /// match; letters grow the query, `C-w` adds the word after the current
    /// match, backspace takes one character back, enter keeps the match and
    /// `C-g` returns to where the hand began. Every edit to the query re-runs
    /// the search from the origin, so a shorter query finds the same match a
    /// longer one did.
    fn query_key(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        if self.query.as_ref().is_some_and(|q| q.replacement().is_some()) {
            return self.replace_key(key, buffer);
        }
        if let Code::Char(c @ ('s' | 'r')) = key.code {
            if key.ctrl && !key.alt {
                let same = (c == 's') == !self.query.as_ref().expect("query is live").backward();
                return self.step_query(same, buffer);
            }
        }
        match key.code {
            Code::Enter => {
                self.query = None;
                buffer.clear_mark();
                return Outcome::Handled;
            }
            Code::Char('g') if key.ctrl && !key.alt => {
                self.query = None;
                buffer.set_caret(self.query_origin);
                return Outcome::Handled;
            }
            Code::Escape => {
                self.query = None;
                buffer.set_caret(self.query_origin);
                return Outcome::Handled;
            }
            Code::Backspace => {
                self.query.as_mut().expect("query is live").pop();
            }
            Code::Char('w') if key.ctrl && !key.alt => {
                // The word after the match joins the query, so a search can
                // grow from `two` to `twothree` without leaving the minibuffer.
                let chars: Vec<char> = buffer.text().chars().collect();
                let word = |c: char| c.is_alphanumeric() || c == '_';
                let mut at = buffer.mark().unwrap_or(buffer.caret()).min(chars.len());
                while at < chars.len() && word(chars[at]) {
                    at += 1;
                }
                while at < chars.len() && !word(chars[at]) {
                    at += 1;
                }
                let start = at;
                while at < chars.len() && word(chars[at]) {
                    at += 1;
                }
                if start == at {
                    return Outcome::Ignored;
                }
                let query = self.query.as_mut().expect("query is live");
                for c in &chars[start..at] {
                    query.push(*c);
                }
            }
            Code::Char(c) if !key.ctrl && !key.alt => {
                self.query.as_mut().expect("query is live").push(c);
            }
            _ => return Outcome::Ignored,
        }
        self.search_query(buffer)
    }

    /// Move the caret to the match and mark its range so the host can draw a
    /// highlight. An empty query matches nothing and leaves the caret put.
    fn search_query(&mut self, buffer: &mut Buffer) -> Outcome {
        let Some(query) = self.query.as_ref() else {
            return Outcome::Ignored;
        };
        if query.is_empty() {
            buffer.clear_mark();
            return Outcome::Handled;
        }
        let chars: Vec<char> = buffer.text().chars().collect();
        let needle: Vec<char> = query.text().chars().collect();
        let Some((from, to)) = find(&chars, &needle, self.query_origin, query.backward()) else {
            buffer.clear_mark();
            return Outcome::Handled;
        };
        buffer.set_caret(from);
        buffer.set_mark(to);
        Outcome::Handled
    }

    /// A second `C-s` or `C-r` in a live query walks to the next match in
    /// that direction, starting past the caret so the current one is skipped.
    fn step_query(&mut self, same: bool, buffer: &mut Buffer) -> Outcome {
        let Some(query) = self.query.as_ref() else {
            return Outcome::Ignored;
        };
        let backward = if same {
            query.backward()
        } else {
            !query.backward()
        };
        if query.is_empty() {
            return Outcome::Handled;
        }
        let chars: Vec<char> = buffer.text().chars().collect();
        let needle: Vec<char> = query.text().chars().collect();
        let caret = buffer.caret();
        let from = if backward { caret } else { caret + 1 };
        let Some((start, to)) = find(&chars, &needle, from, backward) else {
            return Outcome::Handled;
        };
        buffer.set_caret(start);
        buffer.set_mark(to);
        Outcome::Handled
    }

    fn repeat_command(&mut self, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if self.last_command.is_empty() {
            return Outcome::Ignored;
        }
        let override_argument = self.argument.take();
        let mut keys = self.last_command.clone();
        if override_argument.is_some() {
            while let Some(first) = keys.first() {
                if is_argument_key(*first) {
                    keys.remove(0);
                } else {
                    break;
                }
            }
        }
        self.repeating = true;
        if let Some(argument) = override_argument {
            self.argument = Some(argument);
        }
        let outcome = self.replay(&keys, buffer, map);
        self.repeating = false;
        outcome
    }

    fn replay(&mut self, keys: &[Key], buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if self.depth >= REPLAY_LIMIT {
            return Outcome::Ignored;
        }
        self.depth += 1;
        let mut outcome = Outcome::Ignored;
        for key in keys {
            outcome = self.handle_one(*key, buffer, map);
            if matches!(outcome, Outcome::Host(_)) {
                break;
            }
        }
        self.depth -= 1;
        outcome
    }

    /// The keys a macro recording would hold right now, for a host that wants
    /// to say on the screen that it is recording.
    pub fn recording(&self) -> Option<usize> {
        self.recording.as_ref().map(Vec::len)
    }

    /// A number before a command repeats it, which is the whole of emacs's
    /// numeric argument that this editor needs. An argument of zero asks a
    /// kill for the other direction: `C-0 C-k` takes the words back to the
    /// start of the line, which is where the old `C-u` binding went.
    fn run(&mut self, command: Command, buffer: &mut Buffer) -> Outcome {
        let times = self.argument.take().unwrap_or(1);
        self.digits = false;
        let command = if times == 0 && command == Command::KillToLineEnd {
            Command::KillToLineStart
        } else {
            command
        };
        let mut outcome = Outcome::Ignored;
        for _ in 0..times.max(1) {
            outcome = self.run_once(command, buffer);
            if matches!(outcome, Outcome::Host(_)) || matches!(outcome, Outcome::Ignored) {
                break;
            }
        }
        outcome
    }

    fn run_once(&mut self, command: Command, buffer: &mut Buffer) -> Outcome {
        match command {
            Command::Submit | Command::Leave | Command::Cancel => Outcome::Host(command),
            Command::Yank => {
                let Some(words) = self.ring.newest().map(str::to_string) else {
                    return Outcome::Ignored;
                };
                self.killing = false;
                let from = buffer.caret();
                buffer.insert(&words);
                self.yanked = Some((from, from + words.chars().count()));
                Outcome::Handled
            }
            Command::YankPop => {
                let Some((from, to)) = self.yanked.take() else {
                    return Outcome::Ignored;
                };
                let Some(words) = self.ring.back().map(str::to_string) else {
                    return Outcome::Ignored;
                };
                self.killing = false;
                buffer.cut(from, to);
                buffer.set_caret(from);
                buffer.insert(&words);
                self.yanked = Some((from, from + words.chars().count()));
                Outcome::Handled
            }
            other => {
                self.yanked = None;
                let was_killing = self.killing;
                let is_kill = is_kill(other);
                let mut taken = String::new();
                let outcome = pearl_text::execute(other, buffer, &mut taken)
                    .unwrap_or(Outcome::Ignored);
                if is_kill && !taken.is_empty() {
                    self.ring.kill(&taken, was_killing);
                }
                self.killing = is_kill;
                outcome
            }
        }
    }
}

/// Where an absolute character index sits as a line and a column. Both are
/// zero-based, and a break belongs to the line it ends.
fn line_column(chars: &[char], at: usize) -> (usize, usize) {
    let at = at.min(chars.len());
    let line = chars[..at].iter().filter(|&&c| c == '\n').count();
    let start = chars[..at]
        .iter()
        .rposition(|&c| c == '\n')
        .map_or(0, |i| i + 1);
    (line, at - start)
}

/// The character bounds of line `line`, with its break excluded.
fn line_bounds(chars: &[char], line: usize) -> Option<(usize, usize)> {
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
fn rectangle_geometry(buffer: &Buffer) -> Option<(usize, usize, usize, usize)> {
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
fn turn_case(text: &str, which: char) -> String {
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

/// Emacs's default table.
/// What emacs means by a word when it turns a case over: letters, digits and
/// underscores. Punctuation is its own word, as in vim.
fn is_word(c: char) -> bool {
    c.is_alphanumeric() || c == '_'
}

/// A key that takes a number for the next command: `C-u`, or a digit held
/// with a modifier. A bare digit is a letter to write, not an argument.
fn is_argument_key(key: Key) -> bool {
    match key.code {
        Code::Char('u') => key.ctrl && !key.alt,
        Code::Char('0'..='9') => key.ctrl || key.alt,
        _ => false,
    }
}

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
        (Key::escape(), Command::Cancel),
        (Key::ch('g').ctrl(), Command::Cancel),
    ] {
        map = map.bind(key, command);
    }
    map
}

/// Whether a command puts words in the ring. Two of them in a row add to it,
/// which is the difference between killing a line and killing a paragraph.
fn is_kill(command: Command) -> bool {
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
        ("M-f|M-b", "one word forward and back"),
        (
            "M-u|M-l|M-c",
            "upper, lower, or capitalize the region when marked, else the word",
        ),
        ("M-t", "trade the word here with the next one"),
        ("M-^", "join the line above onto this one"),
        (
            "C-k|C-y",
            "kill to the end of the line, and put what was killed back",
        ),
        ("M-y", "put back the kill before the one just put back"),
        ("C-w|M-w", "cut and copy the marked words"),
        ("M-d|M-\u{232b}", "kill the next word and the word behind"),
        ("C-u|C-3", "a number: do the next command that many times"),
        ("C-0 C-k", "kill back to the start of the line"),
        ("C-d", "delete the character under the caret"),
        ("C-t", "swap the two characters at the caret"),
        ("C-o", "open a line above, the caret staying where it is"),
        ("M-<|M->", "the start and the end of the draft"),
        (
            "C-s|C-r",
            "search forward or back; type, C-w adds the next word, C-s again for next, Enter keeps, C-g cancels",
        ),
        (
            "M-%",
            "replace matches one at a time: y writes, n skips, ! all, q stops",
        ),
        ("C-/", "undo"),
        ("M-_", "put back what undo took"),
        ("C-x (|C-x )", "begin and end a keyboard macro"),
        ("C-x e", "play the last keyboard macro"),
        ("C-x z", "do the last writing command again, with a number of your own"),
        ("C-Space", "plant the mark"),
        ("C-x h", "mark the whole draft"),
        ("C-x C-x", "put the caret where the mark is, and the mark where it was"),
        ("C-x C-t", "trade this line with the one above"),
        (
            "C-x r d|k|t",
            "delete the marked rectangle, kill it, or write a string on each row",
        ),
        (
            "C-j",
            "break the line, where the terminal tells it from C-m",
        ),
        ("Tab|Esc", "leave the words, and put them down"),
    ]
}
