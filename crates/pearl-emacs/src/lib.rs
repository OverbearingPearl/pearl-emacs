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
//! A query starting with `\v` uses the shared lite pattern dialect from
//! `pearl-text` instead of matching literally; the prefix stays visible in
//! the prompt. The query lives in the editor and is read by a host through
//! [`Emacs::query`]; it never writes to the buffer. `M-%` uses the same two
//! halves for a substitution: `y` writes the match under the caret, `n`
//! leaves it, `!` writes the rest and `q` stops. `M-g M-g` asks for a line
//! number and puts the caret on that line's first character; `C-u` can give
//! the number before the chord. `M-q` folds the caret's paragraph into lines
//! that fit the width the host reports, keeping its indent.
//!
//! `M-@` plants a mark at the caret and walks to the end of the word there;
//! another `M-@` extends the mark. Both take a count. Another command
//! ends the run. `M-h` marks the caret's paragraph. `C-M-@` marks the
//! balanced pair under the caret, or the word where no pair exists. `C-x u`
//! is undo's other door and takes a count the same way `C-/` does.
//!
//! Sequences belong to the editor, not to the key table: `C-x`, `C-x r`,
//! `M-z` and `M-g` wait for a finishing key. A host reads
//! [`Emacs::pending`] to say so on screen. A two-key verb cannot be rebound
//! one half at a time, so a table claiming to bind it would only lie. The
//! table is still the host's to rewrite for single keys: `pearl_emacs::map()`
//! is a default, not a law: bind `⏎` to [`Command::Submit`] and the editor
//! hands that key back to the host instead of editing.

use pearl_text::{
    Buffer, Code, Command, Key, KeyMap, Needle, Outcome, Pattern, PatternMatch, Query,
    ReplacementStyle, expand_replacement,
};
use std::cell::RefCell;
use std::collections::BTreeMap;

mod keymap;
mod kill_ring;
mod text;

pub use keymap::{help, help_zh, map, unreachable};
pub use kill_ring::KillRing;
use text::{
    across_sexps, down_sexp, fills_ring, is_argument_key, is_kill, is_word, line_bounds,
    line_column, paragraph_backward, paragraph_forward, paragraph_span, rectangle_geometry, reflow,
    sentence_end, sentence_start, sexp_span, turn_case, up_sexp, word_end,
};

/// A `C-x r t` string still being typed. The rows are insertion points in
/// descending order, so writing them in one pass cannot move a row below.
#[derive(Debug, Clone, Default)]
struct RectInsert {
    positions: Vec<usize>,
    text: String,
    prompt: &'static str,
    number: bool,
}

/// The last search matches, cached by draft revision and query so a host
/// drawing every frame does not rescan the draft.
#[derive(Debug, Clone, Default)]
struct MatchCache {
    revision: Option<u64>,
    text: String,
    folded: bool,
    matches: Vec<(usize, usize)>,
}

/// How many old marks a ring holds. The rest fall off the front.
const MARK_LIMIT: usize = 32;

/// How many confirmed searches `M-p` and `M-n` can walk back through.
const QUERY_LIMIT: usize = 32;

/// The columns `M-q` fills until a host reports the width of its glass.
const DEFAULT_WIDTH: usize = 80;

#[derive(Debug, Clone)]
pub struct Emacs {
    /// Older marks, oldest first. The mark the buffer holds is the newest;
    /// `C-u C-Space` walks this ring from the back.
    marks: Vec<usize>,
    /// Which mark `C-u C-Space` will visit next. A fresh mark resets it.
    mark_at: usize,
    /// The kills, newest first, and where `M-y` has walked to.
    ring: KillRing,
    /// The range a yank put words in, so `M-y` knows what to replace. `None`
    /// after any command that is not a yank, which is emacs's rule: `M-y` is
    /// only a walk back from the yank before it.
    yanked: Option<(usize, usize)>,
    /// Whether the last command took words away. Two kills in a row add to the
    /// same text, which is how `C-k C-k C-y` pastes a line and its break.
    killing: bool,
    /// A chord waiting for the key that finishes it: `C-x`, `C-x r`,
    /// `M-g` and `M-z` are the ones here.
    pending: Option<char>,
    /// Whether the last stroke was `M-@`, so another one extends the mark
    /// already planted instead of planting a new one at the new caret.
    marking_words: bool,
    /// The keys typed since `C-x (`, when a macro is being recorded.
    recording: Option<Vec<Key>>,
    /// The keys of the last finished macro, which `C-x e` plays.
    last: Vec<Key>,
    /// How deep a replay may nest. A macro that plays itself is a hang.
    depth: usize,
    /// The number `C-u` and the digit keys took, which repeats the next
    /// command. `None` is no argument, which is once.
    argument: Option<usize>,
    /// Whether `M--` made the argument negative.
    negative: bool,
    /// Whether digits are still arriving, so `C-3` starts a number and a
    /// digit after it adds to it.
    digits: bool,
    /// Whether a live search folds case, toggled by `M-c` in the query.
    search_folded: bool,
    /// Whether the last confirmed search keeps its matches highlighted.
    highlight: bool,
    /// Whether the last confirmed search folded case.
    last_folded: bool,
    /// Matches of the last query, reused while the draft and query hold still.
    match_cache: RefCell<MatchCache>,
    /// Character registers for `C-x r s` and `C-x r i`.
    registers: BTreeMap<char, String>,
    /// Bookmarks set with `C-x r m` and jumped to with `C-x r b`.
    bookmarks: BTreeMap<char, usize>,
    /// Point registers stored with `C-x r SPC` and jumped to with `C-x r j`.
    points: BTreeMap<char, usize>,
    /// The keys of the last command that wrote to the buffer, which `C-x z`
    /// plays back. Motions, undo and the repeat itself leave it alone.
    last_command: Vec<Key>,
    /// The keys of the command being typed: an argument or a `C-x` chord is
    /// still growing until its final key arrives.
    change: Vec<Key>,
    /// Whether `C-x z` is playing a command back, so its keys are neither a
    /// new command nor written into a macro recording at the same time.
    repeating: bool,
    /// The query being typed after `C-s`, `C-r`, `M-%` or `M-g`. A host reads
    /// it to draw the prompt; the editor owns it and never writes it to the
    /// draft.
    query: Option<Query>,
    /// Whether the live query is `M-g`'s line number rather than a search.
    goto: bool,
    /// Confirmed searches, oldest first, recalled with `M-p`/`M-n` inside a
    /// live query. `history_at` is the slot the next `M-p` steps back to.
    history: Vec<Query>,
    history_at: usize,
    /// Where the caret stood when the query began, for `C-g` to come back.
    query_origin: usize,
    /// A `C-x r t` string, held until enter writes it on every row.
    rectangle: Option<RectInsert>,
    /// A `M-%` substitution: which half the hand fills, whether it is now
    /// answering for each match, and the matches still to answer for.
    in_replacement: bool,
    replacing: bool,
    replace_spans: Vec<(usize, usize)>,
    replace_words: Vec<String>,
    /// The columns `M-q` folds to. The host owns the glass and reports its
    /// width; until then this is the conventional eighty.
    width: usize,
    /// Whether the open undo group is the run of self-inserting characters
    /// currently being typed, so the next one continues the same step.
    insert_group: bool,
}

/// How deep a replay may nest. A macro that plays itself is a hang, and a
/// stack the human did not ask for.
const REPLAY_LIMIT: usize = 32;

impl Default for Emacs {
    fn default() -> Self {
        Self {
            marks: Vec::new(),
            mark_at: 0,
            ring: KillRing::new(),
            yanked: None,
            killing: false,
            pending: None,
            marking_words: false,
            recording: None,
            last: Vec::new(),
            depth: 0,
            argument: None,
            negative: false,
            digits: false,
            search_folded: false,
            highlight: true,
            last_folded: false,
            match_cache: RefCell::new(MatchCache::default()),
            registers: BTreeMap::new(),
            bookmarks: BTreeMap::new(),
            points: BTreeMap::new(),
            last_command: Vec::new(),
            change: Vec::new(),
            repeating: false,
            query: None,
            goto: false,
            history: Vec::new(),
            history_at: 0,
            query_origin: 0,
            rectangle: None,
            in_replacement: false,
            replacing: false,
            replace_spans: Vec::new(),
            replace_words: Vec::new(),
            width: DEFAULT_WIDTH,
            insert_group: false,
        }
    }
}

impl Emacs {
    pub fn new() -> Self {
        Self::default()
    }

    /// How many columns `M-q` folds to. A host that knows its glass sets
    /// this; the default is eighty. Zero and one both mean one column.
    pub fn set_width(&mut self, width: usize) {
        self.width = width.max(1);
    }

    /// The width `M-q` fills, for a host that wants to report it.
    pub fn width(&self) -> usize {
        self.width
    }

    /// What the last kill took, for a host that wants to show it.
    pub fn killed(&self) -> &str {
        self.ring.newest().unwrap_or("")
    }

    /// The kills this editor remembers, newest first.
    pub fn ring(&self) -> &KillRing {
        &self.ring
    }

    /// Put words from outside the editor into the kill ring, so the next
    /// `C-y` yanks them exactly as it yanks a `C-w` or a `C-k`. The surface
    /// calls this for text it read off the system clipboard: the editor keeps
    /// owning how a yank lands, and a fresh feed starts a new ring entry
    /// rather than joining the last kill. `M-y` still walks back to that
    /// earlier kill, so the feed does not erase what was killed before.
    pub fn feed_words(&mut self, words: &str) {
        if !words.is_empty() {
            self.interrupt();
            self.ring.kill(words, false);
        }
    }

    /// Neither a run of kills nor a yank-pop walk survives another command.
    fn interrupt(&mut self) {
        self.killing = false;
        self.yanked = None;
        self.negative = false;
    }

    /// The query being typed, for a host that wants to draw its prompt.
    pub fn query(&self) -> Option<&Query> {
        self.query.as_ref()
    }

    fn matches_for(&self, buffer: &Buffer, text: &str, folded: bool) -> Vec<(usize, usize)> {
        let revision = buffer.revision();
        {
            let cache = self.match_cache.borrow();
            if cache.revision == Some(revision) && cache.text == text && cache.folded == folded {
                return cache.matches.clone();
            }
        }
        let chars: Vec<char> = buffer.text().chars().collect();
        let matches = Needle::of_with(text, folded).find_all(&chars);
        *self.match_cache.borrow_mut() = MatchCache {
            revision: Some(revision),
            text: text.to_string(),
            folded,
            matches: matches.clone(),
        };
        matches
    }

    /// The matches the host should paint: the live query while one is being
    /// typed, or the last confirmed search while highlighting is on.
    pub fn search_matches(&self, buffer: &Buffer) -> Vec<(usize, usize)> {
        if let Some(query) = &self.query {
            if query.is_empty() {
                return Vec::new();
            }
            return self.matches_for(buffer, query.text(), self.search_folded);
        }
        if !self.highlight {
            return Vec::new();
        }
        let Some(query) = self.history.last() else {
            return Vec::new();
        };
        if query.is_empty() {
            return Vec::new();
        }
        self.matches_for(buffer, query.text(), self.last_folded)
    }

    /// Every match of the live query in the draft, as character ranges. A host
    /// draws these under the caret's current match; an empty or invalid query
    /// finds nothing.
    pub fn query_matches(&self, buffer: &Buffer) -> Vec<(usize, usize)> {
        let Some(query) = self.query.as_ref() else {
            return Vec::new();
        };
        if query.is_empty() {
            return Vec::new();
        }
        self.matches_for(buffer, query.text(), self.search_folded)
    }

    /// Why the live query cannot be compiled, in words a host may print. A
    /// literal query has no error; only a refused `\v` pattern does.
    pub fn query_error(&self) -> Option<String> {
        let query = self.query.as_ref()?;
        let source = query.text().strip_prefix("\\v")?;
        Pattern::compile_with(source, self.search_folded)
            .err()
            .map(|error| error.to_string())
    }

    /// The prefix waiting for its finishing key, for a host that wants to
    /// say on screen that a chord is half done. `x` is `C-x`, `r` is
    /// `C-x r`, `g` is `M-g`, and `z` is `M-z`.
    pub fn pending(&self) -> Option<char> {
        self.pending
    }

    /// Answer one key. The wrapper keeps the keys of the last command that
    /// wrote to the buffer, so `C-x z` can do it again; keys arriving from a
    /// replay go straight to `handle_one` and never become a command of their
    /// own.
    pub fn handle(&mut self, key: Key, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if self.repeating || self.depth > 0 {
            return self.handle_tracked(key, buffer, map);
        }
        // A run of plain characters is one undo step, the way emacs
        // amalgamates consecutive self-insert commands. Every other command
        // is a step of its own.
        let typing = self.self_insert(key);
        if typing {
            if !self.insert_group {
                buffer.begin_group();
                self.insert_group = true;
            }
        } else {
            if self.insert_group {
                buffer.end_group();
                self.insert_group = false;
            }
            buffer.begin_group();
        }
        let outcome = self.handle_tracked(key, buffer, map);
        if !typing {
            buffer.end_group();
        }
        outcome
    }

    /// Whether this key falls through to inserting its own character: a plain
    /// character with no prompt, chord, mark command or argument waiting.
    fn self_insert(&self, key: Key) -> bool {
        !key.ctrl
            && !key.alt
            && matches!(key.code, Code::Char(_))
            && self.query.is_none()
            && self.rectangle.is_none()
            && self.pending.is_none()
            && !self.goto
            && self.argument.is_none()
    }

    fn handle_tracked(&mut self, key: Key, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        // A run of `M-@` extends one mark; arguments belong to the command.
        // Checked before the early returns so a query or a replay cannot
        // leave the next `M-@` extending a mark the hand has forgotten.
        if key != Key::ch('@').alt() && !self.argument_key(key) {
            self.marking_words = false;
        }
        if self.repeating || self.depth > 0 || self.query.is_some() || self.rectangle.is_some() {
            return self.handle_one(key, buffer, map);
        }
        let command = map.on(key);
        let before_rev = buffer.revision();
        let was_x = self.pending == Some('x');
        let outcome = self.handle_one(key, buffer, map);
        let changed = buffer.revision() != before_rev;
        self.track(key, changed, was_x, command, &outcome);
        outcome
    }

    /// Decide whether a key belongs to the command being typed and keep the
    /// keys when it finishes by writing to the buffer. A motion, an undo, a
    /// host command and the `C-x z` repeat itself leave the last command be.
    fn track(
        &mut self,
        key: Key,
        changed: bool,
        was_x: bool,
        command: Option<Command>,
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
        if self.pending.is_some() || self.argument_key(key) {
            self.change.push(key);
            return;
        }
        if matches!(command, Some(Command::Undo | Command::Redo)) {
            self.change.clear();
            return;
        }
        self.change.push(key);
        if changed {
            std::mem::swap(&mut self.last_command, &mut self.change);
        }
        self.change.clear();
    }

    fn handle_one(&mut self, key: Key, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if self.query.is_some() {
            return self.query_key(key, buffer);
        }
        if self.rectangle.is_some() {
            return self.rectangle_key(key, buffer);
        }
        if self.pending.is_some()
            && (key.code == Code::Escape || (key.ctrl && !key.alt && key.code == Code::Char('g')))
        {
            self.pending = None;
            self.interrupt();
            return Outcome::Handled;
        }
        if let Some(keys) = self.recording.as_mut() {
            keys.push(key);
        }
        if let Some(chord) = self.pending.take() {
            return match chord {
                'r' => self.rectangle_command(key, buffer),
                's' => self.copy_to_register(key, buffer),
                'i' => self.insert_register(key, buffer),
                'm' => self.set_bookmark(key, buffer),
                'b' => self.jump_map(key, buffer, true),
                'p' => self.store_point(key, buffer),
                'j' => self.jump_map(key, buffer, false),
                'z' => self.zap(key, buffer),
                'g' => {
                    if key.code == Code::Char('g') && !key.ctrl {
                        self.begin_goto(buffer)
                    } else if key.code == Code::Char('h') && !key.ctrl {
                        self.highlight = !self.highlight;
                        Outcome::Handled
                    } else {
                        Outcome::Ignored
                    }
                }
                _ => self.control_x(key, buffer, map),
            };
        }
        if key == Key::ch('x').ctrl() && map.on(key) != Some(Command::KillSelection) {
            self.pending = Some('x');
            return Outcome::Handled;
        }
        if key.code == Code::Char('g') && key.alt && !key.ctrl {
            self.interrupt();
            self.pending = Some('g');
            return Outcome::Handled;
        }
        if key == Key::ch('z').alt() {
            self.pending = Some('z');
            return Outcome::Handled;
        }
        if key.ctrl && key.alt && !key.shift {
            if let Code::Char(c @ ('f' | 'b' | 'k' | ' ')) = key.code {
                return self.expression(c, buffer);
            }
            if let Code::Char(c @ ('u' | 'd')) = key.code {
                let chars: Vec<char> = buffer.text().chars().collect();
                let at = buffer.caret();
                let to = if c == 'u' {
                    up_sexp(&chars, at)
                } else {
                    down_sexp(&chars, at)
                };
                return match to {
                    Some(to) if to != at => self.move_to(buffer, to),
                    _ => Outcome::Ignored,
                };
            }
            if key.code == Code::Char('t') {
                return self.transpose_sexps(buffer);
            }
            if let Code::Char(c @ ('s' | 'r')) = key.code {
                self.interrupt();
                return self.begin_regex_query(c == 'r', buffer);
            }
            if key.code == Code::Char('%') {
                self.interrupt();
                return self.begin_regex_replace(buffer);
            }
            if key.code == Code::Char('w') {
                self.killing = true;
                self.yanked = None;
                return Outcome::Handled;
            }
        }
        // `C-M-@` marks the balanced expression under the caret. The
        // buffer's vocabulary has no sexp, so this verb is the editor's.
        if key.ctrl && key.alt && key.code == Code::Char('@') {
            self.interrupt();
            return self.mark_sexp(buffer);
        }
        // C-s and C-r are the search entrance, read before the key table:
        // the table's C-r is undo, and that is not what it means in a query.
        if let Code::Char(c @ ('s' | 'r')) = key.code {
            if key.ctrl && !key.alt {
                self.interrupt();
                return self.begin_query(c == 'r', buffer);
            }
        }
        if let Some(outcome) = self.argument(key) {
            return outcome;
        }
        // `C-Space` plants a mark and keeps the old one for `C-u C-Space`
        // to walk back to. The count is spent on the walk, not on toggling.
        if key.ctrl && !key.alt && key.code == Code::Char(' ') {
            if self.argument.take().is_some() {
                self.digits = false;
                self.interrupt();
                return self.pop_mark(buffer);
            }
            return self.plant_mark(buffer);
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
                self.interrupt();
                buffer.insert(c.encode_utf8(&mut [0; 4]));
                Outcome::Handled
            }
            _ => Outcome::Ignored,
        }
    }

    /// `C-Space`: remember the mark being lifted, or the one being planted,
    /// then let the buffer toggle. The ring includes the live mark so a
    /// single `C-u C-Space` can already walk back to it.
    fn plant_mark(&mut self, buffer: &mut Buffer) -> Outcome {
        let at = buffer.mark().unwrap_or(buffer.caret());
        if self.marks.last() != Some(&at) {
            self.marks.push(at);
            if self.marks.len() > MARK_LIMIT {
                self.marks.remove(0);
            }
        }
        self.mark_at = self.marks.len();
        self.run(Command::Mark, buffer)
    }
    /// `C-u C-Space`: visit the next older mark. Repeated calls walk further
    /// back; the place being left becomes the mark, so `C-x C-x` still has
    /// two ends to trade.
    fn pop_mark(&mut self, buffer: &mut Buffer) -> Outcome {
        if self.mark_at == 0 {
            return Outcome::Ignored;
        }
        self.mark_at -= 1;
        let at = self.marks[self.mark_at];
        let from = buffer.caret();
        buffer.set_caret(at);
        buffer.set_mark(from);
        Outcome::Handled
    }
    /// The keys emacs answers that the buffer's vocabulary does not name:
    /// `M-u`, `M-l` and `M-c` turn a word's case over and step past it,
    /// `M-^` joins the line above, and the two `C-x` chords that take the
    /// whole draft or swap the ends of a mark.
    fn own(&mut self, key: Key, buffer: &mut Buffer) -> Option<Outcome> {
        if !key.alt || key.ctrl {
            return None;
        }
        let outcome = match key.code {
            Code::Char('m') if !key.shift => {
                self.count();
                let chars: Vec<char> = buffer.text().chars().collect();
                let mut at = buffer.caret();
                while at > 0 && chars[at - 1] != '\n' {
                    at -= 1;
                }
                while matches!(chars.get(at), Some(' ' | '\t')) {
                    at += 1;
                }
                Some(self.move_to(buffer, at))
            }
            Code::Char('@') if !key.shift => Some(self.mark_word(buffer)),
            Code::Char('h') if !key.shift => Some(self.mark_paragraph(buffer)),
            Code::Char('k') if !key.shift => return Some(self.kill_sentence(buffer)),
            Code::Char(c @ ('u' | 'l' | 'c')) if !key.shift => Some(self.case(c, buffer)),
            Code::Char(c @ ('a' | 'e')) if !key.shift => Some(self.move_sentence(c, buffer)),
            Code::Char(c @ ('{' | '}')) if !key.shift => Some(self.move_paragraph(c, buffer)),
            Code::Char('\\') if !key.shift => Some(self.join_space(buffer, "")),
            Code::Char(' ') if !key.shift => Some(self.join_space(buffer, " ")),
            Code::Char('q') if !key.shift => Some(self.fill_paragraph(buffer)),
            Code::Char('t') if !key.shift => Some(self.transpose_words(buffer)),
            Code::Char('^') => Some(self.join_up(buffer)),
            Code::Char('%') => Some(self.begin_replace(buffer)),
            _ => None,
        };
        if outcome.is_some() {
            self.interrupt();
        }
        outcome
    }

    fn argument_key(&self, key: Key) -> bool {
        is_argument_key(key)
            || (self.argument.is_some() && matches!(key.code, Code::Char('0'..='9')))
    }

    fn count(&mut self) -> usize {
        self.digits = false;
        self.negative = false;
        self.take_times()
    }

    fn take_times(&mut self) -> usize {
        self.digits = false;
        self.negative = false;
        self.argument.take().unwrap_or(1)
    }

    fn take_signed(&mut self) -> isize {
        let negative = std::mem::take(&mut self.negative);
        let count = self.count() as isize;
        if negative { -count } else { count }
    }

    fn move_to(&mut self, buffer: &mut Buffer, at: usize) -> Outcome {
        self.killing = false;
        self.yanked = None;
        let mark = buffer.mark();
        buffer.set_caret(at);
        if let Some(anchor) = mark {
            buffer.set_mark(anchor);
        }
        Outcome::Handled
    }

    /// Motion and kill start at point. Marking advances the other end of
    /// the region instead, leaving point ready for the next command.
    fn expression(&mut self, which: char, buffer: &mut Buffer) -> Outcome {
        let negative = std::mem::take(&mut self.negative);
        let count = self.count();
        let which = if negative {
            match which {
                'f' => 'b',
                'b' => 'f',
                other => other,
            }
        } else {
            which
        };
        self.yanked = None;
        if which != 'k' {
            self.killing = false;
        }
        let chars: Vec<char> = buffer.text().chars().collect();
        let from = if which == ' ' {
            buffer.mark().unwrap_or(buffer.caret())
        } else {
            buffer.caret()
        };
        let Some(to) = across_sexps(&chars, from, which == 'b', count) else {
            self.killing = false;
            return Outcome::Ignored;
        };
        match which {
            'k' => self.kill_to(buffer, to),
            ' ' => {
                buffer.set_mark(to);
                Outcome::Handled
            }
            _ => self.move_to(buffer, to),
        }
    }

    /// Find the last requested occurrence before making a single cut.
    fn zap(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        let count = self.count();
        self.yanked = None;
        let Code::Char(target) = key.code else {
            return self.missed_kill();
        };
        if key.ctrl || key.alt || count == 0 {
            return self.missed_kill();
        }
        let found = buffer
            .text()
            .chars()
            .enumerate()
            .skip(buffer.caret())
            .filter(|(_, c)| *c == target)
            .nth(count - 1);
        match found {
            Some((at, _)) => self.kill_to(buffer, at + 1),
            None => self.missed_kill(),
        }
    }

    /// `M-@`: put the mark where the caret is and walk to the end of the
    /// word there. Another `M-@` walks one more word without moving the
    /// mark, which is how a hand takes several words at once.
    fn mark_word(&mut self, buffer: &mut Buffer) -> Outcome {
        let chars: Vec<char> = buffer.text().chars().collect();
        let caret = buffer.caret();
        let mut end = caret;
        for _ in 0..self.count() {
            if end == chars.len() {
                break;
            }
            end = word_end(&chars, end);
        }
        if end == caret {
            return Outcome::Ignored;
        }
        // `set_caret` lifts a mark, so the anchor is read first and planted
        // again after the move. A run keeps the mark from its first stroke;
        // a fresh stroke anchors where the caret stood before it.
        let from = if self.marking_words {
            buffer.mark()
        } else {
            None
        }
        .unwrap_or(caret);
        buffer.set_caret(end);
        buffer.set_mark(from);
        self.marking_words = true;
        Outcome::Handled
    }

    /// `M-h`: mark the paragraph the caret sits in, from its first line to
    /// the break past its last, the same span `M-q` folds.
    fn mark_paragraph(&mut self, buffer: &mut Buffer) -> Outcome {
        let chars: Vec<char> = buffer.text().chars().collect();
        let (from, to) = paragraph_span(&chars, buffer.caret());
        if from == to {
            return Outcome::Ignored;
        }
        buffer.set_caret(to);
        buffer.set_mark(from);
        Outcome::Handled
    }

    /// `C-M-@`: mark the balanced pair under the caret, or the next one
    /// ahead. With no pair in the draft it marks a word instead, so the key
    /// always does the closest thing this editor has to an expression.
    fn mark_sexp(&mut self, buffer: &mut Buffer) -> Outcome {
        let chars: Vec<char> = buffer.text().chars().collect();
        let Some((from, to)) = sexp_span(&chars, buffer.caret()) else {
            return self.mark_word(buffer);
        };
        let count = self.count();
        if count == 0 {
            return Outcome::Ignored;
        }
        let Some(end) = across_sexps(&chars, to, false, count - 1) else {
            return Outcome::Ignored;
        };
        buffer.set_caret(end);
        buffer.set_mark(from);
        Outcome::Handled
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
        let times = self.take_times();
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

    /// `M-k` takes the same stretch a counted `M-e` would cross, in one
    /// cut so a single undo restores all the sentences.
    fn kill_sentence(&mut self, buffer: &mut Buffer) -> Outcome {
        let signed = self.take_signed();
        let times = signed.unsigned_abs().max(1);
        self.yanked = None;
        let chars: Vec<char> = buffer.text().chars().collect();
        let from = buffer.caret();
        if signed < 0 {
            let mut to = from;
            for _ in 0..times {
                if to == 0 {
                    break;
                }
                to = sentence_start(&chars, to);
                if to == 0 {
                    break;
                }
            }
            if to == from {
                return self.missed_kill();
            }
            let taken = buffer.cut(to, from);
            self.ring.record(taken, self.killing, true);
            self.killing = true;
            return Outcome::Handled;
        }
        let mut to = from;
        for _ in 0..times {
            if to == chars.len() {
                break;
            }
            to = sentence_end(&chars, to);
        }
        self.kill_to(buffer, to)
    }

    fn missed_kill(&mut self) -> Outcome {
        self.killing = false;
        Outcome::Ignored
    }

    fn kill_to(&mut self, buffer: &mut Buffer, to: usize) -> Outcome {
        let from = buffer.caret();
        if from == to {
            return self.missed_kill();
        }
        self.ring.record(buffer.cut(from, to), self.killing, false);
        self.killing = true;
        Outcome::Handled
    }

    /// `M-a` and `M-e`: the start and the end of the sentence the caret sits
    /// in. A count crosses that many sentences, the way an emacs argument
    /// repeats a motion.
    fn move_sentence(&mut self, which: char, buffer: &mut Buffer) -> Outcome {
        let signed = self.take_signed();
        let times = signed.unsigned_abs().max(1);
        let which = if signed < 0 {
            if which == 'a' { 'e' } else { 'a' }
        } else {
            which
        };
        let mut outcome = Outcome::Ignored;
        for _ in 0..times {
            let chars: Vec<char> = buffer.text().chars().collect();
            let at = buffer.caret();
            let to = if which == 'a' {
                sentence_start(&chars, at)
            } else {
                sentence_end(&chars, at)
            };
            if to != at {
                outcome = Outcome::Handled;
            }
            buffer.set_caret(to);
        }
        outcome
    }

    /// `M-{` and `M-}`: the first line of the previous and next paragraph,
    /// their blank runs skipped. An emacs argument crosses that many.
    fn move_paragraph(&mut self, which: char, buffer: &mut Buffer) -> Outcome {
        let signed = self.take_signed();
        let times = signed.unsigned_abs().max(1);
        let which = if signed < 0 {
            if which == '{' { '}' } else { '{' }
        } else {
            which
        };
        let mut outcome = Outcome::Ignored;
        for _ in 0..times {
            let chars: Vec<char> = buffer.text().chars().collect();
            let at = buffer.caret();
            let to = if which == '{' {
                paragraph_backward(&chars, at)
            } else {
                paragraph_forward(&chars, at)
            };
            if to != at {
                outcome = Outcome::Handled;
            }
            buffer.set_caret(to);
        }
        outcome
    }

    /// `M-\` takes the horizontal space around the caret away; `M-SPC` leaves
    /// one blank in its place. Only spaces and tabs on the caret's line are
    /// touched, so a line break is never joined. With no space to act on the
    /// command does nothing.
    fn join_space(&mut self, buffer: &mut Buffer, replacement: &str) -> Outcome {
        let chars: Vec<char> = buffer.text().chars().collect();
        let caret = buffer.caret().min(chars.len());
        let is_blank = |c: char| c == ' ' || c == '\t';
        let mut from = caret;
        while from > 0 && is_blank(chars[from - 1]) {
            from -= 1;
        }
        let mut to = caret;
        while to < chars.len() && is_blank(chars[to]) {
            to += 1;
        }
        if from == to {
            return Outcome::Ignored;
        }
        buffer.cut(from, to);
        buffer.set_caret(from);
        buffer.insert(replacement);
        buffer.set_caret(from + replacement.chars().count());
        Outcome::Handled
    }

    /// `M-q`: fold the words of the caret's paragraph into lines that fit the
    /// host's width. With a count, fill that many paragraphs downward. Each
    /// fill is one edit -- one step of the buffer's undo -- and leaves the
    /// caret on the first word past its indent.
    fn fill_paragraph(&mut self, buffer: &mut Buffer) -> Outcome {
        let times = self.take_times();
        let mut caret = buffer.caret();
        let mut outcome = Outcome::Ignored;
        for step in 0..times {
            let chars: Vec<char> = buffer.text().chars().collect();
            if chars.is_empty() {
                break;
            }
            let (from, mut to) = paragraph_span(&chars, caret.min(chars.len().saturating_sub(1)));
            // The span's break is its right boundary; folding it away would
            // glue the next paragraph onto this one.
            while to > from && chars.get(to - 1) == Some(&'\n') {
                to -= 1;
            }
            if from >= to {
                break;
            }
            let Some(filled) = reflow(&chars[from..to], self.width) else {
                break;
            };
            let indent = filled.chars().take_while(|c| c.is_whitespace()).count();
            let landing = from + indent.min(filled.chars().count());
            if filled != chars[from..to].iter().collect::<String>() {
                buffer.set_caret(to);
                buffer.set_mark(from);
                buffer.insert(&filled);
            }
            // The caret rests on the first word of the paragraph just filled.
            // To fill the next one, step over this paragraph and its blank
            // run to the first non-blank line beyond.
            if step + 1 < times {
                // Walk past this paragraph to the next non-blank character.
                let chars: Vec<char> = buffer.text().chars().collect();
                caret = (from + filled.chars().count()).min(chars.len());
                while caret < chars.len() && chars[caret] != '\n' {
                    caret += 1;
                }
                caret = (caret + 1).min(chars.len());
                while caret < chars.len() && chars[caret] == '\n' {
                    caret += 1;
                }
                caret = caret.min(chars.len().saturating_sub(1));
            } else {
                caret = landing;
            }
            outcome = Outcome::Handled;
        }
        buffer.set_caret(caret);
        outcome
    }

    /// `M-t`: the word at or after the caret trades places with the next one.
    /// The blanks between them stay where they are, and the caret follows the
    /// word that moved into the second place.
    fn transpose_words(&mut self, buffer: &mut Buffer) -> Outcome {
        let times = self.take_times();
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
        while from > 0
            && (chars[from - 1] == '\n' || chars[from - 1] == ' ' || chars[from - 1] == '\t')
        {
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
        // Repeat continues the previous command, including a run of kills.
        if key.code != Code::Char('z') {
            self.interrupt();
        }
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
            // `C-x u` is emacs's other undo door. It takes the same count
            // `C-/` does, so a hand that learned either keeps both.
            Code::Char('u') | Code::Char('U') => self.run(Command::Undo, buffer),
            Code::Char('z') => self.repeat_command(buffer, map),
            Code::Char('h') | Code::Char('H') => {
                // The whole draft, from its first letter to its last.
                buffer.set_caret(0);
                buffer.set_mark(0);
                buffer.last();
                Outcome::Handled
            }
            // The letter after `C-x` carries no Ctrl of its own: the prefix
            // already said "command", and the other entries in this table
            // never asked for a second modifier. A held Ctrl still works, so
            // the way emacs writes these chords reads the same here.
            Code::Char('x') | Code::Char('X') => {
                // C-x C-x: the caret and the mark trade places, which is how a
                // hand goes back to what it marked.
                let mark = buffer.mark().unwrap_or(buffer.caret());
                let caret = buffer.caret();
                buffer.set_caret(mark);
                buffer.set_mark(caret);
                Outcome::Handled
            }
            Code::Char('t') | Code::Char('T') => self.transpose_lines(buffer),
            Code::Char('o') | Code::Char('O') => self.delete_blank_lines(buffer),
            // `C-x r` is emacs's rectangle prefix; the third key says whether
            // to delete, kill, or write a string on every row.
            Code::Char('r') | Code::Char('R') => {
                self.pending = Some('r');
                Outcome::Handled
            }
            _ => Outcome::Ignored,
        }
    }

    /// `C-x C-o`: collapse the blank lines around the caret. On a blank line
    /// the whole blank run goes; on a text line the blank run just below it.
    fn delete_blank_lines(&mut self, buffer: &mut Buffer) -> Outcome {
        let chars: Vec<char> = buffer.text().chars().collect();
        if chars.is_empty() {
            return Outcome::Ignored;
        }
        let caret = buffer.caret().min(chars.len());
        let (line_start, line_end) = buffer.line_range(caret);
        let content_end = if line_end > line_start && chars.get(line_end - 1) == Some(&'\n') {
            line_end - 1
        } else {
            line_end
        };
        let blank = |start: usize, end: usize| -> bool {
            chars
                .get(start..end)
                .is_some_and(|line| line.iter().all(|c| c.is_whitespace()))
        };
        let on_blank = blank(line_start, content_end);
        let mut from = line_start;
        let mut to = line_end;
        if on_blank {
            while from > 0 {
                let prev_end = from - 1;
                let mut prev_start = prev_end;
                while prev_start > 0 && chars[prev_start - 1] != '\n' {
                    prev_start -= 1;
                }
                if blank(prev_start, prev_end) {
                    from = prev_start;
                } else {
                    break;
                }
            }
        } else {
            from = line_end;
            to = line_end;
        }
        while to < chars.len() {
            let mut line_stop = to;
            while line_stop < chars.len() && chars[line_stop] != '\n' {
                line_stop += 1;
            }
            if !blank(to, line_stop) {
                break;
            }
            to = (line_stop + 1).min(chars.len());
        }
        if from >= to {
            return Outcome::Ignored;
        }
        buffer.cut(from, to);
        buffer.set_caret(from.min(buffer.len_chars()));
        Outcome::Handled
    }

    /// The third key of `C-x r`: delete or kill the columns, write a string
    /// on every row, or put the last killed rectangle back at the caret.
    fn rectangle_command(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        if key.ctrl || key.alt {
            return Outcome::Ignored;
        }
        match key.code {
            Code::Char('d') | Code::Char('D') => self.cut_rectangle(buffer, false),
            Code::Char('k') | Code::Char('K') => self.cut_rectangle(buffer, true),
            Code::Char('t') | Code::Char('T') => self.begin_rect_insert(buffer, false),
            Code::Char('N') => self.begin_rect_insert(buffer, true),
            Code::Char('o') | Code::Char('O') => self.open_rectangle(buffer),
            Code::Char('s') | Code::Char('S') => {
                self.pending = Some('s');
                Outcome::Handled
            }
            Code::Char('i') | Code::Char('I') => {
                self.pending = Some('i');
                Outcome::Handled
            }
            Code::Char('m') | Code::Char('M') => {
                self.pending = Some('m');
                Outcome::Handled
            }
            Code::Char('b') | Code::Char('B') => {
                self.pending = Some('b');
                Outcome::Handled
            }
            Code::Char(' ') => {
                self.pending = Some('p');
                Outcome::Handled
            }
            Code::Char('j') | Code::Char('J') => {
                self.pending = Some('j');
                Outcome::Handled
            }
            Code::Char('y') | Code::Char('Y') => self.yank_rectangle(buffer),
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

    /// `C-x r y`: put the last killed rectangle back, one row per line,
    /// starting at the caret's column. A kill stored the rows joined with
    /// breaks, so splitting that entry gives the rows in draft order. Lines
    /// past the end of the draft are left alone rather than grown.
    fn yank_rectangle(&mut self, buffer: &mut Buffer) -> Outcome {
        let Some(words) = self.ring.newest().map(str::to_string) else {
            return Outcome::Ignored;
        };
        let rows: Vec<&str> = words.split('\n').collect();
        let chars: Vec<char> = buffer.text().chars().collect();
        let (first_line, first_col) = line_column(&chars, buffer.caret());
        // Work on the line starts from the original draft: writing a row only
        // lengthens its own line, so the other rows' starts stay put.
        let targets: Vec<(usize, &str)> = rows
            .iter()
            .enumerate()
            .filter_map(|(offset, row)| {
                let line = first_line + offset;
                let (start, end) = line_bounds(&chars, line)?;
                Some(((start + first_col).min(end), *row))
            })
            .collect();
        if targets.is_empty() {
            return Outcome::Ignored;
        }
        // Descending, so a write on a lower line cannot move an upper one.
        let mut caret = buffer.caret();
        for (at, row) in targets.into_iter().rev() {
            buffer.set_caret(at);
            buffer.insert(row);
            caret = at + row.chars().count();
        }
        buffer.set_caret(caret);
        self.killing = false;
        self.yanked = None;
        Outcome::Handled
    }

    /// `C-x r t`: hold the string until enter, so an escape throws it away
    /// just as it would throw away a minibuffer answer.
    fn begin_rect_insert(&mut self, buffer: &mut Buffer, number: bool) -> Outcome {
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
            prompt: if number {
                "Number rectangle: "
            } else {
                "String rectangle: "
            },
            number,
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
                if rect.number && !c.is_ascii_digit() {
                    return Outcome::Ignored;
                }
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
        let RectInsert {
            positions,
            text,
            number,
            ..
        } = rect;
        let mut caret = buffer.caret();
        if number {
            let start = text.trim().parse::<usize>().unwrap_or(1);
            let rows = positions.len();
            for (index, at) in positions.into_iter().enumerate() {
                let value = start + (rows - 1 - index);
                let body = value.to_string();
                buffer.set_caret(at);
                buffer.insert(&body);
                caret = at + body.chars().count();
            }
        } else {
            for at in positions {
                buffer.set_caret(at);
                buffer.insert(&text);
                caret = at + text.chars().count();
            }
        }
        buffer.set_caret(caret);
        Outcome::Handled
    }

    /// `C-x r o`: fill the marked columns with blanks on every row.
    fn open_rectangle(&mut self, buffer: &mut Buffer) -> Outcome {
        let Some((first_line, last_line, first_col, last_col)) = rectangle_geometry(buffer) else {
            return Outcome::Ignored;
        };
        let chars: Vec<char> = buffer.text().chars().collect();
        let width = last_col + 1 - first_col;
        let blanks = " ".repeat(width);
        let mut targets = Vec::new();
        for line in (first_line..=last_line).rev() {
            let Some((start, end)) = line_bounds(&chars, line) else {
                continue;
            };
            targets.push((start + first_col).min(end));
        }
        for at in targets {
            buffer.set_caret(at);
            buffer.insert(&blanks);
        }
        buffer.clear_mark();
        Outcome::Handled
    }

    /// `C-x r s{reg}`: copy the marked region into a character register.
    fn copy_to_register(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        let Code::Char(name) = key.code else {
            return Outcome::Ignored;
        };
        if key.ctrl || key.alt {
            return Outcome::Ignored;
        }
        let Some((from, to)) = buffer.selection() else {
            return Outcome::Ignored;
        };
        let chars: Vec<char> = buffer.text().chars().collect();
        let words: String = chars[from..to].iter().collect();
        self.registers.insert(name, words);
        Outcome::Handled
    }

    /// `C-x r i{reg}`: put a character register's words at the caret.
    fn insert_register(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        let Code::Char(name) = key.code else {
            return Outcome::Ignored;
        };
        if key.ctrl || key.alt {
            return Outcome::Ignored;
        }
        let Some(words) = self.registers.get(&name).cloned() else {
            return Outcome::Ignored;
        };
        buffer.insert(&words);
        Outcome::Handled
    }

    /// `C-M-t`: trade the expression before the caret with the one after it.
    fn transpose_sexps(&mut self, buffer: &mut Buffer) -> Outcome {
        let chars: Vec<char> = buffer.text().chars().collect();
        let caret = buffer.caret();
        let mut left_end = caret;
        while left_end > 0 && chars[left_end - 1].is_whitespace() {
            left_end -= 1;
        }
        let Some(left_start) = across_sexps(&chars, left_end, true, 1) else {
            return Outcome::Ignored;
        };
        let mut right_start = caret;
        while right_start < chars.len() && chars[right_start].is_whitespace() {
            right_start += 1;
        }
        let Some(right_end) = across_sexps(&chars, right_start, false, 1) else {
            return Outcome::Ignored;
        };
        if left_start >= left_end || right_start >= right_end {
            return Outcome::Ignored;
        }
        let left: String = chars[left_start..left_end].iter().collect();
        let middle: String = chars[left_end..right_start].iter().collect();
        let right: String = chars[right_start..right_end].iter().collect();
        let turned = format!("{right}{middle}{left}");
        let landing = left_start + right.chars().count() + middle.chars().count();
        buffer.cut(left_start, right_end);
        buffer.set_caret(left_start);
        buffer.insert(&turned);
        buffer.set_caret(landing);
        Outcome::Handled
    }

    fn register_name(key: Key) -> Option<char> {
        if key.ctrl || key.alt {
            return None;
        }
        match key.code {
            Code::Char(name) => Some(name),
            _ => None,
        }
    }

    fn set_bookmark(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        let Some(name) = Self::register_name(key) else {
            return Outcome::Ignored;
        };
        self.bookmarks.insert(name, buffer.caret());
        Outcome::Handled
    }

    fn jump_map(&mut self, key: Key, buffer: &mut Buffer, bookmark: bool) -> Outcome {
        let Some(name) = Self::register_name(key) else {
            return Outcome::Ignored;
        };
        let at = if bookmark {
            self.bookmarks.get(&name).copied()
        } else {
            self.points.get(&name).copied()
        };
        match at {
            Some(at) => self.move_to(buffer, at.min(buffer.len_chars())),
            None => Outcome::Ignored,
        }
    }

    fn store_point(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        let Some(name) = Self::register_name(key) else {
            return Outcome::Ignored;
        };
        self.points.insert(name, buffer.caret());
        Outcome::Handled
    }

    /// The rectangle prompt being typed, for a host that draws it.
    pub fn rect_input(&self) -> Option<String> {
        self.rectangle
            .as_ref()
            .map(|rect| format!("{}{}", rect.prompt, rect.text))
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
            Code::Char('-') if key.alt && !key.ctrl => {
                self.negative = true;
                if self.argument.is_none() {
                    self.argument = Some(1);
                }
                self.digits = false;
                Some(Outcome::Handled)
            }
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
        self.search_folded = false;
        self.query = Some(Query::new(
            if backward {
                "I-search backward: "
            } else {
                "I-search: "
            },
            backward,
        ));
        self.query_origin = buffer.caret();
        self.history_at = self.history.len();
        Outcome::Handled
    }

    /// `C-M-s` and `C-M-r`: regexp incremental search. The shared lite dialect
    /// is entered with the same `\v` prefix a typed search uses, so the prompt
    /// and the match engine agree on one spelling.
    fn begin_regex_query(&mut self, backward: bool, buffer: &mut Buffer) -> Outcome {
        self.search_folded = false;
        let mut query = Query::new(
            if backward {
                "Regexp I-search backward: "
            } else {
                "Regexp I-search: "
            },
            backward,
        );
        query.push('\\');
        query.push('v');
        self.query = Some(query);
        self.query_origin = buffer.caret();
        self.history_at = self.history.len();
        Outcome::Handled
    }

    /// `C-M-%`: regexp query-replace, the same two halves as `M-%` with the
    /// lite dialect already switched on.
    fn begin_regex_replace(&mut self, buffer: &mut Buffer) -> Outcome {
        self.search_folded = false;
        let mut query = Query::new_replace("Query replace regexp: ", false);
        query.push('\\');
        query.push('v');
        self.query = Some(query);
        self.query_origin = buffer.caret();
        self.in_replacement = false;
        self.replacing = false;
        self.replace_spans.clear();
        self.replace_words.clear();
        Outcome::Handled
    }

    /// `M-g M-g` (or `M-g g`): ask for a line number. A `C-u` number before
    /// the chord is already in the prompt, so it can be accepted with enter.
    fn begin_goto(&mut self, buffer: &mut Buffer) -> Outcome {
        let mut query = Query::new("Goto line: ", false);
        if let Some(line) = self.argument.take() {
            for c in line.to_string().chars() {
                query.push(c);
            }
        }
        self.digits = false;
        self.query = Some(query);
        self.goto = true;
        self.query_origin = buffer.caret();
        Outcome::Handled
    }

    /// One key in the line prompt. Only digits belong there: enter jumps,
    /// while `C-g` and escape bring the hand back without moving it.
    fn goto_key(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        match key.code {
            Code::Enter => {
                let Some(query) = self.query.take() else {
                    return Outcome::Ignored;
                };
                self.goto = false;
                let line = query.text();
                if line.is_empty() || !line.bytes().all(|b| b.is_ascii_digit()) {
                    return Outcome::Ignored;
                }
                self.goto_line(line.parse::<usize>().unwrap_or(usize::MAX), buffer)
            }
            Code::Char('g') if key.ctrl && !key.alt => self.cancel_goto(buffer),
            Code::Escape => self.cancel_goto(buffer),
            Code::Backspace => {
                self.query.as_mut().expect("a query is live").pop();
                Outcome::Handled
            }
            Code::Char(c) if !key.ctrl && !key.alt && c.is_ascii_digit() => {
                self.query.as_mut().expect("a query is live").push(c);
                Outcome::Handled
            }
            _ => Outcome::Ignored,
        }
    }

    fn cancel_goto(&mut self, buffer: &mut Buffer) -> Outcome {
        self.query = None;
        self.goto = false;
        buffer.set_caret(self.query_origin);
        Outcome::Handled
    }

    /// Put the caret on the first character of a line, counted from one.
    /// A number past the end is no move, the same as an empty or bad number.
    fn goto_line(&mut self, line: usize, buffer: &mut Buffer) -> Outcome {
        let chars: Vec<char> = buffer.text().chars().collect();
        let target = line.saturating_sub(1);
        let mut seen = 0;
        let mut start = 0;
        for (at, c) in chars.iter().enumerate() {
            if seen == target {
                start = at;
                break;
            }
            if *c == '\n' {
                seen += 1;
                start = at + 1;
                if seen == target {
                    break;
                }
            }
        }
        if seen != target {
            return Outcome::Ignored;
        }
        buffer.set_caret(start.min(chars.len()));
        buffer.clear_mark();
        Outcome::Handled
    }

    /// `M-%`: replace matches one at a time. The two halves are typed like a
    /// search with `/` between them; then each match is answered for.
    fn begin_replace(&mut self, buffer: &mut Buffer) -> Outcome {
        self.search_folded = false;
        self.query = Some(Query::new_replace("Query replace: ", false));
        self.query_origin = buffer.caret();
        self.in_replacement = false;
        self.replacing = false;
        self.replace_spans.clear();
        self.replace_words.clear();
        Outcome::Handled
    }

    /// One key in a substitution. Before enter the two halves are filled in;
    /// after it each match waits for y, n, ! or q. C-g and escape call the
    /// whole thing off and bring the hand back to where it began.
    fn replace_key(&mut self, key: Key, buffer: &mut Buffer) -> Outcome {
        if self.replacing {
            return self.answer_replace(key, buffer);
        }
        if key.alt && !key.ctrl && !self.in_replacement {
            match key.code {
                Code::Char('r') => {
                    let query = self.query.as_mut().expect("a query is live");
                    let text = query.text().to_string();
                    let changed = match text.strip_prefix("\\v") {
                        Some(rest) => rest.to_string(),
                        None => format!("\\v{text}"),
                    };
                    for _ in 0..text.chars().count() {
                        query.pop();
                    }
                    for c in changed.chars() {
                        query.push(c);
                    }
                    let regexp = query.text().starts_with("\\v");
                    query.set_prompt(if regexp {
                        "Query replace regexp: "
                    } else {
                        "Query replace: "
                    });
                    return self.search_query(buffer);
                }
                Code::Char('c') => {
                    self.search_folded = !self.search_folded;
                    return self.search_query(buffer);
                }
                _ => {}
            }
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
        if query.text().is_empty() {
            return self.finish_replace(buffer);
        }
        let needle = Needle::of_with(query.text(), self.search_folded);
        let replacement = query.replacement().unwrap_or("").to_string();
        let chars: Vec<char> = buffer.text().chars().collect();
        let matches = needle.find_matches(&chars);
        if matches.is_empty() {
            return self.finish_replace(buffer);
        }
        self.replace_spans = matches.iter().map(PatternMatch::range).collect();
        self.replace_words = matches
            .iter()
            .map(|found| expand_replacement(&replacement, &chars, found, ReplacementStyle::Emacs))
            .collect();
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
        if answer == '!' {
            let all: Vec<((usize, usize), String)> = self
                .replace_spans
                .iter()
                .copied()
                .zip(self.replace_words.iter().cloned())
                .collect();
            // Back to front: an earlier write cannot move a later range.
            for ((start, end), word) in all.into_iter().rev() {
                buffer.cut(start, end);
                buffer.set_caret(start);
                buffer.insert(&word);
            }
            return self.finish_replace(buffer);
        }
        self.replace_spans.remove(0);
        let replacement = if self.replace_words.is_empty() {
            String::new()
        } else {
            self.replace_words.remove(0)
        };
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
        self.replace_words.clear();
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
        if self.goto {
            return self.goto_key(key, buffer);
        }
        if self
            .query
            .as_ref()
            .is_some_and(|q| q.replacement().is_some())
        {
            return self.replace_key(key, buffer);
        }
        if let Code::Char(c @ ('s' | 'r')) = key.code {
            if key.ctrl && !key.alt {
                let same = (c == 's') == !self.query.as_ref().expect("query is live").backward();
                return self.step_query(same, buffer);
            }
        }
        match key.code {
            Code::Char('r') if key.alt && !key.ctrl => {
                let query = self.query.as_mut().expect("a query is live");
                let text = query.text().to_string();
                let changed = match text.strip_prefix("\\v") {
                    Some(rest) => rest.to_string(),
                    None => format!("\\v{text}"),
                };
                for _ in 0..text.chars().count() {
                    query.pop();
                }
                for c in changed.chars() {
                    query.push(c);
                }
                let regexp = query.text().starts_with("\\v");
                let backward = query.backward();
                query.set_prompt(match (regexp, backward) {
                    (true, true) => "Regexp I-search backward: ",
                    (true, false) => "Regexp I-search: ",
                    (false, true) => "I-search backward: ",
                    (false, false) => "I-search: ",
                });
                return self.search_query(buffer);
            }
            Code::Char('c') if key.alt && !key.ctrl => {
                self.search_folded = !self.search_folded;
                return self.search_query(buffer);
            }
            Code::Enter => {
                if let Some(query) = self.query.take() {
                    if !query.text().is_empty() {
                        self.highlight = true;
                        self.last_folded = self.search_folded;
                        if self.history.last() != Some(&query) {
                            self.history.push(query);
                            if self.history.len() > QUERY_LIMIT {
                                self.history.remove(0);
                            }
                        }
                    }
                }
                buffer.clear_mark();
                return Outcome::Handled;
            }
            Code::Char('p') if key.alt && !key.ctrl => return self.recall_query(true, buffer),
            Code::Char('n') if key.alt && !key.ctrl => return self.recall_query(false, buffer),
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

    /// `M-p` and `M-n` walk confirmed searches inside a live `C-s`/`C-r`.
    /// The recalled text replaces what was typed; the query keeps its own
    /// prompt and direction, so recalling inside a backward search still
    /// searches backward. Stepping past the newest clears the text.
    fn recall_query(&mut self, older: bool, buffer: &mut Buffer) -> Outcome {
        if self.history.is_empty() {
            return Outcome::Ignored;
        }
        if older {
            if self.history_at == 0 {
                return Outcome::Ignored;
            }
            self.history_at -= 1;
        } else {
            if self.history_at == self.history.len() {
                return Outcome::Ignored;
            }
            self.history_at += 1;
        }
        let query = self.query.as_mut().expect("a query is live");
        while !query.is_empty() {
            query.pop();
        }
        if self.history_at < self.history.len() {
            for c in self.history[self.history_at].text().chars() {
                query.push(c);
            }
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
        let needle = Needle::of_with(query.text(), self.search_folded);
        let Some((from, to)) = needle.find(&chars, self.query_origin, query.backward()) else {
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
        let needle = Needle::of_with(query.text(), self.search_folded);
        let caret = buffer.caret();
        let from = if backward { caret } else { caret + 1 };
        let Some((start, to)) = needle.find(&chars, from, backward) else {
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
        // A fresh count replaces the whole prefix, including bare digits
        // after C-u. A digit typed on its own is still a writing command.
        let mut keys = self.last_command.as_slice();
        if self.argument.is_some() && is_argument_key(keys[0]) {
            while keys.len() > 1 && self.argument_key(keys[0]) {
                keys = &keys[1..];
            }
        }
        let keys = keys.to_vec();
        self.repeating = true;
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
        let negative = std::mem::take(&mut self.negative);
        let argument = self.argument.take();
        let times = argument.unwrap_or(1);
        self.digits = false;
        let command = if negative {
            match command {
                Command::Left => Command::Right,
                Command::Right => Command::Left,
                Command::Up => Command::Down,
                Command::Down => Command::Up,
                Command::WordLeft => Command::WordRight,
                Command::WordRight => Command::WordLeft,
                Command::LineStart => Command::LineEnd,
                Command::LineEnd => Command::LineStart,
                Command::Start => Command::End,
                Command::End => Command::Start,
                Command::KillWordForward => Command::KillWordBackward,
                Command::KillWordBackward => Command::KillWordForward,
                other => other,
            }
        } else {
            command
        };
        // `M-<` and `M->` are the two motions where emacs reads a number as a
        // fraction of the draft rather than a repeat count: N puts the caret
        // N/10 of the way from that end. A bare `C-u` is four, so `C-u M->`
        // lands at six tenths and `C-u 1 M->` at nine. Repeating `last()` four
        // times would just land at the end, which is the point of the split.
        if let Some(n) = argument {
            match command {
                Command::Start => {
                    let length = buffer.len_chars();
                    let at = (length.saturating_mul(n) / 10).min(length);
                    return self.move_to(buffer, at);
                }
                Command::End => {
                    let length = buffer.len_chars();
                    let back = (length.saturating_mul(n) / 10).min(length);
                    return self.move_to(buffer, length - back);
                }
                _ => {}
            }
        }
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
            Command::Submit | Command::Leave => {
                self.interrupt();
                Outcome::Host(command)
            }
            // `C-g` is emacs's `keyboard-quit`, and the first thing it does is
            // drop the mark: a `C-Space` or `M-@` set a moment ago must not
            // still be standing for the next kill. The quit itself stays the
            // host's to answer, as it did before.
            Command::Cancel => {
                self.interrupt();
                buffer.clear_mark();
                self.marking_words = false;
                Outcome::Host(command)
            }
            // `C-l` leaves the words and the caret exactly where they are.
            // It is the host's screen that moves; this editor only names it.
            Command::Recenter => Outcome::Host(command),
            Command::Yank | Command::YankPop => {
                self.killing = false;
                let words = if command == Command::YankPop {
                    let Some((from, to)) = self.yanked.take() else {
                        return Outcome::Ignored;
                    };
                    if buffer.caret() != to || buffer.mark().is_some() {
                        return Outcome::Ignored;
                    }
                    let Some(words) = self.ring.back() else {
                        return Outcome::Ignored;
                    };
                    // Replace in one edit so undo restores the previous yank.
                    buffer.set_mark(from);
                    words
                } else if let Some(words) = self.ring.yank() {
                    words
                } else {
                    return Outcome::Ignored;
                };
                let from = buffer
                    .selection()
                    .map_or(buffer.caret(), |(start, _)| start);
                buffer.insert(words);
                self.yanked = Some((from, buffer.caret()));
                Outcome::Handled
            }
            other => {
                self.yanked = None;
                let point = buffer.caret();
                let mut taken = String::new();
                let outcome =
                    pearl_text::execute(other, buffer, &mut taken).unwrap_or(Outcome::Ignored);
                // A copy fills the ring like a kill but does not join the
                // command before it: two `M-w` are two things remembered,
                // and a `C-k` after a copy starts its own entry.
                let killed = is_kill(other) && !taken.is_empty();
                if fills_ring(other) && !taken.is_empty() {
                    self.ring
                        .record(taken, self.killing && killed, buffer.caret() < point);
                }
                self.killing = killed;
                outcome
            }
        }
    }
}
