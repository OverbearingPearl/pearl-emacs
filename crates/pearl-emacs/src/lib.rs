//! emacs --- the keys a person writing prose reaches for without looking,
//! as a state machine.
//!
//! It is not the whole of Emacs and does not pretend to be: motions, kills,
//! the mark, and one undo. What it is, is complete about the difference
//! between an editor and a text field: `C-k` kills into a ring the same
//! editor puts back with `C-y`, `C-Space` plants a mark the next kill takes,
//! and `C-/` walks the undo stack the buffer keeps, with `M-_` to put back
//! what an undo took away.
//!
//! `C-x (` begins a keyboard macro, `C-x )` ends it, and `C-x e` plays it
//! back. A macro is the keys, not the commands, so it replays through the
//! same door the hand came in by -- and a replay stops where a key produces
//! a command meant for the host, because a macro that submits a task is a
//! task nobody asked for.
//!
//! The key table is the host's to rewrite. `pearl_emacs::map()` is a default,
//! not a law: bind `⏎` to [`Command::Submit`] and the editor hands that key
//! back to the host instead of editing.

use pearl_text::{Buffer, Code, Command, Encoding, Key, KeyMap, Outcome, Unreachable};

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

    /// Answer one key. `map` is consulted first, so a host's rebinding wins
    /// over the default; a printable character the table says nothing about
    /// is text, which is what makes `C-a` a motion and `a` a letter.
    pub fn handle(&mut self, key: Key, buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if let Some(keys) = self.recording.as_mut() {
            keys.push(key);
        }
        if self.pending.take() == Some('x') {
            return self.control_x(key, buffer, map);
        }
        if key.code == Code::Char('x') && key.ctrl && !key.alt {
            self.pending = Some('x');
            return Outcome::Handled;
        }
        if let Some(outcome) = self.argument(key) {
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
            _ => Outcome::Ignored,
        }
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

    fn replay(&mut self, keys: &[Key], buffer: &mut Buffer, map: &KeyMap) -> Outcome {
        if self.depth >= REPLAY_LIMIT {
            return Outcome::Ignored;
        }
        self.depth += 1;
        let mut outcome = Outcome::Ignored;
        for key in keys {
            outcome = self.handle(*key, buffer, map);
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
    map().unreachable(encoding)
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
        ("C-/", "undo"),
        ("M-_", "put back what undo took"),
        ("C-x (|C-x )", "begin and end a keyboard macro"),
        ("C-x e", "play the last keyboard macro"),
        ("C-Space", "plant the mark"),
        (
            "C-j",
            "break the line, where the terminal tells it from C-m",
        ),
        ("Tab|Esc", "leave the words, and put them down"),
    ]
}
