//! The kill ring: words taken by a kill, and where a yank has walked to.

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
