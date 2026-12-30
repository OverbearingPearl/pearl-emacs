//! Oracle stories: the same draft, caret and keys in real emacs and in this
//! editor. A machine without emacs skips them rather than failing.

use pearl_emacs::{Emacs, map};
use pearl_text::{Buffer, Key};
use std::process::Command;
use std::sync::atomic::{AtomicUsize, Ordering};

static NEXT: AtomicUsize = AtomicUsize::new(0);

struct Outcome {
    text: String,
    caret: usize,
}

fn lisp_string(text: &str) -> String {
    let mut out = String::from("\"");
    for c in text.chars() {
        match c {
            '\\' => out.push_str("\\\\"),
            '"' => out.push_str("\\\""),
            '\n' => out.push_str("\\n"),
            '\t' => out.push_str("\\t"),
            other => out.push(other),
        }
    }
    out.push('"');
    out
}

fn real_emacs(initial: &str, caret: usize, keys: &str) -> Option<Outcome> {
    let probe = Command::new("emacs").arg("--version").output().ok()?;
    if !probe.status.success() {
        return None;
    }
    let id = NEXT.fetch_add(1, Ordering::Relaxed);
    let script =
        std::env::temp_dir().join(format!("pearl-emacs-oracle-{}-{id}.el", std::process::id()));
    let body = format!(
        "(fundamental-mode)\n(erase-buffer)\n(insert {})\n(goto-char {})\n(execute-kbd-macro (kbd {}))\n(princ (format \"%d\\n\" (point)))\n(princ (buffer-string))\n",
        lisp_string(initial),
        caret + 1,
        lisp_string(keys)
    );
    std::fs::write(&script, body).ok()?;
    let output = Command::new("emacs")
        .args(["-Q", "--batch", "-l"])
        .arg(&script)
        .output()
        .ok()?;
    let _ = std::fs::remove_file(&script);
    if !output.status.success() {
        return None;
    }
    let raw = String::from_utf8(output.stdout).ok()?;
    let (point, text) = raw.split_once('\n')?;
    let point: usize = point.parse().ok()?;
    Some(Outcome {
        text: text.to_string(),
        caret: point.saturating_sub(1),
    })
}

fn key_of(token: &str) -> Option<Key> {
    let mut rest = token;
    let mut ctrl = false;
    let mut alt = false;
    loop {
        if let Some(after) = rest.strip_prefix("C-") {
            ctrl = true;
            rest = after;
        } else if let Some(after) = rest.strip_prefix("M-") {
            alt = true;
            rest = after;
        } else {
            break;
        }
    }
    match rest {
        "SPC" => Some(Key::ch(' ').ctrl()),
        "ESC" => Some(Key::escape()),
        "RET" => Some(Key::enter()),
        _ => {
            let mut chars = rest.chars();
            let c = chars.next()?;
            if chars.next().is_some() {
                return None;
            }
            Some(if alt {
                if ctrl {
                    Key::ch(c).ctrl().alt()
                } else {
                    Key::ch(c).alt()
                }
            } else if ctrl {
                Key::ch(c).ctrl()
            } else {
                Key::ch(c)
            })
        }
    }
}

fn local_emacs(initial: &str, caret: usize, keys: &str) -> Outcome {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new(initial);
    buffer.set_caret(caret);
    for token in keys.split_whitespace() {
        let key = key_of(token).unwrap_or_else(|| panic!("bad oracle key token {token:?}"));
        emacs.handle(key, &mut buffer, &map());
    }
    Outcome {
        text: buffer.text().to_string(),
        caret: buffer.caret(),
    }
}

fn oracle(initial: &str, caret: usize, keys: &str) {
    let Some(real) = real_emacs(initial, caret, keys) else {
        return;
    };
    let local = local_emacs(initial, caret, keys);
    assert_eq!(
        local.text, real.text,
        "text differs from emacs for {keys:?} on {initial:?} at {caret}"
    );
    assert_eq!(
        local.caret, real.caret,
        "caret differs from emacs for {keys:?} on {initial:?} at {caret}"
    );
}

#[test]
fn emacs_oracle_kill_yank_and_word_case() {
    oracle("one two", 0, "M-d");
    oracle("one two\nthree", 0, "C-k");
    oracle("one two\nthree", 0, "C-k C-y");
    oracle("hello world", 0, "M-u");
    oracle("one two", 0, "M-@");
}

#[test]
fn emacs_oracle_mark_region_transpose_and_sexps() {
    oracle("one two", 0, "C-SPC C-f C-f C-w");
    oracle("abc def", 0, "M-t");
    oracle("a(b)c", 2, "C-M-f");
    oracle("a(b)c", 4, "C-M-b");
}

#[test]
fn emacs_oracle_lines_and_join() {
    oracle("one\n\n\ntwo", 4, "C-x C-o");
    oracle("one\n  two", 6, "M-^");
    oracle("one\ntwo\n", 0, "C-x C-t");
}

#[test]
fn emacs_oracle_undo_and_redo() {
    // GNU emacs puts redo (undo-redo) on C-M-_, not M-_.
    oracle("one two", 4, "C-k C-/");
    oracle("one two", 4, "C-k C-/ C-M-_");
    oracle("one two", 4, "C-k C-x u C-M-_");
}
