//! A small timing table for Emacs's hot paths: run with
//! `cargo run --release --example bench`.

use pearl_emacs::{Emacs, map};
use pearl_text::{Buffer, Key};
use std::time::Instant;

fn main() {
    let text = (1..=400)
        .map(|n| format!("line {n} alpha beta gamma delta\n"))
        .collect::<String>();
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new(&text);
    buffer.set_caret(0);

    let start = Instant::now();
    for _ in 0..20_000 {
        emacs.handle(Key::ch('f').alt(), &mut buffer, &map());
        emacs.handle(Key::ch('b').alt(), &mut buffer, &map());
    }
    println!("word motions x40000: {:?}", start.elapsed());

    let start = Instant::now();
    for _ in 0..2_000 {
        emacs.handle(Key::ch('n').ctrl(), &mut buffer, &map());
        emacs.handle(Key::ch('p').ctrl(), &mut buffer, &map());
    }
    println!("line motions x4000: {:?}", start.elapsed());

    let start = Instant::now();
    for _ in 0..5_000 {
        emacs.handle(Key::ch('x'), &mut buffer, &map());
        emacs.handle(Key::ch('/').ctrl(), &mut buffer, &map());
    }
    println!("type/undo x5000: {:?}", start.elapsed());

    buffer.set_caret(0);
    let start = Instant::now();
    for _ in 0..1_000 {
        for key in ["C-s", "g", "a", "m", "m", "a", "RET"] {
            let key = match key {
                "C-s" => Key::ch('s').ctrl(),
                "RET" => Key::enter(),
                other => Key::ch(other.chars().next().unwrap()),
            };
            emacs.handle(key, &mut buffer, &map());
        }
    }
    println!("search x1000: {:?}", start.elapsed());
}
