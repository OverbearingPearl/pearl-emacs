//! A console that draws East Asian Ambiguous glyphs two cells wide.
//!
//! The mode is settled once per process, so this lives in its own test binary
//! and sets `PEARL_AMBIGUOUS_WIDTH` before anything measures a column.

use pearl_emacs::Emacs;
use pearl_text::{Buffer, Key};

#[test]
fn given_a_wide_console_when_meta_q_folds_a_paragraph_of_ambiguous_glyphs_then_the_lines_fit_the_width_counted_wide()
 {
    unsafe { std::env::set_var("PEARL_AMBIGUOUS_WIDTH", "wide") };
    let mut emacs = Emacs::new();
    emacs.set_width(10);
    let mut buffer = Buffer::new("╭──╮ ╭──╮");
    buffer.set_caret(0);
    emacs.handle(Key::ch('q').alt(), &mut buffer, &pearl_emacs::map());
    assert_eq!(
        buffer.text(),
        "╭──╮\n╭──╮",
        "the two rounded words fit one line only when each glyph is one cell"
    );
}
