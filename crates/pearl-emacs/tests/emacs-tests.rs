//! Stories of Emacs's keys: the motions, the kills, the mark and the undo,
//! told through the same interface a host drives.

use pearl_emacs::{Emacs, map};
use pearl_text::{Buffer, Code, Command, Encoding, Key, Outcome};
use rstest::rstest;

fn press(emacs: &mut Emacs, buffer: &mut Buffer, key: Key) -> Outcome {
    emacs.handle(key, buffer, &map())
}

#[rstest]
#[case(4, 1)]
#[case(1, 4)]
fn given_a_paste_over_a_region_when_popped_then_only_the_paste_changes(
    #[case] point: usize,
    #[case] anchor: usize,
) {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("[old]尾");
    buffer.set_caret(point);
    buffer.set_mark(anchor);
    emacs.feed_words("é\n猫");
    emacs.feed_words("🙂");
    press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('y').alt());
    assert_eq!(buffer.text(), "[é\n猫]尾");
    assert_eq!(buffer.caret(), 4);
    assert_eq!(buffer.mark(), None);
}

#[rstest]
fn given_a_popped_yank_when_undone_then_the_previous_yank_returns() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("");
    emacs.feed_words("old");
    emacs.feed_words("new");
    press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('y').alt());
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "new");
}

#[rstest]
fn given_a_fresh_yank_after_a_pop_when_popped_then_the_walk_starts_at_the_newest() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("");
    emacs.feed_words("a");
    emacs.feed_words("b");
    for _ in 0..2 {
        press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
        press(&mut emacs, &mut buffer, Key::ch('y').alt());
    }
    assert_eq!(buffer.text(), "aa");
}

#[rstest]
#[case(Key::ch('g').ctrl())]
#[case(Key::ch('u').alt())]
fn given_an_interrupted_yank_when_popped_then_the_text_stays_put(#[case] key: Key) {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("tail");
    buffer.set_caret(0);
    emacs.feed_words("old");
    emacs.feed_words("new ");
    press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
    press(&mut emacs, &mut buffer, key);
    let before = buffer.text().to_owned();
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('y').alt()),
        Outcome::Ignored
    );
    assert_eq!(buffer.text(), before);
}

#[rstest]
fn given_a_word_killed_backwards_when_another_follows_then_the_ring_reads_in_draft_order() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(7);
    let back = Key::new(Code::Backspace).alt();
    press(&mut emacs, &mut buffer, back);
    press(&mut emacs, &mut buffer, back);
    assert_eq!(emacs.killed(), "one two");
}

#[rstest]
fn given_a_missed_cut_when_a_word_is_killed_then_the_clipboard_stays_separate() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("word");
    buffer.set_caret(0);
    emacs.feed_words("keep");
    press(&mut emacs, &mut buffer, Key::ch('w').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    assert_eq!(emacs.ring().entries(), &["word", "keep"]);
}

#[rstest]
fn given_clipboard_text_after_a_kill_when_killing_again_then_the_clipboard_is_not_extended() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    emacs.feed_words("outside");
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    assert_eq!(emacs.ring().entries(), &[" two", "outside", "one"]);
}

#[rstest]
#[case(Key::ch('c').ctrl(), "[猫]")]
#[case(Key::ch('c').ctrl().shift(), "[猫]")]
#[case(Key::ch('x').ctrl().shift(), "[]")]
fn given_a_region_when_using_a_clipboard_shortcut_then_the_ring_gets_the_region(
    #[case] key: Key,
    #[case] draft: &str,
) {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("[猫]");
    buffer.set_caret(1);
    buffer.set_mark(2);
    press(&mut emacs, &mut buffer, key);
    assert_eq!(emacs.killed(), "猫");
    assert_eq!(buffer.text(), draft);
    assert_eq!(emacs.pending(), None);
}

#[rstest]
fn given_a_plain_terminal_when_checking_shortcuts_then_shifted_cut_is_unreachable() {
    let cut = Key::ch('x').ctrl().shift();
    assert!(
        pearl_emacs::unreachable(Encoding::Plain)
            .iter()
            .any(|binding| binding.key == cut)
    );
    assert!(
        !pearl_emacs::unreachable(Encoding::Enhanced)
            .iter()
            .any(|binding| binding.key == cut)
    );
}

#[rstest]
fn given_a_missed_zap_between_kills_when_killing_again_then_a_new_entry_starts() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    press(&mut emacs, &mut buffer, Key::ch('z').alt());
    press(&mut emacs, &mut buffer, Key::ch('!'));
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    assert_eq!(emacs.ring().entries(), &[" two", "one"]);
}

#[rstest]
fn given_a_native_cut_binding_when_control_x_arrives_then_it_cuts_instead_of_waiting() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("[猫]");
    buffer.set_caret(2);
    buffer.set_mark(1);
    let cut = Key::ch('x').ctrl();
    let native = map().bind(cut, Command::KillSelection);
    emacs.handle(cut, &mut buffer, &native);
    assert_eq!(buffer.text(), "[]");
    assert_eq!(emacs.killed(), "猫");
    assert_eq!(emacs.pending(), None);
}

#[rstest]
#[case(Key::ch('v').ctrl())]
#[case(Key::ch('v').ctrl().shift())]
fn given_a_large_clipboard_when_control_v_arrives_then_the_whole_paste_replaces_the_region(
    #[case] key: Key,
) {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("old");
    buffer.set_caret(3);
    buffer.set_mark(0);
    let words = "λab".repeat(262_144);
    emacs.feed_words(&words);
    press(&mut emacs, &mut buffer, key);
    assert_eq!(buffer.text(), words);
    assert_eq!(buffer.caret(), 786_432);
}

/// Type the keys a story writes as characters.
fn keys(emacs: &mut Emacs, buffer: &mut Buffer, typed: &str) {
    for c in typed.chars() {
        press(emacs, buffer, Key::ch(c));
    }
}

#[rstest]
fn given_words_on_two_lines_when_control_k_arrives_then_the_rest_of_the_line_is_killed() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two\nthree");
    buffer.set_caret(4);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('k').ctrl()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "one \nthree");
    assert_eq!(emacs.killed(), "two");
}

#[rstest]
fn given_words_when_control_y_arrives_then_the_killed_words_come_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
    assert_eq!(buffer.text(), "one two");
}

#[rstest]
fn given_a_mark_planted_when_control_w_arrives_then_the_marked_words_are_killed() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('w').ctrl()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "one  three");
    assert_eq!(emacs.killed(), "two");
}

#[rstest]
fn given_a_mark_planted_when_meta_w_arrives_then_the_marked_words_go_to_the_ring() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..3 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('w').alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.text(),
        "one two three",
        "a copy must leave the words where they were"
    );
    assert_eq!(
        emacs.killed(),
        "two",
        "M-w must put the marked words in the kill ring"
    );
}

#[rstest]
fn given_two_marked_regions_when_meta_w_copies_both_then_the_ring_keeps_them_apart() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..3 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }
    press(&mut emacs, &mut buffer, Key::ch('w').alt());
    buffer.set_caret(8);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    press(&mut emacs, &mut buffer, Key::new(Code::End));
    press(&mut emacs, &mut buffer, Key::ch('w').alt());

    assert_eq!(
        emacs.ring().entries(),
        &["three".to_string(), "two".to_string()],
        "two copies are two kills, not one run joined together"
    );
}

#[rstest]
fn given_a_letter_when_it_is_pressed_then_it_is_text_and_not_a_command() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('a')),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "a");
}

#[rstest]
fn given_alt_f_when_it_is_pressed_then_the_caret_moves_a_word() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('f').alt());
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_a_host_that_binds_enter_to_submit_when_it_is_pressed_then_the_host_is_handed_it() {
    // This is the whole reason the table is the host's: PEARL hands a task in
    // with `⏎`, and the editor must not make that a new line.
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("write a parser");
    let map = map().bind(Key::enter(), Command::Submit);
    assert_eq!(
        emacs.handle(Key::enter(), &mut buffer, &map),
        Outcome::Host(Command::Submit)
    );
    assert_eq!(
        buffer.text(),
        "write a parser",
        "the editor edited what it was told to hand over"
    );
}

#[rstest]
fn given_the_default_table_when_a_key_is_unbound_then_the_editor_ignores_it() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("x");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::new(Code::Tab)),
        Outcome::Ignored
    );
}

#[rstest]
fn given_a_line_with_words_when_control_k_arrives_twice_then_the_ring_holds_both_lines() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    buffer.first();
    emacs.handle(Key::ch('k').ctrl(), &mut buffer, &map());
    assert_eq!(
        buffer.text(),
        "\ntwo\nthree",
        "the first C-k did not kill the line"
    );
    assert_eq!(emacs.killed(), "one");
    emacs.handle(Key::ch('k').ctrl(), &mut buffer, &map());
    assert_eq!(
        buffer.text(),
        "two\nthree",
        "the second C-k did not take the break"
    );
    assert_eq!(
        emacs.killed(),
        "one\n",
        "the ring was replaced instead of added to"
    );
    emacs.handle(Key::ch('y').ctrl(), &mut buffer, &map());
    assert_eq!(
        buffer.text(),
        "one\ntwo\nthree",
        "C-y pasted only the second kill"
    );
}

#[rstest]
fn given_a_word_when_meta_d_arrives_then_the_word_is_killed_and_meta_backspace_puts_it_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.first();
    emacs.handle(Key::ch('d').alt(), &mut buffer, &map());
    assert_eq!(
        buffer.text(),
        " two",
        "M-d did not kill the word under the caret"
    );
    buffer.last();
    emacs.handle(Key::new(Code::Backspace).alt(), &mut buffer, &map());
    assert_eq!(
        buffer.text(),
        " ",
        "M-Backspace did not kill the word behind"
    );
}

#[rstest]
fn given_two_letters_when_control_t_arrives_then_they_swap_and_the_caret_steps_over_both() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("ab");
    buffer.first();
    buffer.right();
    emacs.handle(Key::ch('t').ctrl(), &mut buffer, &map());
    assert_eq!(buffer.text(), "ba", "C-t did not swap the two characters");
    assert_eq!(
        buffer.caret(),
        2,
        "the caret did not step past both characters"
    );
}

#[rstest]
fn given_a_line_when_control_o_arrives_then_a_break_opens_and_the_caret_stays() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("ab");
    buffer.first();
    buffer.right();
    emacs.handle(Key::ch('o').ctrl(), &mut buffer, &map());
    assert_eq!(buffer.text(), "a\nb", "C-o did not open a line");
    assert_eq!(buffer.caret(), 1, "C-o moved the caret onto the new line");
}

#[rstest]
fn given_a_paragraph_when_meta_angles_arrive_then_the_ends_are_reached() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    buffer.first();
    emacs.handle(Key::ch('>').alt(), &mut buffer, &map());
    assert_eq!(buffer.caret(), 13, "M-> did not reach the end");
    emacs.handle(Key::ch('<').alt(), &mut buffer, &map());
    assert_eq!(buffer.caret(), 0, "M-< did not reach the start");
}

#[rstest]
fn given_emacs_keys_when_the_terminal_is_plain_then_control_space_is_reported() {
    let missing = pearl_emacs::unreachable(Encoding::Plain);
    let keys: Vec<String> = missing
        .iter()
        .map(|entry| format!("{:?}", entry.key))
        .collect();
    assert!(
        keys.iter().any(|key| key.contains("Char(' ')")),
        "C-Space is not reported: {keys:?}"
    );
    assert!(
        pearl_emacs::unreachable(Encoding::Enhanced).is_empty(),
        "an enhanced terminal still had keys reported"
    );
}

#[rstest]
fn given_the_emacs_help_when_it_is_read_then_it_names_the_keys_this_editor_answers() {
    let rows = pearl_emacs::help();
    let keys: Vec<&str> = rows.iter().map(|(keys, _)| *keys).collect();
    assert!(
        keys.contains(&"C-k|C-y"),
        "the kill ring is not in the help: {keys:?}"
    );
    assert!(
        keys.contains(&"C-Space"),
        "the mark is not in the help: {keys:?}"
    );
    assert!(
        rows.iter().all(|(_, said)| !said.is_empty()),
        "a row has no sentence"
    );
}

#[rstest]
fn given_a_kill_that_was_taken_back_when_it_is_put_forward_again_then_the_words_go_away_again() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("keep\ntake");
    buffer.set_caret(5);
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    assert_eq!(buffer.text(), "keep\n");
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "keep\ntake", "the undo did not take it back");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('_').ctrl().alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.text(),
        "keep\n",
        "putting the kill forward again did nothing"
    );
}

#[rstest]
fn given_a_kill_that_was_taken_back_when_meta_underscore_arrives_then_the_words_stay_away() {
    // GNU emacs leaves M-_ unbound; only C-M-_ is undo-redo.
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("keep\ntake");
    buffer.set_caret(5);
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "keep\ntake", "the undo did not take it back");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('_').alt()),
        Outcome::Ignored
    );
    assert_eq!(buffer.text(), "keep\ntake", "M-_ is not emacs's redo key");
}

#[rstest]
fn given_a_macro_that_was_recorded_when_it_is_played_then_the_words_come_again() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one");
    // C-x ( : start.  ! : a key worth repeating.  C-x ) : stop.
    for key in [
        Key::ch('x').ctrl(),
        Key::ch('('),
        Key::ch('!'),
        Key::ch('x').ctrl(),
        Key::ch(')'),
    ] {
        emacs.handle(key, &mut buffer, &map());
    }
    assert_eq!(buffer.text(), "one!");

    for key in [Key::ch('x').ctrl(), Key::ch('e')] {
        emacs.handle(key, &mut buffer, &map());
    }
    assert_eq!(buffer.text(), "one!!", "C-x e did not play the macro back");
}

#[rstest]
fn given_a_draft_when_c_x_g_arrives_then_the_host_is_asked_for_the_editor() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("words to edit");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('x').ctrl()),
        Outcome::Handled,
        "C-x is a prefix of its own"
    );
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('g')),
        Outcome::Host(Command::ExternalEditor),
        "C-x g did not name the external editor"
    );
    assert_eq!(
        buffer.text(),
        "words to edit",
        "the editor changed the words instead of asking the host"
    );
}

#[rstest]
fn given_a_macro_that_ends_in_a_host_command_when_it_is_played_then_the_macro_stops_there() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one");
    for key in [Key::ch('x').ctrl(), Key::ch('('), Key::escape()] {
        emacs.handle(key, &mut buffer, &map());
    }
    assert_eq!(
        emacs.handle(Key::ch('x').ctrl(), &mut buffer, &map()),
        Outcome::Handled
    );
    assert_eq!(
        emacs.handle(Key::ch(')'), &mut buffer, &map()),
        Outcome::Handled
    );
    emacs.handle(Key::ch('x').ctrl(), &mut buffer, &map());
    assert_eq!(
        emacs.handle(Key::ch('e'), &mut buffer, &map()),
        Outcome::Host(Command::Cancel),
        "the macro ran past a command meant for the host"
    );
}

#[rstest]
fn given_two_kills_when_the_second_is_yanked_and_popped_then_the_first_comes_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    // C-k kills "two" from the end of the second line; C-p is a motion, so
    // the next kill is a kill of its own rather than a piece of that one.
    for key in [
        Key::ch('a').ctrl(),
        Key::ch('k').ctrl(),
        Key::ch('p').ctrl(),
        Key::ch('k').ctrl(),
    ] {
        emacs.handle(key, &mut buffer, &map());
    }
    assert_eq!(
        buffer.text(),
        "\n",
        "the two kills did not leave the break between the lines"
    );

    // C-y puts the newest kill back, M-y walks to the one before it.
    for key in [Key::ch('y').ctrl(), Key::ch('y').alt()] {
        emacs.handle(key, &mut buffer, &map());
    }
    assert_eq!(
        buffer.text(),
        "two\n",
        "M-y did not put the older kill where the yank went"
    );
}

#[rstest]
fn given_a_yank_when_another_command_comes_between_then_m_y_does_nothing() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    // M-d kills "one", C-y puts it back, C-a is not a yank.
    buffer.first();
    for key in [Key::ch('d').alt(), Key::ch('y').ctrl(), Key::ch('a').ctrl()] {
        emacs.handle(key, &mut buffer, &map());
    }
    let before = buffer.text().to_string();
    assert_eq!(
        emacs.handle(Key::ch('y').alt(), &mut buffer, &map()),
        Outcome::Ignored,
        "M-y popped a ring after a command that was not a yank"
    );
    assert_eq!(buffer.text(), before);
}

#[rstest]
fn given_c_u_and_a_number_when_a_delete_arrives_then_that_many_characters_go() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("abcdef");
    buffer.first();
    for key in [Key::ch('u').ctrl(), Key::ch('3')] {
        emacs.handle(key, &mut buffer, &map());
    }
    emacs.handle(Key::ch('d').ctrl(), &mut buffer, &map());
    assert_eq!(
        buffer.text(),
        "def",
        "the argument did not repeat the delete three times"
    );
}

#[rstest]
fn given_c_u_alone_when_a_motion_arrives_then_it_moves_four() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("abcdefgh");
    buffer.first();
    for key in [Key::ch('u').ctrl(), Key::ch('f').ctrl()] {
        emacs.handle(key, &mut buffer, &map());
    }
    assert_eq!(buffer.caret(), 4, "C-u alone is emacs's four");
}

#[rstest]
fn given_a_draft_when_c_l_arrives_then_the_host_is_asked_to_recenter() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    buffer.set_caret(4);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('l').ctrl()),
        Outcome::Host(Command::Recenter),
        "C-l is the host's view, not an edit"
    );
    assert_eq!(buffer.text(), "one\ntwo\nthree");
    assert_eq!(buffer.caret(), 4, "recentering must not move the caret");
}

#[rstest]
fn given_an_argument_of_zero_when_c_k_arrives_then_the_words_to_the_lines_start_go() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    // C-0 C-k is emacs's way of killing backwards: a kill with no count.
    for key in [Key::ch('0').ctrl(), Key::ch('k').ctrl()] {
        emacs.handle(key, &mut buffer, &map());
    }
    assert_eq!(
        buffer.text(),
        "",
        "C-0 C-k did not take the words back to the start of the line"
    );
}

#[rstest]
fn given_two_lines_when_meta_caret_arrives_then_the_break_is_one_space() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('^').alt());
    assert_eq!(buffer.text(), "one two");
}

#[rstest]
fn given_a_word_under_the_caret_when_meta_u_arrives_then_it_is_upper_case() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('u').alt());
    assert_eq!(buffer.text(), "ONE two");
    assert_eq!(buffer.caret(), 3, "M-u did not move past the word");
}

#[rstest]
fn given_an_upper_case_word_when_meta_l_arrives_then_it_is_lower_case() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("ONE two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('l').alt());
    assert_eq!(buffer.text(), "one two");
}

#[rstest]
fn given_a_lower_case_word_when_meta_c_arrives_then_its_first_letter_is_capital() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('c').alt());
    assert_eq!(buffer.text(), "One two");
}

#[rstest]
fn given_the_whole_draft_when_control_x_h_arrives_then_it_is_all_selected() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    for key in [Key::ch('x').ctrl(), Key::ch('h')] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.selection(), Some((0, 7)));
}

#[rstest]
fn given_a_mark_when_control_x_control_x_arrives_then_the_two_ends_change_places() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    buffer.toggle_mark();
    buffer.last();
    assert_eq!(buffer.selection(), Some((0, 7)));
    for key in [Key::ch('x').ctrl(), Key::ch('x').ctrl()] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.caret(), 0, "the caret did not go to the mark");
    assert_eq!(buffer.selection(), Some((0, 7)));
}

#[rstest]
fn given_two_words_when_meta_t_arrives_then_they_trade_places_and_the_caret_follows() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(4);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('t').alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "one three two");
    assert_eq!(
        buffer.caret(),
        13,
        "the caret did not follow the moved word"
    );
}

#[rstest]
fn given_a_word_with_no_word_after_when_meta_t_arrives_then_nothing_changes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('t').alt()),
        Outcome::Ignored
    );
    assert_eq!(buffer.text(), "one two");
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_a_hyphenated_word_when_meta_u_arrives_then_only_the_word_before_it_changes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one-two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('u').alt());
    assert_eq!(buffer.text(), "ONE-two");
    assert_eq!(buffer.caret(), 3);
}

#[rstest]
fn given_chinese_words_when_meta_at_arrives_then_the_mark_matches_meta_b() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("中文 测试");
    buffer.set_caret(3);
    press(&mut emacs, &mut buffer, Key::ch('b').alt());
    assert_eq!(buffer.caret(), 1, "M-b did not stop where pearl-text stops");
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    assert_eq!(buffer.selection(), Some((1, 2)));
}

#[rstest]
fn given_chinese_words_when_meta_t_arrives_then_the_characters_at_the_caret_trade_places() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("中文 测试");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('t').alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "文中 测试");
    assert_eq!(buffer.caret(), 2);
}

#[rstest]
fn given_chinese_words_when_meta_t_arrives_across_the_space_then_the_words_trade_places() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("中 文");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('t').alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "文 中");
    assert_eq!(buffer.caret(), 3);
}

#[rstest]
fn given_two_lines_when_control_x_control_t_arrives_then_they_trade_places() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("first\nsecond\nthird");
    buffer.set_caret(8);
    for key in [Key::ch('x').ctrl(), Key::ch('t').ctrl()] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.text(), "second\nfirst\nthird");
    assert_eq!(
        buffer.caret(),
        13,
        "the caret rests after the transposed lines"
    );
}

#[rstest]
fn given_the_first_line_when_control_x_control_t_arrives_then_it_trades_with_the_second() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("first\nsecond\n");
    buffer.set_caret(2);
    for key in [Key::ch('x').ctrl(), Key::ch('t').ctrl()] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.text(), "second\nfirst\n");
    assert_eq!(buffer.caret(), 13);
}

#[rstest]
fn given_no_command_when_control_x_z_arrives_then_nothing_happens() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('x').ctrl()),
        Outcome::Handled,
        "C-x begins the chord"
    );
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('z')),
        Outcome::Ignored,
        "there is no command to repeat yet"
    );
    assert_eq!(buffer.text(), "one two");
}

#[rstest]
fn given_a_kill_when_control_x_z_arrives_then_the_kill_repeats() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three four");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    assert_eq!(buffer.text(), "one  three four");
    for key in [Key::ch('x').ctrl(), Key::ch('z')] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.text(), "one  four", "C-x z killed the next word");
}

#[rstest]
fn given_a_motion_when_control_x_z_arrives_then_the_kill_repeats() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three four");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    assert_eq!(buffer.caret(), 5, "the motion moved the caret");
    for key in [Key::ch('x').ctrl(), Key::ch('z')] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(
        buffer.text(),
        "one   four",
        "a motion did not replace the command; the caret simply moved on"
    );
}

#[rstest]
fn given_a_counted_kill_when_control_x_z_has_a_count_then_it_overrides() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three four five six");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('2').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    assert_eq!(buffer.text(), " three four five six");
    press(&mut emacs, &mut buffer, Key::ch('3').ctrl());
    for key in [Key::ch('x').ctrl(), Key::ch('z')] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(
        buffer.text(),
        " six",
        "the three overrode the kill's own two"
    );
}

#[rstest]
fn given_a_kill_when_control_x_z_repeats_then_z_is_not_a_new_command() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("aa bb cc dd");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('d').alt());
    for key in [Key::ch('x').ctrl(), Key::ch('z')] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.text(), " cc dd");
    for key in [Key::ch('x').ctrl(), Key::ch('z')] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.text(), " dd", "z kept repeating the kill");
}

#[rstest]
fn given_a_draft_when_control_s_arrives_then_a_forward_query_begins() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('s').ctrl()),
        Outcome::Handled,
        "C-s begins an incremental search"
    );
    let query = emacs.query().expect("a query is now live");
    assert_eq!(query.prompt(), "I-search: ");
    assert!(!query.backward());
    assert!(query.is_empty());
}

#[rstest]
fn given_a_typed_query_when_letters_arrive_then_the_caret_finds_each_match() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "one");
    assert_eq!(buffer.caret(), 0);
    assert_eq!(buffer.selection(), Some((0, 3)), "the match is marked");
    assert_eq!(emacs.query().unwrap().text(), "one");
}

#[rstest]
fn given_a_query_when_control_s_arrives_again_then_the_next_match_is_found() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "one");
    assert_eq!(buffer.caret(), 0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    assert_eq!(buffer.caret(), 8, "a second C-s walks to the next match");
    assert_eq!(buffer.selection(), Some((8, 11)));
}

#[rstest]
fn given_a_query_when_backspace_arrives_then_the_last_letter_goes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "one");
    press(&mut emacs, &mut buffer, Key::new(Code::Backspace));
    assert_eq!(emacs.query().unwrap().text(), "on");
}

#[rstest]
fn given_a_query_when_enter_arrives_then_it_is_confirmed_without_handing_the_form_in() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "two");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::enter()),
        Outcome::Handled,
        "enter confirms the query, not the draft"
    );
    assert!(emacs.query().is_none());
    assert_eq!(buffer.selection(), None);
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_a_query_when_control_g_arrives_then_the_caret_goes_back_where_it_was() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "two");
    assert_eq!(buffer.caret(), 4);
    press(&mut emacs, &mut buffer, Key::ch('g').ctrl());
    assert!(emacs.query().is_none());
    assert_eq!(buffer.caret(), 0, "C-g leaves the caret where it began");
    assert_eq!(
        buffer.text(),
        "one two",
        "a query never writes to the buffer"
    );
}

#[rstest]
fn given_a_draft_when_control_r_arrives_then_the_query_searches_backward() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    buffer.set_caret(10);
    press(&mut emacs, &mut buffer, Key::ch('r').ctrl());
    keys(&mut emacs, &mut buffer, "one");
    let query = emacs.query().unwrap();
    assert_eq!(query.prompt(), "I-search backward: ");
    assert!(query.backward());
    assert_eq!(buffer.caret(), 8, "the previous match is behind the caret");
}

#[rstest]
fn given_a_plain_terminal_when_the_search_keys_are_reported_then_flow_control_is_named() {
    let missing = pearl_emacs::unreachable(Encoding::Plain);
    let search = missing
        .iter()
        .find(|entry| entry.key == Key::ch('s').ctrl())
        .expect("C-s is search, and a plain terminal swallows it as XOFF");
    assert!(
        search.why.contains("XOFF") || search.why.contains("flow"),
        "the reason should say what the terminal does with it: {}",
        search.why
    );
}

#[rstest]
fn given_a_live_query_when_control_w_arrives_then_the_word_after_the_match_joins_it() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three four");
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "two");
    assert_eq!(emacs.query().unwrap().text(), "two");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('w').ctrl()),
        Outcome::Handled
    );
    assert_eq!(
        emacs.query().unwrap().text(),
        "twothree",
        "C-w takes the word after the current match"
    );
    assert_eq!(
        buffer.text(),
        "one two three four",
        "the draft is never written to"
    );
}

#[rstest]
fn given_a_live_query_when_control_w_finds_no_word_then_the_query_stays_put() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one   ");
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "one");
    press(&mut emacs, &mut buffer, Key::ch('w').ctrl());
    assert_eq!(
        emacs.query().unwrap().text(),
        "one",
        "no word after the match"
    );
}

#[rstest]
fn given_alt_percent_when_one_match_is_answered_yes_then_it_changes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, "one/xxx");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('y'));
    assert_eq!(
        buffer.text(),
        "xxx two one",
        "only the answered match changed"
    );
}

#[rstest]
fn given_a_substitution_when_no_is_answered_then_that_match_is_left_alone() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, "one/xxx");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('n'));
    press(&mut emacs, &mut buffer, Key::ch('y'));
    assert_eq!(
        buffer.text(),
        "one two xxx",
        "a skipped match stays as it was"
    );
}

#[rstest]
fn given_a_substitution_when_bang_is_answered_then_all_remaining_matches_change() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, "one/xxx");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('!'));
    assert_eq!(buffer.text(), "xxx two xxx");
}

#[rstest]
fn given_a_substitution_when_q_is_answered_then_the_draft_is_untouched() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, "one/xxx");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('q'));
    assert_eq!(buffer.text(), "one two one");
}

#[rstest]
fn given_chinese_when_substituting_then_characters_are_matched() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("队列任务队列");
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, "队列/列队");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('!'));
    assert_eq!(buffer.text(), "列队任务列队");
}

#[rstest]
fn given_a_substitution_when_escaped_then_the_caret_comes_home() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(5);
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, "one/xxx");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::escape());
    assert_eq!(buffer.text(), "one two");
    assert_eq!(buffer.caret(), 5, "escape brings the hand home");
}

#[rstest]
fn given_a_substitution_being_typed_when_the_query_is_read_then_the_replacement_is_visible() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, "one/xxx");
    let query = emacs.query().expect("a substitution is live");
    assert_eq!(query.prompt(), "Query replace: ");
    assert_eq!(query.text(), "one");
    assert_eq!(query.replacement(), Some("xxx"));
}

#[rstest]
fn given_a_marked_region_when_uppercase_arrives_then_the_region_is_uppercased() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..7 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }
    press(&mut emacs, &mut buffer, Key::ch('u').alt());
    assert_eq!(buffer.text(), "ONE TWO three");
    assert_eq!(
        buffer.selection(),
        None,
        "the region is consumed like a word"
    );
}

#[rstest]
fn given_a_marked_region_when_lowercase_arrives_then_the_region_is_lowercased() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("ONE TWO three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..7 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }
    press(&mut emacs, &mut buffer, Key::ch('l').alt());
    assert_eq!(buffer.text(), "one two three");
}

#[rstest]
fn given_a_marked_region_when_capitalize_arrives_then_each_word_is_capitalized() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one TWO three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..7 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }
    press(&mut emacs, &mut buffer, Key::ch('c').alt());
    assert_eq!(buffer.text(), "One Two three");
}

#[rstest]
fn given_no_region_when_uppercase_arrives_then_the_word_at_the_caret_is_still_uppercased() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('u').alt());
    assert_eq!(buffer.text(), "one TWO", "the word-only path is unchanged");
}

/// Plant a mark at the first character and stretch it to column one of the
/// second line, so the region is a rectangle two lines tall and one wide.
fn mark_a_column(emacs: &mut Emacs, buffer: &mut Buffer) {
    buffer.set_caret(1);
    press(emacs, buffer, Key::ch(' ').ctrl());
    press(emacs, buffer, Key::ch('n').ctrl());
}

#[rstest]
fn given_a_marked_column_when_c_x_r_d_arrives_then_only_that_column_goes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    mark_a_column(&mut emacs, &mut buffer);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('d'));
    assert_eq!(buffer.text(), "oe\nto\nthree");
    assert_eq!(buffer.selection(), None);
}

#[rstest]
fn given_a_marked_column_when_c_x_r_k_arrives_then_it_goes_to_the_kill_ring() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    mark_a_column(&mut emacs, &mut buffer);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('k'));
    assert_eq!(buffer.text(), "oe\nto\nthree");
    assert_eq!(emacs.killed(), "n\nw");
}

#[rstest]
fn given_a_marked_column_when_c_x_r_t_arrives_then_each_line_takes_the_string() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    mark_a_column(&mut emacs, &mut buffer);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('t'));
    keys(&mut emacs, &mut buffer, "X");
    press(&mut emacs, &mut buffer, Key::new(Code::Enter));
    assert_eq!(buffer.text(), "oXne\ntXwo\nthree");
    assert_eq!(buffer.selection(), None);
}

#[rstest]
fn given_a_rectangle_string_being_typed_when_escape_arrives_then_the_draft_is_untouched() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    mark_a_column(&mut emacs, &mut buffer);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('t'));
    keys(&mut emacs, &mut buffer, "X");
    press(&mut emacs, &mut buffer, Key::escape());
    assert_eq!(buffer.text(), "one\ntwo\nthree");
}

#[rstest]
fn given_no_mark_when_c_x_r_d_arrives_then_nothing_happens() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    buffer.set_caret(1);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('d')),
        Outcome::Ignored
    );
    assert_eq!(buffer.text(), "one\ntwo");
}

#[rstest]
fn given_a_killed_rectangle_when_c_x_r_y_arrives_then_the_rows_come_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    mark_a_column(&mut emacs, &mut buffer);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('k'));
    assert_eq!(buffer.text(), "oe\nto\nthree");
    buffer.set_caret(1);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('y'));
    assert_eq!(buffer.text(), "one\ntwo\nthree");
}

#[rstest]
fn given_an_empty_ring_when_c_x_r_y_arrives_then_nothing_happens() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    buffer.set_caret(1);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('y')),
        Outcome::Ignored
    );
    assert_eq!(buffer.text(), "one\ntwo");
}

#[rstest]
fn given_a_killed_rectangle_when_c_x_r_y_arrives_then_it_lands_at_the_caret_column() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("abcdef\nghijkl");
    buffer.set_caret(2);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('n').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('k'));
    assert_eq!(buffer.text(), "abdef\nghjkl");
    buffer.set_caret(1);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('y'));
    assert_eq!(buffer.text(), "acbdef\ngihjkl");
}

#[rstest]
fn given_several_marks_when_c_u_space_arrives_then_the_caret_visits_them_newest_first() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three four");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..4 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }
    // Lift the first mark, then plant a second one where the caret stands.
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..5 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }

    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch(' ').ctrl()),
        Outcome::Handled
    );
    assert_eq!(buffer.caret(), 8, "the newest older mark comes back first");
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    assert_eq!(buffer.caret(), 4, "another C-u walks further back");
}

#[rstest]
fn given_a_mark_when_c_u_space_arrives_then_the_caret_prevents_the_mark() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    for _ in 0..4 {
        press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    }
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    assert_eq!(
        buffer.mark(),
        Some(8),
        "where the caret left becomes the mark"
    );
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_an_empty_mark_ring_when_c_u_space_arrives_then_nothing_happens() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch(' ').ctrl()),
        Outcome::Ignored
    );
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_a_caret_inside_a_sentence_when_meta_k_arrives_then_the_tail_is_killed() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("温度 3.5 degrees. Next!");
    buffer.set_caret(2);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('k').alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "温度 Next!");
    assert_eq!(buffer.caret(), 2);
    assert_eq!(emacs.killed(), " 3.5 degrees.");
}

#[rstest]
fn given_two_sentences_killed_with_a_count_when_undo_arrives_then_both_return() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("One? Two! Three.");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('2').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('k').alt());
    assert_eq!(buffer.text(), " Three.");
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "One? Two! Three.");
}

#[rstest]
fn given_consecutive_sentence_kills_when_yanked_then_the_whole_passage_returns() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("One.\nTwo");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('k').alt());
    press(&mut emacs, &mut buffer, Key::ch('k').alt());
    assert!(buffer.is_empty());
    press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
    assert_eq!(buffer.text(), "One.\nTwo");
}

#[rstest]
fn given_typing_since_a_kill_when_meta_k_arrives_then_a_new_ring_entry_starts() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("One. Two.");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('k').alt());
    press(&mut emacs, &mut buffer, Key::ch('é'));
    press(&mut emacs, &mut buffer, Key::ch('k').alt());
    assert_eq!(emacs.killed(), " Two.");
    assert_eq!(buffer.text(), "é");
}

#[rstest]
fn given_an_equal_length_selection_replaced_when_repeated_then_the_new_letter_is_written() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("é");
    buffer.set_mark(0);
    press(&mut emacs, &mut buffer, Key::ch('ü'));
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('z'));
    assert_eq!(buffer.text(), "üü");
}

#[rstest]
fn given_a_draft_when_meta_e_arrives_then_the_caret_moves_to_the_end_of_the_sentence() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("Hello world. Second one! Third.");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('e').alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.caret(),
        12,
        "the caret stops after the first full stop"
    );
    press(&mut emacs, &mut buffer, Key::ch('e').alt());
    assert_eq!(
        buffer.caret(),
        24,
        "another M-e reaches the next sentence's end"
    );
}

#[rstest]
fn given_a_caret_past_a_sentence_when_meta_a_arrives_then_it_moves_to_that_sentences_start() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("Hello world. Second one! Third.");
    buffer.set_caret(23);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('a').alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.caret(),
        13,
        "M-a reaches the start of the second sentence"
    );
}

#[rstest]
fn given_a_sentence_with_no_final_punctuation_when_meta_e_arrives_then_the_draft_end_is_reached() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a sentence without a stop");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('e').alt());
    assert_eq!(
        buffer.caret(),
        buffer.len_chars(),
        "the end of the draft is a sentence end"
    );
}

#[rstest]
fn given_a_sentence_move_when_meta_a_and_meta_e_are_counted_then_the_number_repeats() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("One. Two. Three. Four.");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('2'));
    press(&mut emacs, &mut buffer, Key::ch('e').alt());
    assert_eq!(buffer.caret(), 9, "C-u 2 M-e crossed two sentences");
}

#[rstest]
fn given_several_lines_when_meta_g_meta_g_types_a_number_then_the_caret_goes_to_that_line() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\n\ntwo\nthree");
    buffer.set_caret(9);
    press(&mut emacs, &mut buffer, Key::ch('g').alt());
    press(&mut emacs, &mut buffer, Key::ch('g').alt());
    assert_eq!(
        emacs.query().expect("a line prompt is live").prompt(),
        "Goto line: "
    );
    press(&mut emacs, &mut buffer, Key::ch('3'));
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::new(Code::Enter)),
        Outcome::Handled
    );
    assert_eq!(buffer.caret(), 5, "line three starts after the blank line");
}

#[rstest]
fn given_a_line_argument_when_meta_g_g_arrives_then_the_prompt_is_already_filled() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    buffer.set_caret(9);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('3'));
    press(&mut emacs, &mut buffer, Key::ch('g').alt());
    press(&mut emacs, &mut buffer, Key::ch('g'));
    assert_eq!(emacs.query().expect("a line prompt is live").text(), "3");
    press(&mut emacs, &mut buffer, Key::new(Code::Enter));
    assert_eq!(buffer.caret(), 8, "the argument became the line number");
}

#[rstest]
fn given_a_goto_prompt_when_control_g_arrives_then_the_caret_stays_where_it_was() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo\nthree");
    buffer.set_caret(8);
    press(&mut emacs, &mut buffer, Key::ch('g').alt());
    press(&mut emacs, &mut buffer, Key::ch('g').alt());
    press(&mut emacs, &mut buffer, Key::ch('9'));
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('g').ctrl()),
        Outcome::Handled
    );
    assert!(emacs.query().is_none(), "the line prompt is gone");
    assert_eq!(buffer.caret(), 8, "a cancelled goto is no motion");
}

#[rstest]
fn given_a_confirmed_search_when_a_new_isearch_recalls_it_then_the_text_comes_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("alpha beta alpha");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "alpha");
    press(&mut emacs, &mut buffer, Key::new(Code::Enter));
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('p').alt()),
        Outcome::Handled,
        "M-p recalled the last search"
    );
    assert_eq!(emacs.query().expect("a query is live").text(), "alpha");
}

#[rstest]
fn given_two_confirmed_searches_when_meta_p_is_pressed_twice_then_both_are_walked() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("alpha beta gamma");
    buffer.set_caret(0);
    for needle in ["alpha", "beta"] {
        press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
        keys(&mut emacs, &mut buffer, needle);
        press(&mut emacs, &mut buffer, Key::new(Code::Enter));
    }
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('p').alt());
    assert_eq!(emacs.query().expect("a query is live").text(), "beta");
    press(&mut emacs, &mut buffer, Key::ch('p').alt());
    assert_eq!(emacs.query().expect("a query is live").text(), "alpha");
}

#[rstest]
fn given_no_search_history_when_meta_p_arrives_then_nothing_is_recalled() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("alpha beta");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('p').alt()),
        Outcome::Ignored,
        "an empty history recalls nothing"
    );
}

#[rstest]
fn given_a_caret_in_a_paragraph_when_meta_brace_right_arrives_then_it_moves_to_the_next_paragraph()
{
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("alpha\n\nbeta\n\ngamma");
    buffer.set_caret(2);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('}').alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.caret(), 7, "the caret reached the next paragraph");
}

#[rstest]
fn given_a_caret_at_a_paragraph_start_when_meta_brace_left_arrives_then_it_moves_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("alpha\n\nbeta\n\ngamma");
    buffer.set_caret(13);
    press(&mut emacs, &mut buffer, Key::ch('{').alt());
    assert_eq!(
        buffer.caret(),
        7,
        "the caret reached the previous paragraph"
    );
}

#[rstest]
fn given_a_count_when_meta_brace_right_arrives_then_it_crosses_that_many_paragraphs() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("alpha\n\nbeta\n\ngamma");
    buffer.set_caret(2);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('2'));
    press(&mut emacs, &mut buffer, Key::ch('}').alt());
    assert_eq!(buffer.caret(), 13, "two paragraphs were crossed");
}

#[rstest]
fn given_spaces_around_the_caret_when_meta_backslash_arrives_then_they_are_removed() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one    two");
    buffer.set_caret(5);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('\\').alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "onetwo", "the horizontal space went away");
    assert_eq!(buffer.caret(), 3);
}

#[rstest]
fn given_spaces_around_the_caret_when_meta_space_arrives_then_one_space_stays() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one    two");
    buffer.set_caret(5);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch(' ').alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.text(),
        "one two",
        "the run was squeezed to one space"
    );
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_no_space_around_the_caret_when_meta_backslash_arrives_then_nothing_changes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(1);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('\\').alt()),
        Outcome::Ignored
    );
    assert_eq!(buffer.text(), "one two");
}

#[rstest]
fn given_a_long_paragraph_when_meta_q_arrives_then_its_words_are_folded_to_the_width() {
    let mut emacs = Emacs::new();
    emacs.set_width(12);
    let mut buffer = Buffer::new("one two three four");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('q').alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.text(), "one two\nthree four");
    assert_eq!(buffer.caret(), 0, "the caret sits on the first word");
}

#[rstest]
fn given_an_indented_paragraph_when_meta_q_arrives_then_every_line_keeps_the_indent() {
    let mut emacs = Emacs::new();
    emacs.set_width(12);
    let mut buffer = Buffer::new("  one two three");
    buffer.set_caret(2);
    press(&mut emacs, &mut buffer, Key::ch('q').alt());
    assert_eq!(buffer.text(), "  one two\n  three");
    assert_eq!(buffer.caret(), 2, "the caret sits past the indent");
}

#[rstest]
fn given_a_paragraph_between_two_others_when_meta_q_arrives_then_only_it_is_folded() {
    let mut emacs = Emacs::new();
    emacs.set_width(8);
    let mut buffer = Buffer::new("head one two\n\none two three\n\ntail words");
    buffer.set_caret(14); // inside the middle paragraph
    press(&mut emacs, &mut buffer, Key::ch('q').alt());
    assert_eq!(
        buffer.text(),
        "head one two\n\none two\nthree\n\ntail words"
    );
}

#[rstest]
fn given_wide_characters_when_meta_q_arrives_then_each_counts_as_two_columns() {
    let mut emacs = Emacs::new();
    emacs.set_width(8);
    let mut buffer = Buffer::new("中文 测试");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('q').alt());
    assert_eq!(buffer.text(), "中文\n测试");
}

#[rstest]
fn given_a_filled_paragraph_when_undo_arrives_then_one_step_restores_it() {
    let mut emacs = Emacs::new();
    emacs.set_width(8);
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('q').alt());
    assert_eq!(buffer.text(), "one two\nthree");
    buffer.undo();
    assert_eq!(buffer.text(), "one two three");
}

#[rstest]
fn given_a_paragraph_that_fits_when_meta_q_arrives_then_no_undo_step_is_added() {
    let mut emacs = Emacs::new();
    emacs.set_width(40);
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('q').alt()),
        Outcome::Handled
    );
    buffer.undo();
    assert_eq!(buffer.text(), "one two three", "nothing was written");
}

#[rstest]
fn given_a_count_when_meta_q_arrives_then_that_many_paragraphs_are_filled() {
    let mut emacs = Emacs::new();
    emacs.set_width(8);
    let mut buffer = Buffer::new("aa bb cc dd\n\nee ff gg hh");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('2'));
    press(&mut emacs, &mut buffer, Key::ch('q').alt());
    assert_eq!(buffer.text(), "aa bb cc\ndd\n\nee ff gg\nhh");
}

#[rstest]
fn given_a_v_prefix_in_a_search_when_letters_arrive_then_the_pattern_matches() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("call foo9 and foo12");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, r"\vfoo[0-9]+");
    assert_eq!(
        buffer.caret(),
        5,
        "the pattern's first match moved the caret"
    );
    assert_eq!(
        buffer.selection(),
        Some((5, 9)),
        "the whole match is marked"
    );
    assert_eq!(
        emacs.query().unwrap().text(),
        r"\vfoo[0-9]+",
        "the prefix stays visible in the prompt"
    );
}

#[rstest]
fn given_a_search_without_the_prefix_when_metacharacters_arrive_then_they_are_literal() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a.c axc");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "a.c");
    assert_eq!(buffer.caret(), 0, "a dot without the prefix matches a dot");
    assert_eq!(
        buffer.selection(),
        Some((0, 3)),
        "only the literal characters"
    );
}

#[rstest]
fn given_a_confirmed_pattern_when_control_s_again_then_it_walks_to_the_next_match() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("foo1 foo22 foo333");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, r"\vfoo[0-9]+");
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    assert_eq!(buffer.caret(), 5, "C-s walked to the next pattern match");
    assert_eq!(buffer.selection(), Some((5, 10)));
}

#[rstest]
fn given_an_unsupported_pattern_when_it_is_typed_then_the_caret_does_not_move() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, r"\v\d");
    assert_eq!(buffer.caret(), 0, "a refused pattern moves nothing");
    assert_eq!(buffer.selection(), None, "and leaves no match marked");
}

#[rstest]
fn given_a_pattern_replacement_when_all_is_answered_then_every_match_is_written() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a1 b22 c333");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, r"\v[0-9]+");
    press(&mut emacs, &mut buffer, Key::ch('/'));
    keys(&mut emacs, &mut buffer, "#");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('!'));
    assert_eq!(buffer.text(), "a# b# c#", "the pattern replaced every run");
}

#[rstest]
fn given_words_fed_from_outside_when_control_y_arrives_then_the_words_land_in_the_draft() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    emacs.feed_words("hello ");
    press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
    assert_eq!(buffer.text(), "one hello two");
}

#[rstest]
fn given_words_fed_from_outside_when_control_y_arrives_then_the_ring_keeps_them() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one");
    emacs.feed_words("hello");
    press(&mut emacs, &mut buffer, Key::ch('y').ctrl());
    assert_eq!(emacs.killed(), "hello");
}

#[rstest]
fn given_a_kill_then_words_fed_from_outside_when_yank_arrives_then_the_fed_words_win() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    emacs.feed_words("outside");
    assert_eq!(emacs.killed(), "outside");
}

// The mark keys and the C-x family, as a host finds them.

#[rstest]
fn given_words_when_meta_at_arrives_then_the_first_word_is_marked() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('@').alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.mark(),
        Some(3),
        "mark-word did not mark the word's end"
    );
    assert_eq!(buffer.caret(), 0, "mark-word moved the caret");
    assert_eq!(buffer.selection(), Some((0, 3)));
}

#[rstest]
fn given_a_marked_word_when_meta_at_arrives_again_then_the_mark_extends() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    assert_eq!(
        buffer.mark(),
        Some(7),
        "a second mark-word did not extend the mark"
    );
    assert_eq!(buffer.caret(), 0, "the caret moved while marking words");
    assert_eq!(buffer.selection(), Some((0, 7)));
}

#[rstest]
fn given_text_after_a_marked_word_when_a_motion_arrives_then_another_meta_at_starts_fresh() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    assert_eq!(
        buffer.mark(),
        Some(3),
        "the new mark-word did not start at the caret"
    );
    assert_eq!(buffer.caret(), 1);
}

#[rstest]
fn given_a_marked_region_when_control_g_arrives_then_the_mark_is_gone() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    assert_eq!(buffer.selection(), Some((0, 3)));
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('g').ctrl()),
        Outcome::Host(Command::Cancel),
        "the quit is still the host's to answer"
    );
    assert_eq!(buffer.mark(), None, "C-g left the mark standing");
    assert_eq!(buffer.selection(), None, "C-g left the region active");
    // The run of mark-words ended with the quit: the next `M-@` plants a
    // fresh mark here rather than extending the one that was cleared.
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    assert_eq!(buffer.mark(), Some(3), "the cleared mark-word run went on");
}

#[rstest]
fn given_a_marked_region_when_escape_arrives_then_the_mark_is_gone() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    assert!(buffer.selection().is_some(), "C-Space did not set the mark");
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::escape()),
        Outcome::Host(Command::Cancel)
    );
    assert_eq!(buffer.mark(), None, "Escape left the mark standing");
}

#[rstest]
fn given_paragraphs_when_meta_h_arrives_then_the_caret_s_paragraph_is_marked() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two\n\nthree four");
    buffer.set_caret(1);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('h').alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.selection(),
        Some((0, 8)),
        "the paragraph was not marked"
    );
}

#[rstest]
fn given_a_kill_when_control_x_u_arrives_then_the_edit_is_taken_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    assert_eq!(buffer.text(), "one ");
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('u'));
    assert_eq!(buffer.text(), "one two", "C-x u did not undo the kill");
}

#[rstest]
fn given_a_kill_when_control_x_control_u_arrives_then_the_edit_is_taken_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    assert_eq!(buffer.text(), "one two", "C-x C-u did not undo the kill");
}

#[rstest]
fn given_a_mark_when_control_x_x_arrives_without_control_then_the_ends_trade() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    buffer.toggle_mark();
    buffer.last();
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('x'));
    assert_eq!(buffer.caret(), 0, "C-x x did not trade the ends");
}

#[rstest]
fn given_a_prefix_when_pending_is_read_then_it_names_the_key_still_waited_for() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one");
    assert_eq!(emacs.pending(), None);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    assert_eq!(emacs.pending(), Some('x'), "C-x is not waiting");
    press(&mut emacs, &mut buffer, Key::ch('h'));
    assert_eq!(emacs.pending(), None, "the prefix outlived its command");
}

#[rstest]
fn given_the_emacs_help_when_it_is_read_then_the_mark_keys_are_named() {
    let rows = pearl_emacs::help();
    let keys: Vec<&str> = rows.iter().map(|(keys, _)| *keys).collect();
    for named in ["M-@", "M-h", "C-x u"] {
        assert!(
            keys.iter().any(|row| row.contains(named)),
            "{named} is not in the help: {keys:?}"
        );
    }
}

#[rstest]
fn given_a_plain_terminal_when_unreachable_is_asked_then_control_meta_at_is_reported() {
    let found = pearl_emacs::unreachable(Encoding::Plain);
    assert!(
        found.iter().any(|row| row.key == Key::ch('@').ctrl().alt()),
        "C-M-@ is missing from the unreachable keys"
    );
}

#[rstest]
fn given_a_pair_when_control_meta_at_arrives_then_the_whole_pair_is_marked() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("call (one two) next");
    buffer.set_caret(7);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('@').ctrl().alt()),
        Outcome::Handled
    );
    assert_eq!(buffer.selection(), Some((5, 14)), "the pair was not marked");
}

#[rstest]
fn given_no_pair_when_control_meta_at_arrives_then_a_word_is_marked() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('@').ctrl().alt()),
        Outcome::Handled
    );
    assert_eq!(
        buffer.selection(),
        Some((0, 3)),
        "no word stood in for a pair"
    );
}

#[rstest]
fn given_a_marked_word_when_control_w_arrives_then_the_word_goes_to_the_ring() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    press(&mut emacs, &mut buffer, Key::ch('w').ctrl());
    assert_eq!(
        buffer.text(),
        " three",
        "only the two marked words should go"
    );
    assert_eq!(emacs.killed(), "one two");
}

#[rstest]
fn given_a_mark_on_an_indented_line_when_meta_m_arrives_then_the_indent_is_selected() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("α\n \ttext");
    buffer.set_caret(2);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('m').alt());
    assert_eq!(buffer.selection(), Some((2, 4)));
}

#[rstest]
#[case('f', 0, 14)]
#[case('b', 14, 2)]
fn given_a_mark_when_crossing_two_expressions_then_the_nested_list_and_word_are_selected(
    #[case] key: char,
    #[case] start: usize,
    #[case] end: usize,
) {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("  (a [b]) café end");
    buffer.set_caret(start);
    press(&mut emacs, &mut buffer, Key::ch(' ').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('2').alt());
    press(&mut emacs, &mut buffer, Key::ch(key).ctrl().alt());
    assert_eq!(buffer.caret(), end);
    assert_eq!(buffer.mark(), Some(start));
}

#[rstest]
fn given_a_marked_expression_when_marking_two_more_then_only_the_mark_moves() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one (\")\") café end");
    buffer.set_caret(0);
    let mark = Key::ch(' ').ctrl().alt();
    press(&mut emacs, &mut buffer, mark);
    assert_eq!(buffer.mark(), Some(3));
    press(&mut emacs, &mut buffer, Key::ch('2').alt());
    press(&mut emacs, &mut buffer, mark);
    assert_eq!(buffer.caret(), 0);
    assert_eq!(buffer.mark(), Some(14));
}

#[rstest]
fn given_two_marked_words_when_cutting_then_the_count_does_not_reach_the_cut() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('2').alt());
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('w').ctrl()),
        Outcome::Handled
    );
    assert_eq!(emacs.killed(), "one two");
    assert_eq!(buffer.text(), " three");
}

#[rstest]
fn given_a_counted_expression_kill_when_undoing_then_both_expressions_return() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("  (a [b]) café end");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('2').alt());
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl().alt());
    assert_eq!(emacs.killed(), "  (a [b]) café");
    assert_eq!(buffer.text(), " end");
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "  (a [b]) café end");
}

#[rstest]
fn given_an_unclosed_list_when_killing_an_expression_then_nothing_is_taken() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("  (bad");
    buffer.set_caret(0);
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('k').ctrl().alt()),
        Outcome::Ignored
    );
    assert_eq!(buffer.text(), "  (bad");
    assert_eq!(emacs.killed(), "");
}

#[rstest]
fn given_a_counted_zap_when_repeating_then_the_same_target_and_count_join_the_kill() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("aλbλcλdλe");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('2'));
    press(&mut emacs, &mut buffer, Key::ch('z').alt());
    assert_eq!(emacs.pending(), Some('z'));
    press(&mut emacs, &mut buffer, Key::ch('λ'));
    assert_eq!(buffer.text(), "cλdλe");
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('z'));
    assert_eq!(buffer.text(), "e");
    assert_eq!(emacs.killed(), "aλbλcλdλ");
}

#[rstest]
fn given_a_counted_zap_when_repeating_with_one_then_only_the_next_comma_goes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a,b,c,d,e");
    buffer.set_caret(0);
    for key in [
        Key::ch('u').ctrl(),
        Key::ch('2'),
        Key::ch('z').alt(),
        Key::ch(','),
    ] {
        press(&mut emacs, &mut buffer, key);
    }
    press(&mut emacs, &mut buffer, Key::ch('1').alt());
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('z'));
    assert_eq!(buffer.text(), "d,e");
    assert_eq!(emacs.killed(), "a,b,c,");
}

#[rstest]
fn given_a_marked_word_when_marking_two_more_then_the_first_word_stays_selected() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two three four");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    press(&mut emacs, &mut buffer, Key::ch('2').alt());
    press(&mut emacs, &mut buffer, Key::ch('@').alt());
    assert_eq!(buffer.selection(), Some((0, 13)));
}

#[rstest]
fn given_two_lists_when_marking_both_then_the_pair_mark_spans_the_gap() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("(one) [two] three");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('2').alt());
    press(&mut emacs, &mut buffer, Key::ch('@').ctrl().alt());
    assert_eq!(buffer.selection(), Some((0, 11)));
}

#[rstest]
fn given_a_missing_second_target_when_zapping_then_neither_text_nor_next_motion_takes_the_count() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('2').alt());
    press(&mut emacs, &mut buffer, Key::ch('z').alt());
    press(&mut emacs, &mut buffer, Key::ch('e'));
    assert_eq!(buffer.text(), "one");
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    assert_eq!(buffer.caret(), 1);
}

#[rstest]
fn given_a_draft_when_cu_end_then_the_caret_lands_six_tenths_in() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('>').alt());
    assert_eq!(buffer.caret(), 60);
}

#[rstest]
fn given_a_draft_when_cu_one_end_then_the_caret_lands_nine_tenths_in() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    for key in [Key::ch('u').ctrl(), Key::ch('1'), Key::ch('>').alt()] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.caret(), 90);
}

#[rstest]
fn given_a_draft_when_cu_start_then_the_caret_lands_four_tenths_in() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('<').alt());
    assert_eq!(buffer.caret(), 40);
}

#[rstest]
fn given_a_draft_when_cu_one_start_then_the_caret_lands_one_tenth_in() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    for key in [Key::ch('u').ctrl(), Key::ch('1'), Key::ch('<').alt()] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.caret(), 10);
}

#[rstest]
fn given_a_draft_when_end_without_a_count_then_the_caret_still_lands_at_the_end() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    press(&mut emacs, &mut buffer, Key::ch('>').alt());
    assert_eq!(buffer.caret(), 100);
}

#[rstest]
fn given_a_draft_when_end_with_zero_then_the_caret_lands_at_the_end() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    press(&mut emacs, &mut buffer, Key::ch('0').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('>').alt());
    assert_eq!(buffer.caret(), 100);
}

#[rstest]
fn given_a_draft_when_end_past_ten_tenths_then_the_caret_lands_at_the_start() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    for key in [
        Key::ch('u').ctrl(),
        Key::ch('2'),
        Key::ch('0'),
        Key::ch('>').alt(),
    ] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.caret(), 0);
}

#[rstest]
fn given_a_multibyte_draft_when_cu_one_start_then_the_count_is_in_characters() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("猫".repeat(10));
    for key in [Key::ch('u').ctrl(), Key::ch('1'), Key::ch('<').alt()] {
        press(&mut emacs, &mut buffer, key);
    }
    assert_eq!(buffer.caret(), 1);
    assert_eq!(buffer.text(), "猫".repeat(10));
}

#[rstest]
fn given_a_planted_mark_when_cu_end_then_the_mark_stays_where_it_was() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("0123456789".repeat(10));
    buffer.set_mark(20);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('>').alt());
    assert_eq!(buffer.caret(), 60);
    assert_eq!(buffer.mark(), Some(20));
}

#[rstest]
fn given_a_run_of_typed_characters_when_undo_arrives_then_the_whole_run_returns() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("");
    for c in "hello".chars() {
        press(&mut emacs, &mut buffer, Key::ch(c));
    }
    assert_eq!(buffer.text(), "hello");
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "", "consecutive self-inserts are one step");
}

#[rstest]
fn given_a_typed_word_then_a_motion_then_more_writing_when_undo_arrives_then_each_run_goes_apart() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("");
    for c in "ab".chars() {
        press(&mut emacs, &mut buffer, Key::ch(c));
    }
    press(&mut emacs, &mut buffer, Key::ch('b').ctrl());
    for c in "cd".chars() {
        press(&mut emacs, &mut buffer, Key::ch(c));
    }
    assert_eq!(buffer.text(), "acdb");
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "ab");
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "");
}

#[rstest]
fn given_a_rectangle_string_command_when_undo_arrives_then_every_row_returns() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    buffer.set_caret(4);
    buffer.set_mark(0);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('t'));
    for c in "-".chars() {
        press(&mut emacs, &mut buffer, Key::ch(c));
    }
    press(&mut emacs, &mut buffer, Key::enter());
    assert_eq!(buffer.text(), "-one\n-two");
    press(&mut emacs, &mut buffer, Key::ch('/').ctrl());
    assert_eq!(buffer.text(), "one\ntwo", "the rectangle write is one step");
}

#[rstest]
fn given_a_half_typed_chord_when_control_g_arrives_then_the_chord_is_cancelled() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("");
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    assert_eq!(emacs.pending(), Some('x'));
    assert_eq!(
        press(&mut emacs, &mut buffer, Key::ch('g').ctrl()),
        Outcome::Handled
    );
    assert_eq!(emacs.pending(), None);
    press(&mut emacs, &mut buffer, Key::ch('a'));
    assert_eq!(buffer.text(), "a");
}

#[rstest]
fn given_a_live_search_when_the_draft_has_matches_then_the_host_can_draw_them_all() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    for c in "one".chars() {
        press(&mut emacs, &mut buffer, Key::ch(c));
    }
    assert_eq!(emacs.query_matches(&buffer), vec![(0, 3), (8, 11)]);
    assert_eq!(emacs.query_error(), None);
}

#[rstest]
fn given_a_refused_pattern_when_the_search_is_live_then_the_host_gets_the_reason() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    for c in "\\v(".chars() {
        press(&mut emacs, &mut buffer, Key::ch(c));
    }
    assert!(emacs.query_error().is_some());
    assert!(emacs.query_matches(&buffer).is_empty());
}

#[rstest]
fn given_control_meta_w_before_a_kill_when_two_cuts_happen_then_the_ring_joins_them() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    assert_eq!(buffer.text(), "\ntwo");
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('w').ctrl().alt());
    press(&mut emacs, &mut buffer, Key::ch('k').ctrl());
    assert_eq!(emacs.killed(), "onetwo");
}

#[rstest]
fn given_control_meta_s_when_a_pattern_is_typed_then_the_lite_dialect_searches() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a12b345");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl().alt());
    keys(&mut emacs, &mut buffer, r"\d+");
    let query = emacs.query().expect("a regexp search is live");
    assert_eq!(query.prompt(), "Regexp I-search: ");
    assert_eq!(query.text(), r"\v\d+");
    assert_eq!(buffer.caret(), 1);
    assert_eq!(buffer.selection(), Some((1, 3)));
    assert_eq!(emacs.query_error(), None);
}

#[rstest]
fn given_control_meta_percent_when_a_pattern_is_typed_then_every_match_is_replaced() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a1 b22 c333");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('%').ctrl().alt());
    keys(&mut emacs, &mut buffer, r"\d+");
    press(&mut emacs, &mut buffer, Key::ch('/'));
    keys(&mut emacs, &mut buffer, "#");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('!'));
    assert_eq!(buffer.text(), "a# b# c#");
}

#[rstest]
fn given_a_negative_argument_when_a_motion_arrives_then_it_walks_the_other_way() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('-').alt());
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    assert_eq!(buffer.caret(), 3);
    press(&mut emacs, &mut buffer, Key::ch('-').alt());
    press(&mut emacs, &mut buffer, Key::ch('3'));
    press(&mut emacs, &mut buffer, Key::ch('f').ctrl());
    assert_eq!(buffer.caret(), 0);
}

#[rstest]
fn given_a_live_search_when_meta_r_arrives_then_the_query_becomes_a_pattern() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a12b");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, r"\d+");
    assert_eq!(
        buffer.selection(),
        None,
        "a literal backslash-d finds nothing"
    );
    press(&mut emacs, &mut buffer, Key::ch('r').alt());
    assert_eq!(buffer.selection(), Some((1, 3)));
    assert!(emacs.query().expect("query").text().starts_with("\\v"));
}

#[rstest]
fn given_a_live_search_when_meta_c_arrives_then_case_folds() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("Hello");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "hello");
    assert_eq!(buffer.selection(), None);
    press(&mut emacs, &mut buffer, Key::ch('c').alt());
    assert_eq!(buffer.selection(), Some((0, 5)));
}

#[rstest]
fn given_a_nested_list_when_control_meta_u_and_d_arrive_then_the_level_moves() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("(a (b) c)");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('u').ctrl().alt());
    assert_eq!(buffer.caret(), 3);
    press(&mut emacs, &mut buffer, Key::ch('d').ctrl().alt());
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_two_expressions_when_control_meta_t_arrives_then_they_trade_places() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("foo bar");
    buffer.set_caret(3);
    press(&mut emacs, &mut buffer, Key::ch('t').ctrl().alt());
    assert_eq!(buffer.text(), "bar foo");
}

#[rstest]
fn given_a_marked_rectangle_when_open_rectangle_arrives_then_each_row_gains_blanks() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("ab\ncd");
    buffer.set_caret(1);
    buffer.set_mark(3);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('o'));
    assert_eq!(buffer.text(), "  ab\n  cd");
}

#[rstest]
fn given_a_marked_rectangle_when_number_rectangle_arrives_then_rows_are_numbered() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("ab\ncd");
    buffer.set_caret(1);
    buffer.set_mark(3);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('N'));
    assert_eq!(emacs.rect_input().as_deref(), Some("Number rectangle: "));
    press(&mut emacs, &mut buffer, Key::ch('1'));
    press(&mut emacs, &mut buffer, Key::enter());
    assert_eq!(buffer.text(), "1ab\n2cd");
}

#[rstest]
fn given_a_register_when_the_region_is_copied_and_inserted_then_the_words_come_back() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("hello world");
    buffer.set_caret(5);
    buffer.set_mark(0);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('s'));
    press(&mut emacs, &mut buffer, Key::ch('a'));
    buffer.set_caret(11);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('i'));
    press(&mut emacs, &mut buffer, Key::ch('a'));
    assert_eq!(buffer.text(), "hello worldhello");
}

#[rstest]
fn given_a_regexp_replace_with_groups_when_answered_then_the_capture_is_written() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a1 b22");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('%').ctrl().alt());
    keys(&mut emacs, &mut buffer, r"(\d+)");
    press(&mut emacs, &mut buffer, Key::ch('/'));
    keys(&mut emacs, &mut buffer, r"[\1]");
    press(&mut emacs, &mut buffer, Key::enter());
    press(&mut emacs, &mut buffer, Key::ch('!'));
    assert_eq!(buffer.text(), "a[1] b[22]");
}

#[rstest]
fn given_a_confirmed_search_when_meta_g_h_toggles_then_the_highlight_follows() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "one");
    press(&mut emacs, &mut buffer, Key::enter());
    assert_eq!(emacs.search_matches(&buffer), vec![(0, 3), (8, 11)]);
    press(&mut emacs, &mut buffer, Key::ch('g').alt());
    press(&mut emacs, &mut buffer, Key::ch('h'));
    assert!(emacs.search_matches(&buffer).is_empty());
    press(&mut emacs, &mut buffer, Key::ch('g').alt());
    press(&mut emacs, &mut buffer, Key::ch('h'));
    assert_eq!(emacs.search_matches(&buffer), vec![(0, 3), (8, 11)]);
}

#[rstest]
fn given_a_replace_prompt_when_meta_r_arrives_then_the_pattern_dialect_is_on() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("a12b");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('%').alt());
    keys(&mut emacs, &mut buffer, r"\d+");
    assert_eq!(buffer.selection(), None);
    press(&mut emacs, &mut buffer, Key::ch('r').alt());
    let query = emacs.query().expect("replace is live");
    assert_eq!(query.prompt(), "Query replace regexp: ");
    assert!(query.text().starts_with("\\v"));
    assert_eq!(buffer.selection(), Some((1, 3)));
}

#[rstest]
fn given_a_negative_count_when_meta_k_arrives_then_the_previous_sentence_is_killed() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("One. Two. Three.");
    buffer.set_caret(16);
    press(&mut emacs, &mut buffer, Key::ch('-').alt());
    press(&mut emacs, &mut buffer, Key::ch('k').alt());
    assert_eq!(buffer.text(), "One. Two. ");
}

#[rstest]
fn given_the_help_when_it_is_read_in_chinese_then_every_row_has_a_translation() {
    let en = pearl_emacs::help();
    let zh = pearl_emacs::help_zh();
    assert_eq!(en.len(), zh.len());
    for ((en_key, _), (zh_key, zh_text)) in en.iter().zip(zh.iter()) {
        assert_eq!(en_key, zh_key);
        assert!(
            zh_text
                .chars()
                .any(|c| ('\u{4e00}'..='\u{9fff}').contains(&c))
        );
    }
}

#[rstest]
fn given_a_bookmark_when_it_is_jumped_to_then_the_caret_returns() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('m'));
    press(&mut emacs, &mut buffer, Key::ch('a'));
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('b'));
    press(&mut emacs, &mut buffer, Key::ch('a'));
    assert_eq!(buffer.caret(), 0);
}

#[rstest]
fn given_a_point_register_when_it_is_jumped_to_then_the_caret_returns() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\ntwo");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch(' '));
    press(&mut emacs, &mut buffer, Key::ch('b'));
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('j'));
    press(&mut emacs, &mut buffer, Key::ch('b'));
    assert_eq!(buffer.caret(), 4);
}

#[rstest]
fn given_a_cached_search_when_the_draft_changes_then_the_matches_are_recomputed() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one two one");
    buffer.set_caret(0);
    press(&mut emacs, &mut buffer, Key::ch('s').ctrl());
    keys(&mut emacs, &mut buffer, "one");
    press(&mut emacs, &mut buffer, Key::enter());
    assert_eq!(emacs.search_matches(&buffer).len(), 2);
    buffer.insert("one ");
    assert_eq!(emacs.search_matches(&buffer).len(), 3);
}

#[rstest]
fn given_blank_lines_around_the_caret_when_control_x_control_o_arrives_then_they_collapse() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("one\n\n\ntwo");
    buffer.set_caret(4);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('o'));
    assert_eq!(buffer.text(), "one\n\ntwo");
    let mut next = Emacs::new();
    let mut other = Buffer::new("one\ntwo\n\nthree");
    other.set_caret(5);
    press(&mut next, &mut other, Key::ch('x').ctrl());
    press(&mut next, &mut other, Key::ch('o'));
    assert_eq!(other.text(), "one\ntwo\nthree");
}

#[rstest]
fn given_a_rectangle_string_when_backspace_arrives_then_the_last_character_goes() {
    let mut emacs = Emacs::new();
    let mut buffer = Buffer::new("ab\ncd");
    buffer.set_caret(1);
    buffer.set_mark(3);
    press(&mut emacs, &mut buffer, Key::ch('x').ctrl());
    press(&mut emacs, &mut buffer, Key::ch('r'));
    press(&mut emacs, &mut buffer, Key::ch('t'));
    keys(&mut emacs, &mut buffer, "xy");
    press(&mut emacs, &mut buffer, Key::new(Code::Backspace));
    assert_eq!(emacs.rect_input().as_deref(), Some("String rectangle: x"));
    press(&mut emacs, &mut buffer, Key::enter());
    assert_eq!(buffer.text(), "xab\nxcd");
}
