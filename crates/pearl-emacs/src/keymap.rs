//! The default key table and the host-facing descriptions of it.

use pearl_text::{Code, Command, Encoding, Key, KeyMap, Unreachable};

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
        (Key::ch('c').ctrl(), Command::CopySelection),
        (Key::ch('v').ctrl(), Command::Yank),
        (Key::ch('c').ctrl().shift(), Command::CopySelection),
        (Key::ch('x').ctrl().shift(), Command::KillSelection),
        (Key::ch('v').ctrl().shift(), Command::Yank),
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
        (Key::ch('l').ctrl(), Command::Recenter),
        // Outside emacs's own vocabulary: `M-e` moves a sentence and `C-x e`
        // plays a macro, so the system editor takes a chord emacs never gave
        // a meaning to.
        (Key::ch('E').alt(), Command::ExternalEditor),
        (Key::escape(), Command::Cancel),
        (Key::ch('g').ctrl(), Command::Cancel),
    ] {
        map = map.bind(key, command);
    }
    map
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
        for character in ['c', 'x', 'v'] {
            found.push(Unreachable {
                key: Key::ch(character).ctrl().shift(),
                why: "a plain terminal drops Shift from a control letter",
            });
        }
        // `C-M-@` needs both modifiers on @; a plain terminal folds C-@ to
        // NUL, the byte it already spends on C-Space, before Alt can count.
        let key = Key::ch('@').ctrl().alt();
        if !found.iter().any(|seen| seen.key == key) {
            found.push(Unreachable {
                key,
                why: "C-@ arrives as NUL, like C-Space",
            });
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
        ("M-m", "the first nonblank on this line"),
        (
            "C-M-f|C-M-b|C-M-u|C-M-d|C-M-t",
            "cross expressions, move out of/into a list, trade two",
        ),
        (
            "C-M-SPC|C-M-k",
            "extend the mark by expression, or kill one (with a count)",
        ),
        (
            "M-z",
            "kill through the next typed character, counting occurrences",
        ),
        ("M-f|M-b", "one word forward and back"),
        (
            "M-a|M-e",
            "the start and the end of the sentence, with a count to cross more",
        ),
        (
            "M-{|M-}",
            "the start of the previous and next paragraph, blank runs skipped",
        ),
        (
            "M-\\|M-SPC",
            "take the horizontal space around the caret, or leave one blank",
        ),
        (
            "M-q",
            "fold the caret's paragraph into lines that fit the host's width",
        ),
        (
            "M-u|M-l|M-c|M-t",
            "upper, lower or capitalize a region or word; trade two words",
        ),
        (
            "M-k",
            "kill through the end of the sentence, or several with a count",
        ),
        ("M-^", "join the line above onto this one"),
        (
            "C-k|C-y",
            "kill to line end, put it back, and walk back through older kills",
        ),
        ("M-y", "put back the kill before the one just put back"),
        ("C-M-w", "make the next kill join the one before it"),
        ("C-w|M-w", "cut and copy the marked words"),
        ("C-c|C-S-x|C-v", "copy, cut or paste through the kill ring"),
        ("M-d|M-\u{232b}", "kill the next word and the word behind"),
        (
            "M-@|M-h",
            "mark the next word, or the caret's paragraph; another M-@ takes one more word",
        ),
        (
            "C-M-@",
            "mark the balanced pair under the caret, or the word when there is none",
        ),
        (
            "C-u|C-3|M--",
            "a number: repeat next command, N/10 at M-< and M->; M-- goes the other way",
        ),
        (
            "C-l",
            "put the caret's row mid-screen, then at the top and the bottom; the host owns the view",
        ),
        ("C-0 C-k", "kill back to the start of the line"),
        (
            "C-d|C-t",
            "delete the character under the caret, or swap two characters",
        ),
        (
            "C-o|C-x C-o",
            "open a line above, or collapse the blank lines around the caret",
        ),
        (
            "M-<|M->",
            "the start and the end of the draft; C-u puts the caret N/10 of the way from that end",
        ),
        (
            "M-g M-g|M-g g",
            "ask for a line number and go to that line's first character",
        ),
        (
            "C-s|C-r",
            "search forward/back; M-r pattern, M-c case, C-w word, Enter keep, C-g cancel",
        ),
        ("M-p|M-n", "in a search, recall older or newer queries"),
        (
            "M-%",
            "replace one by one (\\1 is a group): y writes, n skips, ! all, q stops",
        ),
        (
            "C-M-s|C-M-r",
            "regexp search forward or back in the lite pattern dialect",
        ),
        (
            "C-M-%",
            "regexp query-replace: the same two halves, with a pattern",
        ),
        ("C-/|C-x u", "undo"),
        ("M-_", "put back what undo took"),
        ("C-x (|C-x )", "begin and end a keyboard macro"),
        ("C-x e", "play the last keyboard macro"),
        (
            "M-E",
            "edit the draft in the system editor; a host runs $VISUAL or $EDITOR",
        ),
        (
            "C-x z",
            "do the last writing command again, with a number of your own",
        ),
        (
            "C-Space",
            "plant the mark; C-u C-Space walks back through older marks",
        ),
        ("C-x h", "mark the whole draft"),
        (
            "C-x C-x|C-x C-t",
            "trade the caret with the mark, or this line with the one above",
        ),
        (
            "C-x r d|k|t|y|o|N|s|i",
            "delete, kill, write, put back, open, number, register; m/b bookmarks, SPC/j points",
        ),
        (
            "C-j",
            "break the line, where the terminal tells it from C-m",
        ),
        ("Tab|Esc", "leave the words, and put them down"),
    ]
}

/// The same keys as [`help`], with their meanings in Chinese for a host that
/// draws its help in that language.
pub fn help_zh() -> Vec<(&'static str, &'static str)> {
    let meanings: [&'static str; 46] = [
        "行首和行尾",
        "前后一个字符，上下移动一行",
        "移动到本行第一个非空白",
        "跨过表达式、进出列表、交换两个表达式",
        "按表达式扩展标记，或删除一个（可带计数）",
        "删除到下一个输入的字符，并计数出现次数",
        "向前/向后一个词",
        "句首和句尾，计数可跨多句",
        "上一段和下一段的开头，跳过空行",
        "删除光标周围的水平空白，或留下一个空格",
        "把光标所在段落重排到宿主宽度",
        "区域或词大小写转换；交换两个词",
        "删除到句尾，可带计数删除多句",
        "把上一行并入本行",
        "删除到行尾、粘贴回来，并在更早的 kill 间回溯",
        "放回上一次 kill 之前的 kill",
        "让下一次 kill 并入上一条",
        "剪切或复制已标记的词",
        "通过 kill ring 复制、剪切或粘贴",
        "删除后一个词和前一个词",
        "标记下一个词或当前段落；再次 M-@ 多取一个词",
        "标记光标处的平衡配对，没有时标记词",
        "数字参数：重复下一命令，M-< / M-> 走 N/10；M-- 反向",
        "把光标行放到屏幕中间、顶部和底部；视图归宿主",
        "删除到行首",
        "删除光标处字符，或交换两个字符",
        "在上方开一行，或合并光标周围的空行",
        "草稿开头和结尾；C-u 从该端走 N/10",
        "询问行号并跳到该行首字符",
        "向前/向后搜索；M-r 正则，M-c 折叠大小写，C-w 取词，Enter 保留，C-g 取消",
        "在搜索中回忆更早或更新的查询",
        "逐项替换（\\1 是捕获组）：y 写入，n 跳过，! 全部，q 停止",
        "用 lite 正则方言向前/向后搜索",
        "正则 query-replace：同样的两半，使用模式",
        "撤销",
        "重做撤销",
        "开始和结束键盘宏",
        "播放最后一次键盘宏",
        "在系统编辑器中编辑草稿；由宿主运行 $VISUAL 或 $EDITOR",
        "再次执行上次写入命令，可带自己的计数",
        "设置标记；C-u C-Space 在旧标记间回溯",
        "标记整个草稿",
        "交换光标和标记，或与上一行交换当前行",
        "矩形：删除、剪切、写入、放回、打开、编号、寄存器；m/b 书签，SPC/j 位置",
        "换行，终端能区分 C-m 时可用",
        "离开输入并放下草稿",
    ];
    let rows = help();
    assert_eq!(
        rows.len(),
        meanings.len(),
        "every help row needs a translation"
    );
    rows.into_iter()
        .zip(meanings)
        .map(|((keys, _), zh)| (keys, zh))
        .collect()
}
