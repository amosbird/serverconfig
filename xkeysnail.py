# -*- coding: utf-8 -*-

import re
from xkeysnail.transform import *

# define timeout for multipurpose_modmap
define_timeout(0.4)

# # [Multipurpose modmap] Give a key two meanings. A normal key when pressed and
# # released, and a modifier key when held down with another key. See Xcape,
# # Carabiner and caps2esc for ideas and concept.
define_multipurpose_modmap(
    {
        Key.LEFT_CTRL: [Key.ESC, Key.LEFT_CTRL],
        Key.RIGHT_SHIFT: [Key.ENTER, Key.RIGHT_SHIFT],
        Key.HENKAN: [Key.BACKSPACE, Key.HENKAN],
        Key.RIGHT_ALT: [Key.RIGHT_ALT, Key.RIGHT_ALT], # Customized in transform.py
    }
)

# define_conditional_multipurpose_modmap(re.compile("discord|TelegramDesktop|Wine"),
#     {Key.LEFT_CTRL: [Key.ESC, Key.LEFT_CTRL],
#      Key.RIGHT_SHIFT: [Key.ENTER, Key.RIGHT_SHIFT]}
# )
# # [Conditional multipurpose modmap] Multipurpose modmap in certain conditions,
# # such as for a particular device.
# define_conditional_multipurpose_modmap(lambda wm_class, device_name: device_name.startswith("Microsoft"), {
#    # Left shift is open paren when pressed and released.
#    # Left shift when held down.
#    Key.LEFT_SHIFT: [Key.KPLEFTPAREN, Key.LEFT_SHIFT],

#    # Right shift is close paren when pressed and released.
#    # Right shift when held down.
#    Key.RIGHT_SHIFT: [Key.KPRIGHTPAREN, Key.RIGHT_SHIFT]
# })

# Emacs-like keybindings in non-Emacs applications
define_keymap(
    re.compile("discord"),
    {
        # Cursor
        K("C-b"): with_mark(K("left")),
        K("C-f"): with_mark(K("right")),
        K("C-k"): with_mark(K("up")),
        K("C-j"): with_mark(K("down")),
        K("C-h"): with_mark(K("backspace")),
        K("LM-b"): with_mark(K("RC-left")),
        K("LM-f"): with_mark(K("RC-right")),
        K("C-a"): with_mark(K("home")),
        K("C-e"): with_mark(K("end")),
        K("LM-v"): with_mark(K("page_up")),
        K("C-v"): with_mark(K("page_down")),
        K("C-o"): [K("LShift-end"), K("delete"), set_mark(False)],
        K("C-u"): [K("LShift-home"), K("backspace"), set_mark(False)],
        K("C-i"): K("tab"),
        K("C-d"): [K("delete"), set_mark(False)],
        K("LM-d"): [K("RC-delete"), set_mark(False)],
        K("C-space"): set_mark(True),
        K("C-g"): [K("esc"), set_mark(False)],
        K("LM-backspace"): K("RC-backspace"),
        K("LM-d"): K("RC-delete"),
        K("C-comma"): K("RM-up"),
        K("C-dot"): K("RM-down"),
        K("LM-comma"): K("RC-RM-up"),
        K("LM-dot"): K("RC-RM-down"),
        K("C-s"): [K("RC-f"), set_mark(False)],
        K("LM-j"): [K("end"), K("Shift-slash"), K("enter"), set_mark(False)],
        K("LM-Shift-key_5"): K("RC-h"),
        K("C-key_2"): K("RC-i"),
        K("LM-g"): K("RC-k"),
    },
    "Discord Emacs-like keys",
)

# Emacs-like keybindings in non-Emacs applications
define_keymap(
    re.compile("TelegramDesktop"),
    {
        # Cursor
        K("C-b"): with_mark(K("left")),
        K("C-f"): with_mark(K("right")),
        K("C-k"): with_mark(K("up")),
        K("C-j"): with_mark(K("down")),
        K("C-h"): with_mark(K("backspace")),
        K("LM-b"): with_mark(K("RC-left")),
        K("LM-f"): with_mark(K("RC-right")),
        K("C-a"): with_mark(K("home")),
        K("C-e"): with_mark(K("end")),
        K("LM-v"): with_mark(K("page_up")),
        K("C-v"): with_mark(K("page_down")),
        K("C-o"): [K("LShift-end"), K("delete"), set_mark(False)],
        K("C-u"): [K("LShift-home"), K("backspace"), set_mark(False)],
        K("C-i"): K("tab"),
        K("C-d"): [K("delete"), set_mark(False)],
        K("LM-d"): [K("RC-delete"), set_mark(False)],
        K("LM-backspace"): K("RC-backspace"),
        K("LC-key_9"): K("RC-page_up"),
        K("LC-key_0"): K("RC-page_down"),
        K("LM-o"): K("RC-o"),
        K("C-s"): [K("RC-f"), set_mark(False)],
        K("LM-j"): [K("end"), K("LShift-slash"), K("enter"), set_mark(False)],
    },
    "Telegram Emacs-like keys",
)

# Emacs-like keybindings in non-Emacs applications
define_keymap(
    re.compile(r"^(Chromium|Google-chrome|chatgpt|webchat)$"),
    {
        # Cursor
        K("C-k"): with_mark(K("up")),
        K("C-j"): with_mark(K("down")),
        K("C-LM-a"): K("LM-d"),
        K("C-r"): K("C-Shift-t"),
        K("LM-w"): K("C-w"),
        # Use PageUp/PageDown, not Ctrl-Tab: synthetic Tab can land in the newly
        # focused page and move :focus-visible onto the composer (black border).
        K("C-key_0"): K("C-page_down"),
        K("C-key_9"): K("C-page_up"),
        # Chrome zoom is per-origin and sticky, so a mistyped Ctrl goes nowhere.
        K("C-minus"): lambda: None,
        K("C-equal"): lambda: None,
        K("C-Shift-equal"): lambda: None,
    },
    "Chromium Emacs-like keys",
)

# kitty and Emacs bind Super-F1/F2/F3 themselves, so re-emit the combo untranslated.
define_keymap(
    re.compile(r"^(kitty|Emacs)$"),
    {
        K("LSuper-f1"): K("LSuper-f1"),
        K("LSuper-f2"): K("LSuper-f2"),
        K("LSuper-f3"): K("LSuper-f3"),
        K("RSuper-f1"): K("RSuper-f1"),
        K("RSuper-f2"): K("RSuper-f2"),
        K("RSuper-f3"): K("RSuper-f3"),
    },
    "Native zoom keys",
)

# Emacs-like keybindings in non-Emacs applications
define_keymap(
    re.compile("copyq"),
    {
        K("C-k"): K("up"),
        K("C-j"): K("down"),
        K("C-d"): K("delete"),
    },
    "copyq Emacs-like keys",
)

define_keymap(
    re.compile(
        r"^(wecom|WeCom|wechat|WeChat|WeChatAppEx|"
        r"feishu|Feishu|bytedance-feishu|Bytedance-feishu|lark|Lark)$"
    ),
    {
        K("C-k"): K("up"),
        K("C-j"): K("down"),
    },
    "WeCom/WeChat/Feishu up/down keys",
)

define_keymap(
    re.compile(r"^(wecom|WeCom)$"),
    {K(f"C-key_{n}"): [] for n in range(10)},
    "WeCom disable Ctrl+0 zoom reset and Ctrl+1..9 sidebar tab shortcuts",
)

define_keymap(
    re.compile(r"^scrcpy$"),
    {
        K("esc"): K("RM-b"),
    },
    "scrcpy Escape -> Android BACK (RAlt+b)",
)

# Zoom reset/out/in: Super-F1/F2/F3 matches kitty's super+f1/f2/f3 in every other app.
define_keymap(
    None,
    {
        K("Super-f1"): K("C-key_0"),
        K("Super-f2"): K("C-minus"),
        K("Super-f3"): K("C-equal"),
    },
    "Unified zoom keys",
)
