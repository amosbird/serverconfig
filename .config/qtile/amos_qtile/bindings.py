"""Key and mouse builders, with lifecycle-owned deferred input."""

import time

import xcffib.xproto
from libqtile import qtile
from libqtile.backend.base import Window as QtileWindow
from libqtile.backend.x11 import xcbq
from libqtile.config import Click, Drag, Key
from libqtile.lazy import lazy

from . import desktop, runtime, scratchpads


super_r = "mod3"
super_l = "mod4"
mod5 = "mod5"
alt = "mod1"
ctrl = "control"
shift = "shift"
lock = "lock"


def key_is_down(keymap, keycode):
    return bool(keymap[keycode // 8] & (1 << (keycode % 8)))


def flush_pending_inputstr(manager, generation):
    state = runtime.get_state(manager)
    if state["input_generation"] != generation:
        return
    state["input_timer"] = None
    if state["pending_inputstr"] is None:
        return
    keymap = manager.core.conn.conn.core.QueryKeymap().reply().keys
    if state["input_generation"] != generation:
        return
    if any(key_is_down(keymap, keycode) for keycode in state["super_r_keycodes"]):
        state["input_timer"] = manager.call_later(
            0.01, flush_pending_inputstr, manager, generation
        )
        return
    _, command, shell = state["pending_inputstr"]
    state["pending_inputstr"] = None
    manager.spawn(command, shell=shell)


def handle_key_release(self, event):
    state = runtime.get_state(self.qtile)
    pending = state["pending_inputstr"]
    if pending is not None and event.detail in pending[0] and state["input_timer"] is None:
        state["input_timer"] = self.qtile.call_later(
            0.01, flush_pending_inputstr, self.qtile, state["input_generation"]
        )


def defer_inputstr(key, value, shell=False):
    command = f'inputstr "{value}"' if shell else ["inputstr", value]

    @lazy.function
    def defer(manager):
        runtime.cancel_input(manager)
        state = runtime.get_state(manager)
        state["super_r_keycodes"] = manager.core.conn.keysym_to_keycode(xcbq.keysyms["super_r"])
        trigger_keycodes = manager.core.conn.keysym_to_keycode(xcbq.keysyms[key])
        state["pending_inputstr"] = (trigger_keycodes, command, shell)

    return defer()


def enable_key_release_events(manager=None):
    manager = qtile if manager is None else manager
    if hasattr(manager.core, "eventmask"):
        manager.core.eventmask |= xcffib.xproto.EventMask.KeyRelease
        manager.core._root.set_attribute(eventmask=manager.core.eventmask)


_APP_SPAWN_COOLDOWN = 2.0


def _matches_app_window(window, classes, exe_prefix):
    if not isinstance(window, QtileWindow):
        return False
    if desktop.is_app_overlay(window):
        return False
    return desktop.matches_app_suite(window, classes, exe_prefix)


_WECOM_NEXT_UNREAD_ATOM = "_AMOS_WECOM_NEXT_UNREAD"
_WECOM_NEXT_UNREAD_MAGIC = 0x414D4F53
_WECHAT_NEXT_UNREAD_ATOM = "_AMOS_WECHAT_NEXT_UNREAD"
_WECHAT_NEXT_UNREAD_MAGIC = 0x414D4F53


def send_client_message(manager, window, atom_name, data32):
    """Send a format-32 X11 ClientMessage directly to window."""
    core = getattr(manager, "core", None)
    conn = getattr(core, "conn", None)
    atoms = getattr(conn, "atoms", None)
    xwin = getattr(window, "window", None)
    send_event = getattr(xwin, "send_event", None)
    if conn is None or atoms is None or xwin is None or not callable(send_event):
        return False
    atom = atoms[atom_name]
    padded = (list(data32) + [0, 0, 0, 0, 0])[:5]
    payload = xcffib.xproto.ClientMessageData.synthetic(padded, "I" * 5)
    event = xcffib.xproto.ClientMessageEvent.synthetic(
        format=32,
        window=getattr(xwin, "wid", getattr(window, "wid", 0)),
        type=atom,
        data=payload,
    )
    send_event(event)
    flush = getattr(conn, "flush", None)
    if callable(flush):
        flush()
    return True


def focus_or_spawn_app(
    group_name,
    classes,
    exe_prefix,
    spawn_cmd,
    state_key,
    preferred_names=(),
    on_already_focused=None,
):
    @lazy.function
    def activate(manager):
        group = manager.groups_map.get(group_name)
        already_on_group = (
            group is not None
            and getattr(manager, "current_group", None) is group
        )
        app_windows = [
            window for window in manager.windows_map.values()
            if _matches_app_window(window, classes, exe_prefix)
        ]
        if group is not None:
            current = getattr(group, "current_window", None)
            if current is not None and desktop.is_app_overlay(current):
                in_group = [window for window in app_windows if window.group is group]
                if in_group:
                    group.current_window = next(
                        (window for window in in_group if desktop.is_app_primary_window(window)),
                        in_group[0],
                    )
            if not already_on_group:
                group.toscreen()
        if app_windows:
            in_group = [window for window in app_windows if window.group is group]
            migrated = False
            if not in_group and group is not None:
                for window in app_windows:
                    window.togroup(group_name)
                in_group = app_windows
                migrated = True
            primary = next(
                (window for window in in_group if desktop.is_app_primary_window(window)),
                None,
            )
            if group is not None and group.current_window not in in_group:
                target = primary
                if target is None:
                    target = next(
                        (
                            window for window in in_group
                            if getattr(window, "name", None) in preferred_names
                        ),
                        in_group[0],
                    )
                if getattr(target, "minimized", False):
                    desktop.restore_desktop_window(target)
                target.focus(warp=False)
                return
            if group is not None and getattr(group.current_window, "minimized", False):
                desktop.restore_desktop_window(group.current_window)
                group.current_window.focus(warp=False)
                return
            if already_on_group and not migrated and group is not None:
                if primary is not None and group.current_window is not primary:
                    if getattr(primary, "minimized", False):
                        desktop.restore_desktop_window(primary)
                    primary.focus(warp=False)
                    return
                if callable(on_already_focused) and primary is not None:
                    on_already_focused(manager, primary)
            return
        state = runtime.get_state(manager)
        now = time.monotonic()
        if now - state.get(state_key, 0.0) < _APP_SPAWN_COOLDOWN:
            return
        state[state_key] = now
        manager.spawn(spawn_cmd)

    return activate()


def _wecom_jump_next_unread(manager, window):
    send_client_message(manager, window, _WECOM_NEXT_UNREAD_ATOM, [_WECOM_NEXT_UNREAD_MAGIC])


def focus_or_spawn_wecom():
    return focus_or_spawn_app(
        desktop.WECOM_GROUP,
        desktop.WECOM_CLASSES,
        desktop.WECOM_EXE_PREFIX,
        "uniwecom",
        "wecom_last_spawn",
        preferred_names=("企业微信", "WeCom"),
        on_already_focused=_wecom_jump_next_unread,
    )


def _wechat_jump_next_unread(manager, window):
    send_client_message(manager, window, _WECHAT_NEXT_UNREAD_ATOM, [_WECHAT_NEXT_UNREAD_MAGIC])


def focus_or_spawn_wechat():
    return focus_or_spawn_app(
        desktop.WECHAT_GROUP,
        desktop.WECHAT_CLASSES,
        desktop.WECHAT_EXE_PREFIX,
        "wechat",
        "wechat_last_spawn",
        preferred_names=("微信", "WeChat"),
        on_already_focused=_wechat_jump_next_unread,
    )


def _feishu_jump_next_unread(manager, window):
    spawn = getattr(manager, "spawn", None)
    if not callable(spawn):
        return
    wid = getattr(getattr(window, "window", None), "wid", getattr(window, "wid", None))
    cmd = f"feishu-ctl next-unread --wid {int(wid)}" if wid is not None else "feishu-ctl next-unread"
    spawn(cmd)


def focus_or_spawn_feishu():
    return focus_or_spawn_app(
        desktop.FEISHU_GROUP,
        desktop.FEISHU_CLASSES,
        desktop.FEISHU_EXE_PREFIX,
        "feishu",
        "feishu_last_spawn",
        preferred_names=("飞书", "Feishu", "Lark"),
        on_already_focused=_feishu_jump_next_unread,
    )


def close_focused_popup():
    @lazy.function
    def handle(manager):
        window = getattr(manager, "current_window", None)
        action = desktop.esc_action_for_window(window)
        if action == "close":
            window.kill()
        else:
            runtime.sync_esc_close(manager, window=window)

    return handle()


def build_esc_close_key():
    return Key([], "Escape", close_focused_popup())


def build_keys():
    keys = [
        Key([super_r], "e", lazy.spawn("rofi -show emoji -modi emoji")),
        Key(
            [super_r], "a",
            lazy.spawn("kitty -T float /home/amos/git/work/scripts/insert-cluster.sh"),
        ),
        Key([super_r], "c", lazy.spawn("roficalc")),
        Key([super_r, shift], "c", lazy.spawn("colorinsert")),
        Key([super_r], "w", lazy.spawn("rofiurl")),
        Key([super_r], "f", lazy.spawn("copyq toggle")),
        Key([super_r], "0", defer_inputstr("0", "0.0.0.0")),
        Key([super_r], "1", defer_inputstr("1", "127.0.0.1")),
        Key([super_r], "3", lazy.spawn("rofipass")),
        Key([super_r], "4", defer_inputstr("4", "amosbird@gmail.com")),
        Key([super_r], "r", lazy.spawn("rofidbtbl")),
        Key([super_r], "h", lazy.spawn("rofihosts")),
        Key([super_r], "d", lazy.spawn("dshot | copyq copyImage -", shell=True)),
        Key([super_r, shift], "d", lazy.spawn("dshot | uploadimg -", shell=True)),
        Key([super_r], "t", lazy.spawn("dtinput")),
        Key([super_r], "y", lazy.spawn("ocr")),
        Key(
            [super_r], "p",
            lazy.spawn("flameshot gui -r | pngquant - | copyq copyImage -", shell=True),
        ),
        Key(
            [super_r, shift], "p",
            lazy.spawn("flameshot gui -r | pngquant - | uploadimg -", shell=True),
        ),
        Key(
            [super_r], "u",
            lazy.spawn("xclip -selection clipboard -out | upload -", shell=True),
        ),
        Key([super_r], "o", lazy.spawn("openclipboard")),
        Key([super_r], "n", lazy.spawn("rofiphone")),
        Key([super_r, shift], "r", lazy.spawn("teiler")),
        Key(
            [super_r], "g",
            lazy.spawn('url "https://www.google.com/search?pws=0&gl=us&gws_rd=cr&q="'),
        ),
        Key([super_r], "k", defer_inputstr("k", "$(pass show scripts/otp | bash)", shell=True)),
        Key([super_r], "s", lazy.spawn("/home/amos/git/work/scripts/rofitsearch")),
        Key([super_r], "v", lazy.spawn("pavucontrol")),
        Key([ctrl], "F8", lazy.spawn("iwmenu --launcher rofi")),
        Key([ctrl], "F10", lazy.spawn("bzmenu --launcher rofi --interactive")),
        Key([ctrl], "F12", lazy.spawn("reloadtouchpad")),
        Key([super_l, shift], "f", lazy.window.toggle_fullscreen()),
        Key([super_l], "f", lazy.window.toggle_floating()),
        Key([super_l], "z", lazy.spawn("lockscreen")),
        Key([ctrl, alt], "Eisu_toggle", lazy.spawn("toggleaudio")),
        Key([ctrl, alt], "1", scratchpads.toggle_scratchpad("ioa")),
        Key([ctrl, alt], "2", focus_or_spawn_wecom()),
        Key([ctrl, alt], "3", focus_or_spawn_wechat()),
        Key([ctrl, alt], "4", focus_or_spawn_feishu()),
        Key([ctrl, alt], "8", scratchpads.toggle_scratchpad("chatgpt")),
        Key([ctrl, alt], "9", scratchpads.toggle_scratchpad("webchat")),
        Key([ctrl, alt], "0", scratchpads.toggle_scratchpad("tdesktop")),
        Key([ctrl, alt], "minus", scratchpads.toggle_scratchpad("stardict")),
        Key([ctrl, alt], "t", lazy.spawn("rofi-hister")),
        Key([ctrl, alt], "b", scratchpads.toggle_scratchpad("bookmarks")),
        Key([ctrl, alt], "n", scratchpads.toggle_scratchpad("phone")),
        Key([ctrl, alt], "z", lazy.spawn("phone-media prev")),
        Key([ctrl, alt], "x", lazy.spawn("phone-media toggle")),
        Key([ctrl, alt], "c", lazy.spawn("phone-media next")),
        Key(
            [ctrl, alt], "a",
            lazy.spawn(
                "python3 -B -S /home/amos/scripts/chrome-profile-running.py "
                "--clean-stale-singleton /proc /home/amos/.config/google-chrome-downloads; "
                "exec google-chrome-stable "
                "--user-data-dir=/home/amos/.config/google-chrome-downloads "
                "--class=download-manager "
                "--app=chrome-extension://jpgfhlaplofoaempbhliigmjbpofeghk/download.html",
                shell=True,
            ),
        ),
        Key([ctrl, alt], "g", lazy.spawn("colorpick")),
        Key([ctrl, alt], "s", scratchpads.toggle_shell_left()),
        Key([ctrl, alt], "l", scratchpads.toggle_shell_right()),
        Key([ctrl, alt], "h", scratchpads.show_shell()),
        Key([super_l], "s", lazy.spawn("kitty fish")),
        Key([super_l], "Home", lazy.spawn("movehome")),
        Key([super_l], "End", lazy.spawn("moveend")),
        Key([super_l], "Insert", lazy.spawn("moveinsert")),
        Key([super_l], "Delete", lazy.spawn("gpulayout toggle")),
        Key([ctrl, alt], "r", lazy.spawn("rofi-runner")),
        Key([super_l], "0", lazy.reload_config()),
        Key([ctrl], "Escape", lazy.spawn("dunstctl close-all")),
        Key([ctrl], "Eisu_Toggle", lazy.spawn("dunstctl history-pop")),
        Key([ctrl], "F1", lazy.spawn("volume mute")),
        Key([ctrl], "F2", lazy.spawn("volume down")),
        Key([ctrl], "F3", lazy.spawn("volume up")),
        Key([ctrl], "F4", lazy.spawn("microphone-mute")),
        Key([ctrl, shift], "F4", lazy.spawn("bluetooth-profile")),
        Key([], "XF86AudioLowerVolume", lazy.spawn("volume down")),
        Key([], "XF86AudioRaiseVolume", lazy.spawn("volume up")),
        Key([], "XF86AudioMute", lazy.spawn("volume mute")),
        Key([], "XF86MonBrightnessDown", lazy.spawn("xbacklight -5")),
        Key([], "XF86MonBrightnessUp", lazy.spawn("xbacklight +5")),
        Key([ctrl, alt], "q", lazy.window.kill()),
        Key([ctrl, alt], "j", lazy.layout.next()),
        Key([ctrl, alt], "k", lazy.layout.previous()),
        Key([super_l], "w", lazy.next_layout()),
        Key([super_l], "t", lazy.spawn("theme toggle")),
    ]
    keys.append(Key([ctrl, alt, shift], "2", lazy.window.togroup("2")))
    keys.append(Key([ctrl, alt, shift], "3", lazy.window.togroup("3")))
    keys.append(Key([ctrl, alt, shift], "4", lazy.window.togroup("4")))
    for name in ["w", "e", "d", "f", "v", "i", "o"]:
        keys.append(Key([ctrl, alt], name, lazy.group[name].toscreen()))
        keys.append(Key([ctrl, alt, shift], name, lazy.window.togroup(name)))
    return keys


def build_mouse():
    return [
        Drag(
            [lock], "Button1", lazy.window.set_position_floating(),
            start=lazy.window.get_position(),
        ),
        Drag([lock], "Button3", lazy.window.set_size_floating(), start=lazy.window.get_size()),
        Click([lock], "Button2", lazy.spawn("ungrab-keyboard")),
    ]
