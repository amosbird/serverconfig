"""Pure desktop declarations."""

import os

from libqtile import layout
from libqtile.config import Group, Match, MatchAny, Rule, ScratchPad, Screen

from . import declarations, patches


follow_mouse_focus = False
bring_front_click = "floating_only"
floats_kept_above = True
cursor_warp = False
auto_fullscreen = False
focus_on_window_activation = "urgent"
reconfigure_screens = True
auto_minimize = False
wmname = "LG3D"


WECOM_GROUP = "2"
WECOM_CLASSES = frozenset({"wecom", "WeCom", "libwemeet.so"})
WECOM_EXE_PREFIX = "/opt/UniWecom/"

WECHAT_GROUP = "3"
WECHAT_CLASSES = frozenset({"wechat", "WeChat"})
WECHAT_EXE_PREFIX = "/opt/wechat/"

SHARED_WMPF_CLASS = "WeChatAppEx"
BORDERLESS_APP_CLASSES = WECOM_CLASSES | WECHAT_CLASSES | {SHARED_WMPF_CLASS}
BORDERLESS_APP_MATCH = MatchAny(*(Match(wm_class=cls) for cls in sorted(BORDERLESS_APP_CLASSES)))


def _window_classes(window):
    get_wm_class = getattr(window, "get_wm_class", None)
    if not callable(get_wm_class):
        return ()
    try:
        return get_wm_class() or ()
    except Exception:
        return ()


def _read_proc_exe(pid):
    try:
        return os.readlink(f"/proc/{pid}/exe")
    except OSError:
        return None


def _window_exe(window):
    get_pid = getattr(window, "get_pid", None)
    if not callable(get_pid):
        return None
    try:
        pid = get_pid()
    except Exception:
        return None
    if not isinstance(pid, int) or pid <= 0:
        return None
    return _read_proc_exe(pid)


def matches_app_suite(window, classes, exe_prefix):
    win_classes = _window_classes(window)
    if any(cls in classes for cls in win_classes):
        return True
    if SHARED_WMPF_CLASS in win_classes:
        exe = _window_exe(window)
        return isinstance(exe, str) and exe.startswith(exe_prefix)
    return False


WECOM_MATCH = Match(func=lambda win: matches_app_suite(win, WECOM_CLASSES, WECOM_EXE_PREFIX))
WECHAT_MATCH = Match(func=lambda win: matches_app_suite(win, WECHAT_CLASSES, WECHAT_EXE_PREFIX))
BORDERLESS_POPUP_WM_TYPES = (
    "menu",
    "dropdown",
    "tooltip",
    "combo",
    "dnd",
    "notification",
)
BORDERLESS_POPUP_MATCH = MatchAny(*(Match(wm_type=t) for t in BORDERLESS_POPUP_WM_TYPES))
# Only treat _NET_WM_STATE_STAYS_ON_TOP (not _NET_WM_STATE_ABOVE) as an overlay signal:
# Qtile itself writes _NET_WM_STATE_ABOVE onto every floating window when floats_kept_above=True.
_APP_OVERLAY_STATES = frozenset({"_NET_WM_STATE_STAYS_ON_TOP"})


def is_app_overlay(window):
    """Identify WeCom/WeChat non-focusable or stays-on-top notification/toast popups."""
    if not any(cls in BORDERLESS_APP_CLASSES for cls in _window_classes(window)):
        return False
    hints = getattr(window, "hints", None)
    if isinstance(hints, dict) and hints.get("input") is not None and not hints.get("input"):
        return True
    xwin = getattr(window, "window", None)
    get_state = getattr(xwin, "get_net_wm_state", None)
    if callable(get_state):
        try:
            states = get_state() or ()
        except Exception:
            states = ()
        if any(state in _APP_OVERLAY_STATES for state in states):
            return True
    return False


APP_OVERLAY_MATCH = Match(func=is_app_overlay)


def is_bounded_app_dialog(window):
    """Identify WeCom/WeChat resizable sub-dialogs whose PMaxSize cannot fill the screen."""
    if not any(cls in BORDERLESS_APP_CLASSES for cls in _window_classes(window)):
        return False
    hints = getattr(window, "hints", None)
    if not isinstance(hints, dict):
        return False
    flags = hints.get("flags") or ()
    if "PMaxSize" not in flags:
        return False
    max_w = hints.get("max_width")
    max_h = hints.get("max_height")
    if not (isinstance(max_w, int) and isinstance(max_h, int) and max_w > 0 and max_h > 0):
        return False
    group = getattr(window, "group", None)
    qtile = getattr(window, "qtile", None)
    screen = (getattr(group, "screen", None) if group is not None else None) or getattr(
        qtile, "current_screen", None
    )
    if screen is None:
        return False
    return max_w < screen.width or max_h < screen.height


BOUNDED_APP_DIALOG_MATCH = Match(func=is_bounded_app_dialog)
WECOM_PRIMARY_CLASSES = frozenset({"wecom", "WeCom"})
WECHAT_PRIMARY_CLASSES = frozenset({"wechat", "WeChat"})
WECOM_MAIN_TITLES = frozenset({"企业微信", "WeCom"})
WECHAT_MAIN_TITLES = frozenset({"微信", "WeChat"})
_NON_PRIMARY_WM_TYPES = frozenset({
    "dialog",
    "utility",
    "splash",
    "toolbar",
    *BORDERLESS_POPUP_WM_TYPES,
})


def _primary_app_family(window):
    """Return (primary_classes, main_titles) for WeCom/WeChat core windows, else None."""
    classes = _window_classes(window)
    if any(cls in WECOM_PRIMARY_CLASSES for cls in classes):
        return (WECOM_PRIMARY_CLASSES, WECOM_MAIN_TITLES)
    if any(cls in WECHAT_PRIMARY_CLASSES for cls in classes):
        return (WECHAT_PRIMARY_CLASSES, WECHAT_MAIN_TITLES)
    return None


def _is_primary_candidate(window, main_titles):
    if getattr(window, "name", None) not in main_titles:
        return False
    if is_app_overlay(window) or is_bounded_app_dialog(window):
        return False
    get_wm_type = getattr(window, "get_wm_type", None)
    if callable(get_wm_type):
        try:
            if get_wm_type() in _NON_PRIMARY_WM_TYPES:
                return False
        except Exception:
            pass
    has_fixed_size = getattr(window, "has_fixed_size", None)
    if callable(has_fixed_size):
        try:
            if has_fixed_size():
                return False
        except Exception:
            pass
    is_transient_for = getattr(window, "is_transient_for", None)
    if callable(is_transient_for):
        try:
            if is_transient_for() is not None:
                return False
        except Exception:
            pass
    return True


def is_app_primary_window(window):
    """Return True only for the single tiled primary main window of WeCom or WeChat."""
    if window is None:
        return False
    family = _primary_app_family(window)
    if family is None:
        return False
    primary_classes, main_titles = family
    if not _is_primary_candidate(window, main_titles):
        return False
    manager = getattr(window, "qtile", None)
    windows_map = getattr(manager, "windows_map", None)
    if isinstance(windows_map, dict):
        for other in windows_map.values():
            if other is window or getattr(other, "floating", False):
                continue
            other_classes = _window_classes(other)
            if not any(cls in primary_classes for cls in other_classes):
                continue
            if _is_primary_candidate(other, main_titles):
                return False
    return True


def is_app_subwindow(window):
    """Float every non-primary WeCom/WeChat sub-window and WeChatAppEx, keeping main tiled."""
    if window is None or is_app_overlay(window):
        return False
    if SHARED_WMPF_CLASS in _window_classes(window):
        return True
    if _primary_app_family(window) is None:
        return False
    return not is_app_primary_window(window)


APP_SUBWINDOW_MATCH = Match(func=is_app_subwindow)


def is_esc_closable_popup(window):
    """Identify focusable WeCom/WeChat floating sub-windows/popups that Escape should close."""
    if window is None or not getattr(window, "floating", False):
        return False
    return is_app_subwindow(window)


def is_wechat_main_window(window):
    """Identify the WeChat main window where bare Escape should be swallowed."""
    if not is_app_primary_window(window):
        return False
    return any(cls in WECHAT_PRIMARY_CLASSES for cls in _window_classes(window))


def esc_action_for_window(window):
    """Return dynamic Escape action for window: 'close', 'swallow', or None."""
    if is_esc_closable_popup(window):
        return "close"
    if is_wechat_main_window(window):
        return "swallow"
    return None


def clamp_app_popup_geometry(width, height, screen, hints=None):
    """Return centered (x, y, w, h) if an app popup opened near full-screen, else None."""
    if screen is None or width <= 0 or height <= 0:
        return None
    sw = getattr(screen, "width", 0)
    sh = getattr(screen, "height", 0)
    sx = getattr(screen, "x", 0)
    sy = getattr(screen, "y", 0)
    if sw <= 0 or sh <= 0:
        return None

    over_w = width >= int(sw * 0.9)
    over_h = height >= int(sh * 0.9)
    if not (over_w or over_h):
        return None

    min_w = 0
    min_h = 0
    if isinstance(hints, dict):
        mw = hints.get("min_width")
        mh = hints.get("min_height")
        if isinstance(mw, int) and mw > 0:
            min_w = mw
        if isinstance(mh, int) and mh > 0:
            min_h = mh

    if over_w and over_h:
        target_w = min(sw, max(min_w, int(sw * 0.7)))
        target_h = min(sh, max(min_h, int(sh * 0.85)))
    else:
        target_w = min(sw, max(min_w, int(sw * 0.85))) if over_w else width
        target_h = min(sh, max(min_h, int(sh * 0.85))) if over_h else height

    target_x = sx + max(0, (sw - target_w) // 2)
    target_y = sy + max(0, (sh - target_h) // 2)
    return (target_x, target_y, target_w, target_h)


def build_desktop(snapshot):
    scratchpad_matches = declarations.build_matches(snapshot)
    groups = [
        ScratchPad("scratchpad", declarations.build_dropdowns(snapshot)),
        Group("h"),
        Group(WECOM_GROUP, layout="max"),
        Group(WECHAT_GROUP, layout="max"),
    ]
    groups.extend(Group(name) for name in ["w", "e", "d", "f", "v", "n", "i", "o", "c"])
    dgroups_app_rules = [
        Rule(Match(wm_class="kitty", title="local"), group="e"),
        Rule(Match(wm_class="kitty", title="work"), group="v"),
        Rule(Match(wm_class="kitty", title="remote"), group="i"),
        Rule(WECOM_MATCH, group=WECOM_GROUP),
        Rule(WECHAT_MATCH, group=WECHAT_GROUP),
        Rule(Match(wm_class="xfreerdp"), group="w"),
        Rule(Match(wm_class="Google-chrome"), group="f"),
    ]
    layouts = [layout.MonadTall(border_width=0), layout.Max()]
    screens = [Screen()]
    floating_border_colors = patches.ConditionalBorderColor(
        default="#FFB300",
        matches=[
            (scratchpad_matches["ioa"], "#F94144"),
            (scratchpad_matches["tdesktop"], "#70A288"),
            (scratchpad_matches["webchat"], "#2A9D8F"),
            (scratchpad_matches["chatgpt"], "#84A98C"),
            (scratchpad_matches["bookmarks"], "#4F6D7A"),
            (scratchpad_matches["stardict"], "#E83E8C"),
            (Match(wm_class="Google-chrome", role="pop-up"), "#6A994E"),
            (Match(wm_class="copyq"), "#E9C46A"),
        ],
    )
    floating_layout = layout.Floating(
        border_width=patches.ConditionalBorderWidth(
            default=8,
            matches=[
                (Match(title="urxvt_scratchpad"), 0),
                (Match(wm_class="flameshot"), 0),
                (Match(wm_class="kitty", title="float"), 0),
                (Match(wm_class="kitty", title="dtpick"), 0),
                (Match(title="quickshell-tray"), 0),
                (BORDERLESS_APP_MATCH, 0),
                (BORDERLESS_POPUP_MATCH, 0),
            ],
        ),
        border_focus=floating_border_colors,
        border_normal=floating_border_colors,
        float_rules=[
            MatchAny(*layout.Floating.default_float_rules)
            & ~Match(wm_class="xfreerdp")
            & ~Match(wm_class="mpv"),
            BORDERLESS_POPUP_MATCH,
            APP_OVERLAY_MATCH,
            BOUNDED_APP_DIALOG_MATCH,
            APP_SUBWINDOW_MATCH,
            Match(wm_class="Google-chrome", role="pop-up"),
            Match(wm_class="copyq"),
            Match(wm_class="TelegramDesktop"),
            Match(wm_class="kitty", title="dtpick"),
            Match(title="quickshell-tray"),
        ],
        no_reposition_rules=[
            APP_OVERLAY_MATCH,
            BORDERLESS_POPUP_MATCH,
        ],
    )
    return {
        "groups": groups,
        "layouts": layouts,
        "screens": screens,
        "dgroups_app_rules": dgroups_app_rules,
        "floating_layout": floating_layout,
        "follow_mouse_focus": follow_mouse_focus,
        "bring_front_click": bring_front_click,
        "floats_kept_above": floats_kept_above,
        "cursor_warp": cursor_warp,
        "auto_fullscreen": auto_fullscreen,
        "focus_on_window_activation": focus_on_window_activation,
        "reconfigure_screens": reconfigure_screens,
        "auto_minimize": auto_minimize,
        "wmname": wmname,
    }
