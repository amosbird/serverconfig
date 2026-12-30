"""Pure desktop declarations."""

import json
import os
import pathlib
import re
import socket
import time

from libqtile import bar, layout
from libqtile.backend.base import Static as QtileStatic, Window as QtileWindow
from libqtile.backend.base.window import FloatStates
from libqtile.command.base import expose_command
from libqtile.config import Group, Match, MatchAny, Rule, ScratchPad, Screen, ScreenRect
from libqtile.core.manager import Qtile
from libqtile.layout.base import _SimpleLayoutBase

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
MEETING_OVERLAY_CLASSES = frozenset({"libwemeet.so", "wemeetapp", "wwmpapp"})

WECHAT_GROUP = "3"
WECHAT_CLASSES = frozenset({"wechat", "WeChat"})
WECHAT_EXE_PREFIX = "/opt/wechat/"

FEISHU_GROUP = "4"
FEISHU_CLASSES = frozenset({
    "feishu",
    "Feishu",
    "bytedance-feishu",
    "Bytedance-feishu",
    "lark",
    "Lark",
})
FEISHU_EXE_PREFIX = "/opt/bytedance/feishu/"

SHARED_WMPF_CLASS = "WeChatAppEx"
BORDERLESS_APP_CLASSES = WECOM_CLASSES | WECHAT_CLASSES | FEISHU_CLASSES | {SHARED_WMPF_CLASS}
BORDERLESS_APP_MATCH = MatchAny(*(Match(wm_class=cls) for cls in sorted(BORDERLESS_APP_CLASSES)))
# Non-tooltip override-redirect popups from chat apps are workspace-bound and swept on hide,
# whereas meeting HUDs (e.g. Tencent Meeting screen-sharing toolbar & border overlay) must
# remain visible across workspaces while sharing or minimizing the main meeting window.
SWEEPABLE_OR_POPUP_CLASSES = BORDERLESS_APP_CLASSES - MEETING_OVERLAY_CLASSES

# Global V1 quiet bottom status bar height:
# 40 logical px -> 80 physical px at 2x HiDPI (4K 192 DPI) / 40 physical px at 1x (<=1440p).
DESKTOP_DOCK_LOGICAL_HEIGHT = 40
DESKTOP_DOCK_RESERVE = DESKTOP_DOCK_LOGICAL_HEIGHT * 2

# Declarative per-workspace metadata (mode + semantic name + icon, no key numbers shown in UI):
#   "tiling"  -> MonadTall + Max
#   "max"     -> Max + MonadTall
#   "desktop" -> DesktopLayout (native free-floating peer windows)
WORKSPACE_META = {
    "h": {"mode": "tiling", "name": "Home", "icon_kind": "home", "icon_path": "", "color": "#94a3b8"},
    WECOM_GROUP: {
        "mode": "desktop",
        "name": "企业微信",
        "icon_kind": "img",
        "icon_path": "/usr/share/icons/hicolor/256x256/apps/uniwecom.png",
        "color": "#60a5fa",
    },
    WECHAT_GROUP: {
        "mode": "desktop",
        "name": "微信",
        "icon_kind": "img",
        "icon_path": "/usr/share/icons/hicolor/256x256/apps/wechat.png",
        "color": "#34d399",
    },
    FEISHU_GROUP: {
        "mode": "desktop",
        "name": "飞书",
        "icon_kind": "img",
        "icon_path": "/usr/share/icons/hicolor/256x256/apps/feishu.png",
        "color": "#22d3ee",
    },
    "w": {"mode": "tiling", "name": "Windows", "icon_kind": "windows", "icon_path": "", "color": "#38bdf8"},
    "e": {"mode": "tiling", "name": "Local", "icon_kind": "local", "icon_path": "", "color": "#60a5fa"},
    "d": {"mode": "tiling", "name": "Docs", "icon_kind": "docs", "icon_path": "", "color": "#f59e0b"},
    "f": {
        "mode": "tiling",
        "name": "Browser",
        "icon_kind": "img",
        "icon_path": "/usr/share/icons/hicolor/256x256/apps/google-chrome.png",
        "color": "#a78bfa",
    },
    "v": {"mode": "tiling", "name": "Work", "icon_kind": "work", "icon_path": "", "color": "#38bdf8"},
    "i": {"mode": "tiling", "name": "Remote", "icon_kind": "remote", "icon_path": "", "color": "#818cf8"},
    "o": {"mode": "tiling", "name": "Ops", "icon_kind": "ops", "icon_path": "", "color": "#14b8a6"},
}

WORKSPACE_MODES = {key: meta["mode"] for key, meta in WORKSPACE_META.items()}
WORKSPACE_LABELS = {key: meta["name"] for key, meta in WORKSPACE_META.items()}


class ResponsiveBottomGap(bar.Gap):
    """Idempotent bottom reserve for the global Quickshell V1 status bar (0 X11 windows).

    Avoids Qtile's non-idempotent X11 _NET_WM_STRUT_PARTIAL accumulation while
    automatically reserving 2x logical height on HiDPI (>1440p) screens and 1x
    on standard displays across reloads and monitor hotplugs.
    """

    def __init__(self, logical_height: int = DESKTOP_DOCK_LOGICAL_HEIGHT) -> None:
        self.logical_height = int(logical_height)
        super().__init__(self.logical_height * 2)

    def _configure(self, qtile, screen, reconfigure: bool = False) -> None:
        sh = int(getattr(screen, "height", 0) or 0)
        self.size = self.logical_height * 2 if sh > 1440 else self.logical_height
        super()._configure(qtile, screen, reconfigure=reconfigure)

_DOCK_ICON_PATHS = {
    "wemeet": "/usr/share/icons/hicolor/256x256/apps/wemeetapp.png",
    "wecom": "/usr/share/icons/hicolor/256x256/apps/uniwecom.png",
    "wechat-browser": "/usr/share/icons/hicolor/256x256/apps/wechat-browser.png",
    "wechat": "/usr/share/icons/hicolor/256x256/apps/wechat.png",
    "feishu": "/usr/share/icons/hicolor/256x256/apps/feishu.png",
    "google-chrome": "/usr/share/icons/hicolor/256x256/apps/google-chrome.png",
    "kitty": "/usr/share/icons/hicolor/256x256/apps/kitty.png",
    "discord": "/usr/share/icons/hicolor/256x256/apps/discord.png",
    "gimp": "/usr/share/icons/hicolor/256x256/apps/gimp.png",
    "copyq": "/usr/share/icons/hicolor/scalable/apps/copyq.svg",
    "zathura": "/usr/share/icons/hicolor/256x256/apps/org.pwmt.zathura.png",
}

_ICON_LOOKUP_CACHE: dict[str, str] = {}
_ICON_SEARCH_DIRS = (
    "/usr/share/icons/hicolor/256x256/apps",
    "/usr/share/icons/hicolor/128x128/apps",
    "/usr/share/icons/hicolor/scalable/apps",
    "/usr/share/icons/hicolor/48x48/apps",
    "/usr/share/pixmaps",
)

_DOCK_LAST_PAYLOAD: dict[str, str] = {}
_DOCK_DGRAM_MAX_BYTES = 60000


def desktop_dock_state_path() -> pathlib.Path:
    runtime_dir = os.environ.get("XDG_RUNTIME_DIR") or f"/run/user/{os.getuid()}"
    return pathlib.Path(runtime_dir) / "qtile-desktop-dock.json"


def desktop_dock_socket_path() -> pathlib.Path:
    runtime_dir = os.environ.get("XDG_RUNTIME_DIR") or f"/run/user/{os.getuid()}"
    return pathlib.Path(runtime_dir) / "qtile-desktop-dock.sock"


def _push_desktop_dock_datagram(encoded: str, sock_path: pathlib.Path) -> bool:
    """Fire-and-forget sub-millisecond state push to tray-backend via AF_UNIX SOCK_DGRAM."""
    data = encoded.encode("utf-8")
    if len(data) > _DOCK_DGRAM_MAX_BYTES:
        data = b"@reload"
    try:
        with socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM) as sock:
            sock.setblocking(False)
            sock.sendto(data, str(sock_path))
        return True
    except OSError:
        return False


def _ungrab_static_dock(win) -> None:
    """Release Qtile's Sync GrabButton on Quickshell dock windows so X11 delivers clicks directly."""
    if getattr(win, "_amos_dock_ungrabbed", False):
        return
    ungrab = getattr(win, "_ungrab_click", None)
    if callable(ungrab):
        try:
            ungrab()
            win._amos_dock_ungrabbed = True
        except Exception:
            pass


_EXEMPT_WINDOW_NAMES = frozenset({
    "urxvt_scratchpad",
    "quickshell-dock-popup",
    "quickshell-dock",
    "quickshell",
    "dtpick",
})
_EXEMPT_WINDOW_CLASSES = frozenset({"copyq"})


def is_non_focusable_exempt_window(window) -> bool:
    """Identify tiny hidden startup warmup surfaces that must never steal keyboard focus."""
    if window is None:
        return False
    if getattr(window, "name", None) != "quickshell-dock-popup":
        return False
    w = int(getattr(window, "width", 0) or 0)
    h = int(getattr(window, "height", 0) or 0)
    return 0 < w <= 8 and 0 < h <= 8


def is_exempt_floating_window(window) -> bool:
    """Return True for ScratchPad DropDowns, scratchpad Shell, and global transient popups.

    These windows float across all workspaces with their own exact geometry and
    stacking, and must never be clamped, hidden behind the bottom taskbar, listed
    as workspace windows, or auto-unfloated by DesktopLayout.
    """
    if window is None:
        return False
    if getattr(window, "name", None) in _EXEMPT_WINDOW_NAMES:
        return True
    classes = {cls.lower() for cls in _window_classes(window)}
    if classes & _EXEMPT_WINDOW_CLASSES:
        return True
    manager = getattr(window, "qtile", None)
    if manager is None:
        return False
    groups_map = getattr(manager, "groups_map", None) or {}
    scratchpad = groups_map.get("scratchpad")
    if scratchpad is not None:
        dropdowns = getattr(scratchpad, "dropdowns", None)
        if isinstance(dropdowns, dict):
            for dropdown in dropdowns.values():
                if getattr(dropdown, "window", None) is window:
                    return True
        dd_cfg = getattr(scratchpad, "_dropdownconfig", None)
        if isinstance(dd_cfg, dict):
            for cfg in dd_cfg.values():
                match = getattr(cfg, "match", None)
                if match is not None:
                    try:
                        if match.compare(window):
                            return True
                    except Exception:
                        pass
    state = getattr(manager, "_amos_runtime", None)
    if isinstance(state, dict):
        holder = state.get("shell")
        shell_obj = getattr(holder, "shell", None) if holder is not None else None
        if getattr(shell_obj, "window", None) is window:
            return True
    return False


def _raise_foreground_exempt_windows(manager, screen) -> bool:
    """Keep focused or kept-above scratchpad/transient windows stacked above the taskbar."""
    group = getattr(screen, "group", None) if screen is not None else None
    if group is None:
        return False
    current = getattr(group, "current_window", None)
    raised = False
    for win in iter_desktop_group_windows(manager, group):
        if win is current:
            continue
        if not is_exempt_floating_window(win):
            continue
        if getattr(win, "hidden", False) or getattr(win, "minimized", False):
            continue
        if getattr(win, "kept_above", False) and callable(getattr(win, "bring_to_front", None)):
            win.bring_to_front()
            raised = True
    if (
        current is not None
        and is_exempt_floating_window(current)
        and not getattr(current, "hidden", False)
        and not getattr(current, "minimized", False)
        and callable(getattr(current, "bring_to_front", None))
    ):
        current.bring_to_front()
        raised = True
    return raised


def _find_visible_static_dock(manager, screen):
    """Return the visible Quickshell Static taskbar on `screen`, if any."""
    windows_map = getattr(manager, "windows_map", None)
    if not isinstance(windows_map, dict):
        return None
    target_idx = getattr(screen, "index", None) if screen is not None else None
    for win in windows_map.values():
        if not isinstance(win, QtileStatic):
            continue
        if getattr(win, "name", None) != "quickshell":
            continue
        if getattr(win, "hidden", False):
            continue
        win_screen = getattr(win, "screen", None)
        if (
            screen is None
            or win_screen is screen
            or (target_idx is not None and getattr(win_screen, "index", None) == target_idx)
        ):
            return win
    return None


def raise_window_below_dock(manager, window) -> None:
    """Raise `window` above peer normal windows without ever stacking it above the taskbar.

    Using X11 ConfigureWindow(sibling=dock_wid, stackmode=Below) keeps the Quickshell
    Static taskbar untouched in Z-order so switching windows never causes a 1-frame dock flash.
    """
    if window is None:
        return
    if manager is None:
        manager = getattr(window, "qtile", None)
    group = getattr(window, "group", None)
    screen = getattr(group, "screen", None) if group is not None else None
    dock_win = _find_visible_static_dock(manager, screen)
    xwin = getattr(window, "window", None)
    configure = getattr(xwin, "configure", None)
    dock_wid = int(getattr(dock_win, "wid", 0) or 0) if dock_win is not None else 0
    if (
        type(manager) is Qtile
        and dock_wid > 0
        and callable(configure)
        and getattr(window, "get_wm_type", lambda: "")() != "desktop"
    ):
        try:
            import xcffib.xproto as xproto

            configure(sibling=dock_wid, stackmode=xproto.StackMode.Below)
            raise_children = getattr(window, "raise_children", None)
            if callable(raise_children):
                raise_children()
            update_lists = getattr(getattr(manager, "core", None), "update_client_lists", None)
            if callable(update_lists):
                update_lists()
            if screen is not None:
                manager._amos_restacking_depth = (
                    int(getattr(manager, "_amos_restacking_depth", 0) or 0) + 1
                )
                try:
                    _raise_foreground_overlays(manager, screen)
                    _raise_foreground_exempt_windows(manager, screen)
                finally:
                    manager._amos_restacking_depth = max(
                        0, int(getattr(manager, "_amos_restacking_depth", 1) or 1) - 1
                    )
            patches.raise_unmanaged_meeting_huds(manager)
            if not getattr(manager, "_amos_switching_group_depth", 0):
                conn = getattr(getattr(manager, "core", None), "conn", None)
                flush = getattr(conn, "flush", None)
                if callable(flush):
                    flush()
            return
        except Exception:
            pass
    if manager is not None:
        manager._amos_restacking_depth = (
            int(getattr(manager, "_amos_restacking_depth", 0) or 0) + 1
        )
    try:
        if callable(getattr(window, "bring_to_front", None)):
            window.bring_to_front()
    finally:
        if manager is not None:
            manager._amos_restacking_depth = max(
                0, int(getattr(manager, "_amos_restacking_depth", 1) or 1) - 1
            )
    raise_static_docks(manager)


def _raise_foreground_overlays(manager, screen) -> bool:
    """Keep visible app overlays (toasts/stays-on-top popups) above normal windows and dock."""
    group = getattr(screen, "group", None) if screen is not None else None
    if group is None or _screen_has_fullscreen_window(manager, group):
        return False
    raised = False
    for win in iter_desktop_group_windows(manager, group):
        if not (is_app_overlay(win) or is_meeting_pinned_window(win)):
            continue
        if getattr(win, "hidden", False) or getattr(win, "minimized", False):
            continue
        bring = getattr(win, "bring_to_front", None)
        if callable(bring):
            bring()
            raised = True
    return raised


def raise_static_docks(manager) -> None:
    """Keep taskbar above normal windows, with overlays and active scratchpads above both."""
    windows_map = getattr(manager, "windows_map", None)
    if not isinstance(windows_map, dict):
        return
    raised = False
    touched_screens = []
    seen_screens = set()
    manager._amos_restacking_depth = int(getattr(manager, "_amos_restacking_depth", 0) or 0) + 1
    try:
        for win in list(windows_map.values()):
            if not isinstance(win, QtileStatic):
                continue
            if getattr(win, "name", None) != "quickshell":
                continue
            _ungrab_static_dock(win)
            if getattr(win, "hidden", False):
                continue
            bring = getattr(win, "bring_to_front", None)
            if callable(bring):
                bring()
                raised = True
            screen = getattr(win, "screen", None)
            if screen is not None and id(screen) not in seen_screens:
                seen_screens.add(id(screen))
                touched_screens.append(screen)
        for screen in getattr(manager, "screens", None) or ():
            if screen is not None and id(screen) not in seen_screens:
                seen_screens.add(id(screen))
                touched_screens.append(screen)
        seen_groups = set()
        for screen in touched_screens:
            group = getattr(screen, "group", None)
            if group is None or id(group) in seen_groups:
                continue
            seen_groups.add(id(group))
            if _raise_foreground_overlays(manager, screen):
                raised = True
            if _raise_foreground_exempt_windows(manager, screen):
                raised = True
    finally:
        manager._amos_restacking_depth = max(
            0, int(getattr(manager, "_amos_restacking_depth", 1) or 1) - 1
        )
    if patches.raise_unmanaged_meeting_huds(manager):
        raised = True
    if raised:
        conn = getattr(getattr(manager, "core", None), "conn", None)
        flush = getattr(conn, "flush", None)
        if callable(flush):
            flush()


def _sync_static_dock_windows(manager, payload: dict) -> None:
    """Synchronously hide/unhide Quickshell Static dock windows in the same X11 flush."""
    windows_map = getattr(manager, "windows_map", None)
    if not isinstance(windows_map, dict):
        return
    screen_show: dict[int, bool] = {}
    for entry in payload.get("screens", ()):
        screen_show[int(entry.get("index", 0))] = bool(entry.get("visible"))
    flushed = False
    for win in list(windows_map.values()):
        if not isinstance(win, QtileStatic):
            continue
        if getattr(win, "name", None) != "quickshell":
            continue
        _ungrab_static_dock(win)
        screen = getattr(win, "screen", None)
        if screen is None:
            continue
        idx = int(getattr(screen, "index", 0))
        want = screen_show.get(idx, False)
        is_hidden = bool(getattr(win, "hidden", False))
        if not want and not is_hidden and callable(getattr(win, "hide", None)):
            win.hide()
            flushed = True
        elif want and is_hidden and callable(getattr(win, "unhide", None)):
            manager._amos_restacking_depth = (
                int(getattr(manager, "_amos_restacking_depth", 0) or 0) + 1
            )
            try:
                win.unhide()
                if callable(getattr(win, "bring_to_front", None)):
                    win.bring_to_front()
                _raise_foreground_overlays(manager, screen)
                _raise_foreground_exempt_windows(manager, screen)
            finally:
                manager._amos_restacking_depth = max(
                    0, int(getattr(manager, "_amos_restacking_depth", 1) or 1) - 1
                )
            flushed = True
    if flushed:
        patches.raise_unmanaged_meeting_huds(manager)
        conn = getattr(getattr(manager, "core", None), "conn", None)
        flush = getattr(conn, "flush", None)
        if callable(flush):
            flush()


class DesktopLayout(_SimpleLayoutBase):
    """Per-workspace desktop layout (Ubuntu/Windows style).

    All normal windows in a DesktopLayout workspace run as peer floating windows
    (so any clicked/focused window rises cleanly above peers while transient
    dialogs stay above their parent). Space for the global bottom status bar is
    reserved uniformly by Screen(bottom=ResponsiveBottomGap()), while optional
    `bottom_reserve` remains supported for standalone testing/overrides.
    """

    defaults = [
        ("bottom_reserve", 0, "Extra physical pixels reserved beyond Screen.bottom gap"),
        ("border_width", 0, "Border width for non-floating fallback windows"),
        ("border_focus", "#FFB300", "Focused border colour"),
        ("border_normal", "#31384c", "Unfocused border colour"),
    ]

    def __init__(self, **config):
        config.setdefault("name", "desktop")
        super().__init__(**config)
        self.add_defaults(DesktopLayout.defaults)

    def effective_bottom_reserve(self, screen_rect: ScreenRect) -> int:
        reserve = max(0, int(getattr(self, "bottom_reserve", 0) or 0))
        if reserve == DESKTOP_DOCK_RESERVE and screen_rect.height <= 1440:
            reserve = DESKTOP_DOCK_LOGICAL_HEIGHT
        if reserve >= screen_rect.height:
            return 0
        return reserve

    def work_area(self, screen_rect: ScreenRect) -> ScreenRect:
        reserve = self.effective_bottom_reserve(screen_rect)
        return ScreenRect(
            screen_rect.x,
            screen_rect.y,
            screen_rect.width,
            max(1, screen_rect.height - reserve),
        )

    def configure(self, client, screen_rect: ScreenRect) -> None:
        area = self.work_area(screen_rect)
        w = max(1, min(getattr(client, "width", area.width) or area.width, area.width))
        h = max(1, min(getattr(client, "height", area.height) or area.height, area.height))
        x = getattr(client, "x", area.x)
        y = getattr(client, "y", area.y)
        if x < area.x or x + w > area.x + area.width:
            x = area.x + max(0, (area.width - w) // 2)
        if y < area.y or y + h > area.y + area.height:
            y = area.y + max(0, (area.height - h) // 2)
        client.place(
            x,
            y,
            w,
            h,
            self.border_width,
            self.border_focus if getattr(client, "has_focus", False) else self.border_normal,
        )
        client.unhide()

    @expose_command()
    def next(self) -> None:
        cycle_desktop_group(self._group, "next")

    @expose_command()
    def previous(self) -> None:
        cycle_desktop_group(self._group, "previous")

    @expose_command()
    def info(self):
        data = super().info()
        data["bottom_reserve"] = int(getattr(self, "bottom_reserve", 0) or 0)
        return data


def build_workspace_layouts(mode: str):
    if mode == "desktop":
        return [DesktopLayout(bottom_reserve=0)]
    if mode == "max":
        return [layout.Max(), layout.MonadTall(border_width=0)]
    if mode == "tiling":
        return [layout.MonadTall(border_width=0), layout.Max()]
    raise ValueError(f"Unknown workspace layout mode: {mode!r}")


def get_desktop_layout(target):
    """Return the active DesktopLayout for a Layout, Group, or non-exempt Window, else None."""
    if target is None:
        return None
    if isinstance(target, QtileWindow) and is_exempt_floating_window(target):
        return None
    if isinstance(target, DesktopLayout) or getattr(target, "name", None) == "desktop":
        if hasattr(target, "work_area"):
            return target
    group = getattr(target, "group", target)
    if group is None:
        return None
    try:
        active = getattr(group, "layout", None)
    except (TypeError, IndexError, AttributeError):
        return None
    if isinstance(active, DesktopLayout) or (
        getattr(active, "name", None) == "desktop" and hasattr(active, "work_area")
    ):
        return active
    return None


def is_in_desktop_group(window) -> bool:
    return get_desktop_layout(window) is not None


DESKTOP_GROUP_MATCH = Match(func=is_in_desktop_group)


_DOCK_HIDDEN_WM_TYPES = frozenset({
    "desktop",
    "dock",
    "toolbar",
    "menu",
    "utility",
    "splash",
    "dropdown",
    "tooltip",
    "notification",
    "combo",
    "dnd",
})
_DOCK_HIDDEN_WM_STATES = frozenset({"_NET_WM_STATE_SKIP_TASKBAR"})


def _window_net_wm_states(window):
    xwin = getattr(window, "window", None)
    get_state = getattr(xwin, "get_net_wm_state", None)
    if not callable(get_state):
        return ()
    try:
        return get_state() or ()
    except Exception:
        return ()


def is_dock_visible_window(window) -> bool:
    """Return True for real interactive taskbar-eligible workspace windows (EWMH rules)."""
    if window is None:
        return False
    if is_exempt_floating_window(window) or is_suppressed_meeting_popup(window):
        return False
    # 1. EWMH _NET_WM_STATE_SKIP_TASKBAR explicitly opts out of taskbars.
    if any(state in _DOCK_HIDDEN_WM_STATES for state in _window_net_wm_states(window)):
        return False
    # 2. Only normal, standalone dialog, or untyped windows belong on the taskbar.
    #    Utility (e.g. EmojiFloatWnd), toolbar, splash, popup, tooltip, notification,
    #    dock, and desktop windows are auxiliary chrome rather than taskbar entries.
    get_wm_type = getattr(window, "get_wm_type", None)
    if callable(get_wm_type):
        try:
            if get_wm_type() in _DOCK_HIDDEN_WM_TYPES:
                return False
        except Exception:
            pass
    # 3. Non-focusable passive overlays / toasts (WM_HINTS.input == 0) cannot be focused.
    hints = getattr(window, "hints", None)
    if isinstance(hints, dict) and hints.get("input") is not None and not hints.get("input"):
        return False
    # 4. Transient child dialogs attached to a managed parent share their parent's entry.
    is_transient_for = getattr(window, "is_transient_for", None)
    if callable(is_transient_for):
        try:
            parent = is_transient_for()
            if parent is not None and parent is not window:
                return False
        except Exception:
            pass
    return True


def sync_skip_taskbar_hint(window) -> bool:
    """Ensure non-taskbar auxiliary windows carry EWMH _NET_WM_STATE_SKIP_TASKBAR.

    Standard X11 task switchers (such as `alttab`) rely on _NET_WM_STATE_SKIP_TASKBAR
    to exclude utility/toast/transient/helper windows from their window list.
    """
    if window is None or is_dock_visible_window(window):
        return False
    xwin = getattr(window, "window", None)
    conn = getattr(getattr(getattr(window, "qtile", None), "core", None), "conn", None)
    atoms = getattr(conn, "atoms", None)
    if xwin is None or atoms is None:
        return False
    try:
        skip_atom = atoms["_NET_WM_STATE_SKIP_TASKBAR"]
    except Exception:
        return False
    get_prop = getattr(xwin, "get_property", None)
    set_prop = getattr(xwin, "set_property", None)
    if not callable(get_prop) or not callable(set_prop):
        return False
    try:
        raw = get_prop("_NET_WM_STATE", "ATOM", unpack=int)
        states = list(raw) if raw else []
        if skip_atom in states:
            return False
        states.append(skip_atom)
        set_prop("_NET_WM_STATE", states)
        return True
    except Exception:
        return False


def _dock_focus_owner(window):
    """Walk transient_for chain up to the nearest dock-visible ancestor window."""
    seen = set()
    cur = window
    while cur is not None and id(cur) not in seen:
        seen.add(id(cur))
        if is_dock_visible_window(cur):
            return cur
        is_transient_for = getattr(cur, "is_transient_for", None)
        if not callable(is_transient_for):
            break
        try:
            cur = is_transient_for()
        except Exception:
            break
    return None


def iter_desktop_group_windows(manager, group):
    """Yield every managed window belonging to `group` without missing minimized/migrated ones."""
    seen: set[int] = set()
    windows_map = getattr(manager, "windows_map", None)
    enforce_map = isinstance(windows_map, dict) and (bool(windows_map) or type(manager) is Qtile)
    for win in getattr(group, "windows", ()):
        wid = int(getattr(win, "wid", 0) or 0)
        if enforce_map and wid and wid not in windows_map:
            continue
        if wid and wid in seen:
            continue
        if wid:
            seen.add(wid)
        yield win
    if isinstance(windows_map, dict):
        for win in windows_map.values():
            if getattr(win, "group", None) is not group:
                continue
            if not isinstance(win, QtileWindow):
                continue
            wid = int(getattr(win, "wid", 0) or 0)
            if wid and wid in seen:
                continue
            if wid:
                seen.add(wid)
            yield win


def cycle_desktop_group(group, direction: str) -> None:
    """Cycle focus across non-overlay, non-minimized windows in a DesktopLayout group."""
    if group is None:
        return
    candidates = [
        win
        for win in getattr(group, "windows", ())
        if is_dock_visible_window(win) and not getattr(win, "minimized", False)
    ]
    if not candidates:
        return
    current = getattr(group, "current_window", None)
    if current in candidates:
        idx = candidates.index(current)
        step = 1 if direction == "next" else -1
        target = candidates[(idx + step) % len(candidates)]
    else:
        target = candidates[0] if direction == "next" else candidates[-1]
    group.focus(target, warp=False)
    if getattr(target, "floating", False):
        raise_window_below_dock(
            getattr(group, "qtile", None) or getattr(target, "qtile", None), target
        )


def _lookup_system_icon(name: str) -> str:
    key = (name or "").strip().lower()
    if not key:
        return ""
    if key in _ICON_LOOKUP_CACHE:
        return _ICON_LOOKUP_CACHE[key]
    direct = _DOCK_ICON_PATHS.get(key, "")
    if direct and os.path.isfile(direct):
        _ICON_LOOKUP_CACHE[key] = direct
        return direct
    for directory in _ICON_SEARCH_DIRS:
        for ext in (".png", ".svg"):
            candidate = os.path.join(directory, f"{key}{ext}")
            if os.path.isfile(candidate):
                _ICON_LOOKUP_CACHE[key] = candidate
                return candidate
    _ICON_LOOKUP_CACHE[key] = ""
    return ""


def resolve_dock_icon(window) -> str:
    classes = _window_classes(window)
    lower = {cls.lower() for cls in classes}
    if lower & {"libwemeet.so", "wemeetapp", "wwmpapp"}:
        key = "wemeet"
    elif lower & {"wecom"}:
        key = "wecom"
    elif lower & {"wechat"}:
        key = "wechat"
    elif lower & {"feishu", "bytedance-feishu", "lark"}:
        key = "feishu"
    elif SHARED_WMPF_CLASS in classes:
        exe = _window_exe(window)
        if exe and exe.startswith(WECOM_EXE_PREFIX):
            key = "wecom"
        elif exe and exe.startswith(WECHAT_EXE_PREFIX):
            key = "wechat-browser"
        else:
            key = ""
    else:
        exe = _window_exe(window)
        if exe and exe.startswith(WECOM_EXE_PREFIX):
            key = "wecom"
        elif exe and exe.startswith(WECHAT_EXE_PREFIX):
            key = "wechat"
        elif exe and exe.startswith(FEISHU_EXE_PREFIX):
            key = "feishu"
        else:
            key = ""
    if key:
        found = _lookup_system_icon(key)
        if found:
            return found
    for cls in classes:
        found = _lookup_system_icon(cls)
        if found:
            return found
    return ""


def _screen_has_fullscreen_window(manager, group, *, excluding=None) -> bool:
    if group is None:
        return False
    for win in iter_desktop_group_windows(manager, group):
        if win is excluding:
            continue
        if (
            getattr(win, "fullscreen", False)
            and not getattr(win, "hidden", False)
            and not getattr(win, "minimized", False)
        ):
            return True
    return False


def workspace_meta_for(group_name: str) -> dict:
    meta = WORKSPACE_META.get(group_name)
    if meta is not None:
        icon_path = meta.get("icon_path", "")
        if icon_path and not os.path.isfile(icon_path):
            icon_path = ""
        return {
            "mode": meta["mode"],
            "name": meta["name"],
            "icon_kind": meta["icon_kind"] if (meta["icon_kind"] != "img" or icon_path) else "home",
            "icon_path": icon_path,
            "color": meta["color"],
        }
    return {
        "mode": "tiling",
        "name": group_name or "Workspace",
        "icon_kind": "home",
        "icon_path": "",
        "color": "#94a3b8",
    }


def build_desktop_dock_state(manager, *, excluding=None) -> dict:
    """Build per-screen state for the global Quickshell V1 bottom status bar."""
    screens_out = []
    if manager is None:
        return {"screens": screens_out}
    for idx, screen in enumerate(getattr(manager, "screens", None) or ()):
        group = getattr(screen, "group", None)
        group_name = getattr(group, "name", "") if group is not None else ""
        dl = get_desktop_layout(group)
        meta = workspace_meta_for(group_name)
        mode = "desktop" if dl is not None else meta["mode"]
        visible = group is not None and not _screen_has_fullscreen_window(
            manager, group, excluding=excluding
        )
        windows_out = []
        if group is not None:
            current = getattr(group, "current_window", None)
            if current is excluding:
                current = None
            active_owner = _dock_focus_owner(current)
            if active_owner is excluding:
                active_owner = None
            for win in iter_desktop_group_windows(manager, group):
                if win is excluding:
                    continue
                if not is_dock_visible_window(win):
                    continue
                classes = _window_classes(win)
                app_name = classes[-1] if classes else ""
                title = (getattr(win, "name", None) or "").strip() or app_name or "Window"
                focused = win is active_owner and not getattr(win, "minimized", False)
                windows_out.append({
                    "wid": int(getattr(win, "wid", 0) or 0),
                    "title": title,
                    "app": app_name,
                    "icon": resolve_dock_icon(win),
                    "focused": focused,
                    "minimized": bool(getattr(win, "minimized", False)),
                    "maximized": bool(getattr(win, "maximized", False)),
                    "urgent": bool(getattr(win, "urgent", False)) and not focused,
                })
        sx = int(getattr(screen, "x", 0) or 0)
        sy = int(getattr(screen, "y", 0) or 0)
        sw = int(getattr(screen, "width", 0) or 0)
        sh = int(getattr(screen, "height", 0) or 0)
        gap = getattr(screen, "bottom", None)
        gap_size = int(getattr(gap, "fullsize", getattr(gap, "size", 0)) or 0) if gap is not None else 0
        if gap_size > 0:
            reserve = gap_size
        elif dl is not None and sw > 0 and sh > 0:
            reserve = dl.effective_bottom_reserve(ScreenRect(sx, sy, sw, sh))
        else:
            reserve = DESKTOP_DOCK_RESERVE if sh > 1440 else DESKTOP_DOCK_LOGICAL_HEIGHT
        screens_out.append({
            "index": int(getattr(screen, "index", idx)),
            "x": sx,
            "y": sy,
            "width": sw,
            "height": sh,
            "visible": visible,
            "group": group_name,
            "group_name": meta["name"],
            "group_label": meta["name"],
            "group_icon_kind": meta["icon_kind"],
            "group_icon_path": meta["icon_path"],
            "group_color": meta["color"],
            "mode": mode,
            "bottom_reserve": reserve,
            "windows": windows_out,
        })
    return {"screens": screens_out}


def publish_desktop_dock(
    manager,
    *,
    path: pathlib.Path | None = None,
    socket_path: pathlib.Path | None = None,
    excluding=None,
):
    """Push dock state immediately via SOCK_DGRAM + sync Static dock + atomic JSON snapshot."""
    if manager is None:
        return None
    if path is None and getattr(manager, "_amos_switching_group_depth", 0):
        return None
    if path is None:
        if type(manager) is not Qtile:
            return None
        path = desktop_dock_state_path()
        if socket_path is None:
            socket_path = desktop_dock_socket_path()
    payload = build_desktop_dock_state(manager, excluding=excluding)
    _sync_static_dock_windows(manager, payload)
    encoded = json.dumps(payload, ensure_ascii=False, separators=(",", ":"))
    key = str(path)
    if _DOCK_LAST_PAYLOAD.get(key) == encoded and path.exists():
        return payload
    tmp_path = path.with_suffix(".json.tmp")
    try:
        path.parent.mkdir(parents=True, exist_ok=True)
        tmp_path.write_text(encoded + "\n", encoding="utf-8")
        os.replace(tmp_path, path)
        _DOCK_LAST_PAYLOAD[key] = encoded
    except OSError:
        try:
            tmp_path.unlink(missing_ok=True)
        except OSError:
            pass
    if socket_path is not None:
        _push_desktop_dock_datagram(encoded, socket_path)
    return payload


def _set_ewmh_state_atoms(window, atom_names: tuple[str, ...], enabled: bool) -> None:
    """Keep X11 _NET_WM_STATE atoms in sync with Qtile's desktop window state."""
    manager = getattr(window, "qtile", None)
    conn = getattr(getattr(manager, "core", None), "conn", None)
    atoms = getattr(conn, "atoms", None)
    xwin = getattr(window, "window", None)
    set_wm_state = getattr(window, "set_wm_state", None)
    if atoms is None or xwin is None or not callable(set_wm_state):
        return
    get_prop = getattr(xwin, "get_property", None)
    if not callable(get_prop):
        return
    try:
        prev = set(get_prop("_NET_WM_STATE", "ATOM", unpack=int) or ())
        target = {atoms[name] for name in atom_names}
    except Exception:
        return
    new_state = (prev | target) if enabled else (prev - target)
    if new_state == prev:
        return
    window._amos_syncing_ewmh_state = True
    try:
        set_wm_state(prev, new_state)
    except Exception:
        pass
    finally:
        window._amos_syncing_ewmh_state = False


def sync_ewmh_maximized_state(window, maximized: bool) -> None:
    _set_ewmh_state_atoms(
        window,
        ("_NET_WM_STATE_MAXIMIZED_HORZ", "_NET_WM_STATE_MAXIMIZED_VERT"),
        bool(maximized),
    )


def sync_ewmh_hidden_state(window, hidden: bool) -> None:
    _set_ewmh_state_atoms(window, ("_NET_WM_STATE_HIDDEN",), bool(hidden))


def compute_desktop_restore_geometry(window, area: ScreenRect) -> tuple[int, int, int, int]:
    """Return a sane non-maximized (x, y, w, h) inside `area` when unmaximizing."""
    hints = getattr(window, "hints", None) or {}
    min_w = int(hints.get("min_width") or 0) if isinstance(hints, dict) else 0
    min_h = int(hints.get("min_height") or 0) if isinstance(hints, dict) else 0
    min_w = max(240, min(min_w, area.width))
    min_h = max(180, min(min_h, area.height))

    bw = getattr(window, "base_width", None)
    bh = getattr(window, "base_height", None)
    bx = getattr(window, "base_x", None)
    by = getattr(window, "base_y", None)

    near_full = (
        bw is None
        or bh is None
        or bw <= 0
        or bh <= 0
        or (bw >= int(area.width * 0.92) and bh >= int(area.height * 0.92))
    )
    if near_full:
        w = min(area.width - 64 if area.width > 400 else area.width, max(min_w, int(area.width * 0.72)))
        h = min(area.height - 48 if area.height > 300 else area.height, max(min_h, int(area.height * 0.78)))
        x = area.x + max(0, (area.width - w) // 2)
        y = area.y + max(0, (area.height - h) // 2)
        return (x, y, max(1, w), max(1, h))

    w = max(min_w, min(int(bw), area.width))
    h = max(min_h, min(int(bh), area.height))
    x = area.x + max(0, (area.width - w) // 2) if bx is None else int(bx)
    y = area.y + max(0, (area.height - h) // 2) if by is None else int(by)
    x = max(area.x, min(x, area.x + max(0, area.width - w)))
    y = max(area.y, min(y, area.y + max(0, area.height - h)))
    return (x, y, w, h)


def clamp_desktop_window_geometry(
    x: int, y: int, w: int, h: int, area: ScreenRect
) -> tuple[int, int, int, int]:
    """Clamp a floating desktop-mode window cleanly inside `area` (above the bottom taskbar)."""
    w = max(1, min(int(w), area.width))
    h = max(1, min(int(h), area.height))
    x = int(x)
    y = int(y)
    # Full-work-area windows snap to (area.x, area.y) instead of drifting into the taskbar.
    if w >= area.width - 4 and h >= area.height - 4:
        return (area.x, area.y, w, h)
    # Keep titlebar reachable and prevent tall windows from colliding with the bottom taskbar.
    max_x = area.x + area.width - min(w, 80)
    min_x = area.x - w + min(w, 80)
    x = max(min_x, min(x, max_x))
    if y < area.y:
        y = area.y
    if y + h > area.y + area.height:
        y = max(area.y, area.y + area.height - h)
    return (x, y, w, h)


def minimize_desktop_window(window) -> None:
    """Minimize a window in a DesktopLayout workspace and hand focus to the next visible window."""
    was_max = bool(getattr(window, "maximized", False))
    window._amos_pre_minimize_maximized = was_max
    if not was_max and callable(getattr(window, "save_float_state", None)):
        window.save_float_state()
    group = getattr(window, "group", None)
    was_focused = group is not None and getattr(group, "current_window", None) is window
    window.minimized = True
    sync_ewmh_hidden_state(window, True)
    if was_focused and group is not None:
        manager = getattr(window, "qtile", None)
        next_win = next(
            (
                other
                for other in reversed(list(iter_desktop_group_windows(manager, group)))
                if other is not window
                and is_dock_visible_window(other)
                and not getattr(other, "minimized", False)
            ),
            None,
        )
        if next_win is not None and callable(getattr(group, "focus", None)):
            group.focus(next_win, warp=False)
            if getattr(next_win, "floating", False):
                raise_window_below_dock(manager, next_win)
            else:
                raise_static_docks(manager)
        else:
            group.current_window = None
            clear_focus = getattr(getattr(manager, "core", None), "clear_focus", None)
            if callable(clear_focus):
                clear_focus()


def restore_desktop_window(window) -> None:
    """Restore a minimized DesktopLayout window cleanly to FLOATING or MAXIMIZED."""
    was_maximized = bool(getattr(window, "_amos_pre_minimize_maximized", False))
    window._amos_pre_minimize_maximized = False
    saved_base = (
        getattr(window, "base_x", None),
        getattr(window, "base_y", None),
        getattr(window, "base_width", None),
        getattr(window, "base_height", None),
        getattr(window, "saved_float_state", None),
    )
    if was_maximized:
        window.maximized = True
        if saved_base[0] is not None:
            (
                window.base_x,
                window.base_y,
                window.base_width,
                window.base_height,
                window.saved_float_state,
            ) = saved_base
    else:
        # Note: Window.enable_floating() is a no-op when _float_state == MINIMIZED!
        # Transition explicitly via _reconfigure_floating(..., FloatStates.FLOATING).
        x = getattr(window, "x", 0)
        y = getattr(window, "y", 0)
        w = getattr(window, "width", 1) or 1
        h = getattr(window, "height", 1) or 1
        if saved_base[2] and saved_base[3]:
            x = saved_base[0] if saved_base[0] is not None else x
            y = saved_base[1] if saved_base[1] is not None else y
            w, h = saved_base[2], saved_base[3]
        dl = get_desktop_layout(window)
        group = getattr(window, "group", None)
        screen = getattr(group, "screen", None) if group is not None else None
        if dl is not None and screen is not None:
            area = dl.work_area(
                ScreenRect(
                    getattr(screen, "dx", getattr(screen, "x", 0)),
                    getattr(screen, "dy", getattr(screen, "y", 0)),
                    getattr(screen, "dwidth", getattr(screen, "width", 0)),
                    getattr(screen, "dheight", getattr(screen, "height", 0)),
                )
            )
            x, y, w, h = clamp_desktop_window_geometry(x, y, w, h, area)
        reconf = getattr(window, "_reconfigure_floating", None)
        if screen is not None and callable(reconf):
            reconf(x=x, y=y, w=w, h=h, new_float_state=FloatStates.FLOATING)
        elif screen is None:
            window._float_state = FloatStates.FLOATING
            window.float_x = x
            window.float_y = y
            window._float_width = w
            window._float_height = h
            window.width = w
            window.height = h
        else:
            window.enable_floating()
    sync_ewmh_hidden_state(window, False)
    group = getattr(window, "group", None)
    if getattr(group, "screen", None) is not None and callable(getattr(window, "unhide", None)):
        window.unhide()


def _restore_minimized_desktop_window(window) -> None:
    restore_desktop_window(window)


def _is_window_obscured_in_group(manager, group, window) -> bool:
    """Return True if another visible window in `group` is currently stacked above `window`."""
    root = getattr(getattr(manager, "core", None), "_root", None)
    query_tree = getattr(root, "query_tree", None)
    if not callable(query_tree):
        return False
    try:
        stack = list(query_tree())
    except Exception:
        return False
    target_wid = getattr(window, "wid", None)
    if target_wid not in stack:
        return False
    target_pos = stack.index(target_wid)
    for other in iter_desktop_group_windows(manager, group):
        if other is window or not is_dock_visible_window(other):
            continue
        if getattr(other, "minimized", False) or getattr(other, "hidden", False):
            continue
        other_wid = getattr(other, "wid", None)
        if other_wid in stack and stack.index(other_wid) > target_pos:
            return True
    return False


def activate_window_from_tray(manager, window) -> bool:
    """Switch to a window's workspace, restore if minimized, and focus/raise it."""
    if manager is None or window is None:
        return False
    manager._amos_tray_activation_until = 0.0
    manager._amos_tray_activation_pid = None
    manager._amos_last_blocked_activation = None
    group = getattr(window, "group", None)
    if group is None:
        return False
    if isinstance(group, ScratchPad) or getattr(group, "name", None) == "scratchpad":
        activate = getattr(window, "activate", None)
        if callable(activate):
            return bool(activate())
        return False

    cur_screen = getattr(manager, "current_screen", None)
    if getattr(group, "screen", None) is None:
        if cur_screen is not None and callable(getattr(cur_screen, "set_group", None)):
            cur_screen.set_group(group)
    elif group.screen is not cur_screen:
        focus_scr = getattr(manager, "focus_screen", None)
        if callable(focus_scr):
            focus_scr(group.screen.index, warp=False)

    if getattr(window, "minimized", False):
        if (
            get_desktop_layout(window) is not None
            or getattr(window, "saved_float_state", None) != FloatStates.NOT_FLOATING
        ):
            restore_desktop_window(window)
        else:
            window.minimized = False
    if getattr(window, "hidden", False) and callable(getattr(window, "unhide", None)):
        window.unhide()

    group.focus(window, False)
    if getattr(window, "floating", False) and get_desktop_layout(window) is None:
        raise_window_below_dock(manager, window)

    conn = getattr(getattr(manager, "core", None), "conn", None)
    flush = getattr(conn, "flush", None)
    if callable(flush):
        flush()
    publish_desktop_dock(manager)
    return True


def _is_in_scratchpad(window) -> bool:
    group = getattr(window, "group", None)
    return isinstance(group, ScratchPad) or getattr(group, "name", None) == "scratchpad"


def arm_tray_activation(manager, ttl: float = 0.8, pid: int | None = None) -> dict:
    """Grant a short-lived, single-use activation token for an explicit SNI tray click.

    This mirrors Wayland's xdg-activation-v1 / KWin's user-timestamp token:
    unprompted background _NET_ACTIVE_WINDOW requests still follow
    focus_on_window_activation='urgent', while an explicit tray click honors
    the app's activation immediately with zero timers or app-specific hacks.
    Hidden ScratchPad windows only consume tokens explicitly scoped to their PID.
    """
    now = time.monotonic()
    target_pid = pid if (isinstance(pid, int) and pid > 0) else None
    blocked = getattr(manager, "_amos_last_blocked_activation", None)
    if blocked is not None:
        blocked_ts, blocked_wid = blocked
        manager._amos_last_blocked_activation = None
        if (now - blocked_ts) <= 0.15:
            win = getattr(manager, "windows_map", {}).get(blocked_wid)
            if isinstance(win, QtileWindow) and getattr(win, "wid", None) == blocked_wid:
                in_scratchpad = _is_in_scratchpad(win)
                if not in_scratchpad or (target_pid is not None and _window_pid(win) == target_pid):
                    manager._amos_tray_activation_until = 0.0
                    manager._amos_tray_activation_pid = None
                    activate_window_from_tray(manager, win)
                    return {"ok": True, "action": "arm_activation", "activated": blocked_wid}
    manager._amos_tray_activation_until = now + max(0.05, float(ttl))
    manager._amos_tray_activation_pid = target_pid
    return {"ok": True, "action": "arm_activation"}


def consume_tray_activation(manager, window, *, record_if_blocked: bool = False) -> bool:
    """Consume an armed tray activation token and immediately activate `window`."""
    if manager is None or window is None:
        return False
    in_scratchpad = _is_in_scratchpad(window)
    now = time.monotonic()
    until = float(getattr(manager, "_amos_tray_activation_until", 0.0) or 0.0)
    armed_pid = getattr(manager, "_amos_tray_activation_pid", None)
    if until >= now:
        if in_scratchpad and (armed_pid is None or _window_pid(window) != armed_pid):
            return False
        manager._amos_tray_activation_until = 0.0
        manager._amos_tray_activation_pid = None
        manager._amos_last_blocked_activation = None
        return activate_window_from_tray(manager, window)
    if record_if_blocked and not in_scratchpad:
        wid = getattr(window, "wid", None)
        if wid is not None:
            manager._amos_last_blocked_activation = (now, wid)
    return False


def _window_pid(window):
    cached = getattr(window, "_amos_cached_pid", None)
    if isinstance(cached, int) and cached > 0:
        return cached
    get_pid = getattr(window, "get_pid", None)
    if not callable(get_pid):
        return None
    try:
        pid = get_pid()
    except Exception:
        return None
    if isinstance(pid, int) and pid > 0:
        try:
            window._amos_cached_pid = pid
        except Exception:
            pass
        return pid
    return None


def activate_sni_pid(manager, pid: int) -> dict:
    """Bring an off-screen or minimized app window owning an SNI tray icon to the foreground.

    On X11 tiling WMs, inactive workspaces are unmapped (XUnmapWindow). Qt5's
    QXcbWindow::requestActivateWindow() returns early when m_mapped == false,
    emitting neither _NET_ACTIVE_WINDOW nor MapRequest. Matching the SNI
    service's D-Bus Unix PID against EWMH _NET_WM_PID bridges this generically
    for every app with zero app-name hardcoding or timers.
    """
    if manager is not None and isinstance(pid, int) and pid > 0:
        candidates = []
        for win in (getattr(manager, "windows_map", None) or {}).values():
            if not isinstance(win, QtileWindow):
                continue
            group = getattr(win, "group", None)
            if group is None or isinstance(group, ScratchPad):
                continue
            if is_app_overlay(win) or is_exempt_floating_window(win):
                continue
            if _window_pid(win) == pid:
                candidates.append(win)
        if candidates:
            candidates.sort(
                key=lambda w: (
                    0 if getattr(w, "urgent", False) else 1,
                    0 if is_app_primary_window(w) else 1,
                    0 if w is getattr(w.group, "current_window", None) else 1,
                    getattr(w, "wid", 0),
                )
            )
            target = candidates[0]
            cur_screen = getattr(manager, "current_screen", None)
            off_screen = getattr(target.group, "screen", None) is not cur_screen
            needs_restore = bool(
                getattr(target, "minimized", False) or getattr(target, "hidden", False)
            )
            if off_screen or needs_restore:
                activate_window_from_tray(manager, target)
                return {
                    "ok": True,
                    "action": "activate_sni_pid",
                    "activated": getattr(target, "wid", 0),
                }
    # App is closed-to-tray (0 windows), in a ScratchPad, or already visible on current screen:
    # arm the single-use activation token so any follow-up activation/map request is honored.
    return arm_tray_activation(manager, pid=pid)


def desktop_dock_action(manager, action: str, xid: int):
    """Handle click actions from the Quickshell bottom taskbar."""
    if action == "arm_activation":
        return arm_tray_activation(manager)
    if action == "activate_sni_pid":
        try:
            pid = int(xid)
        except (TypeError, ValueError):
            pid = 0
        return activate_sni_pid(manager, pid)
    try:
        wid = int(xid)
    except (TypeError, ValueError) as exc:
        raise ValueError("invalid window ID") from exc
    window = getattr(manager, "windows_map", {}).get(wid)
    if not isinstance(window, QtileWindow) or getattr(window, "wid", None) != wid:
        return {"ok": False, "reason": "not_found"}
    group = getattr(window, "group", None)
    if group is None:
        return {"ok": False, "reason": "no_group"}
    if getattr(group, "screen", None) is not None and group.screen is not getattr(manager, "current_screen", None):
        focus_scr = getattr(manager, "focus_screen", None)
        if callable(focus_scr):
            focus_scr(group.screen.index, warp=False)

    is_desktop = get_desktop_layout(group) is not None

    if action == "activate":
        if getattr(window, "minimized", False):
            restore_desktop_window(window)
            group.focus(window, False)
            if getattr(window, "floating", False) and callable(getattr(window, "bring_to_front", None)):
                window.bring_to_front()
            raise_static_docks(manager)
        elif (
            window is not getattr(group, "current_window", None)
            or getattr(window, "hidden", False)
            or (is_desktop and _is_window_obscured_in_group(manager, group, window))
        ):
            if getattr(window, "hidden", False) and getattr(group, "screen", None) is not None:
                if callable(getattr(window, "unhide", None)):
                    window.unhide()
            group.focus(window, False)
            if getattr(window, "floating", False) and callable(getattr(window, "bring_to_front", None)):
                window.bring_to_front()
            raise_static_docks(manager)
        elif is_desktop:
            minimize_desktop_window(window)
    elif action == "toggle_maximize":
        if getattr(window, "minimized", False):
            restore_desktop_window(window)
            window.maximized = True
        else:
            window.maximized = not bool(getattr(window, "maximized", False))
        group.focus(window, False)
        if getattr(window, "floating", False) and callable(getattr(window, "bring_to_front", None)):
            window.bring_to_front()
        raise_static_docks(manager)
    elif action == "close":
        window.kill()
    else:
        raise ValueError(f"unknown dock action: {action!r}")

    conn = getattr(getattr(manager, "core", None), "conn", None)
    flush = getattr(conn, "flush", None)
    if callable(flush):
        flush()
    publish_desktop_dock(manager)
    return {"ok": True, "wid": wid, "action": action}


def install_desktop_commands():
    registered = getattr(Qtile, "_commands", {}).copy()
    exposed = expose_command("desktop_dock_action")(desktop_dock_action)
    setattr(Qtile, "desktop_dock_action", exposed)
    registered["desktop_dock_action"] = exposed
    Qtile._commands = registered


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


def _read_proc_cmdline(pid):
    try:
        with open(f"/proc/{pid}/cmdline", "rb") as stream:
            return stream.read()
    except OSError:
        return None


_CHROME_USER_DATA_DIR_PREFIX = b"--user-data-dir="
_CHROME_USER_DATA_DIR_FLAG = b"--user-data-dir"
_CHROME_PACKED_USER_DATA_DIR_RE = re.compile(rb"(?:^|\s)--user-data-dir(?:=|\s+)")


def _main_chrome_profile_variants() -> frozenset[bytes]:
    raw = os.environ.get("ABUSH_CHROME_PROFILE") or os.path.expanduser(
        "~/.config/google-chrome-main"
    )
    expanded = os.path.expanduser(raw)
    variants = {
        os.fsencode(raw),
        os.fsencode(expanded),
        os.fsencode(os.path.normpath(expanded)),
    }
    try:
        variants.add(os.fsencode(os.path.realpath(expanded)))
    except OSError:
        pass
    return frozenset(v for v in variants if v)


def _path_matches_variants(raw_path: bytes, variants: frozenset[bytes]) -> bool:
    if not raw_path:
        return False
    if raw_path in variants:
        return True
    try:
        text = os.fsdecode(raw_path)
        expanded = os.path.expanduser(text)
        candidates = {os.fsencode(os.path.normpath(expanded))}
        try:
            candidates.add(os.fsencode(os.path.realpath(expanded)))
        except OSError:
            pass
        return bool(candidates & variants)
    except (OSError, ValueError):
        return False


def cmdline_matches_chrome_profile(
    payload: bytes, profile_variants: frozenset[bytes]
) -> bool:
    """Return True iff a Chrome /proc/<pid>/cmdline targets one of `profile_variants`."""
    if not payload or not profile_variants:
        return False
    arguments = payload.split(b"\0")
    last_value = None
    for index in range(1, len(arguments)):
        argument = arguments[index]
        if argument.startswith(_CHROME_USER_DATA_DIR_PREFIX):
            last_value = argument[len(_CHROME_USER_DATA_DIR_PREFIX):]
        elif argument == _CHROME_USER_DATA_DIR_FLAG and index + 1 < len(arguments):
            last_value = arguments[index + 1]
    if last_value is not None:
        return _path_matches_variants(last_value, profile_variants)

    fields = [argument for argument in arguments if argument]
    if len(fields) != 1 or b" " not in fields[0] or _CHROME_USER_DATA_DIR_FLAG not in fields[0]:
        return False
    packed = fields[0]
    matches = list(_CHROME_PACKED_USER_DATA_DIR_RE.finditer(packed))
    if not matches:
        return False
    rest = packed[matches[-1].end():]
    if not rest:
        return False
    for variant in profile_variants:
        if rest.startswith(variant):
            suffix = rest[len(variant):].lstrip(b"/")
            if not suffix or suffix[:1].isspace():
                return True
    token = rest.split(None, 1)[0]
    return _path_matches_variants(token, profile_variants)


def is_main_chrome_window(window) -> bool:
    """Return True only for Chrome windows belonging to the canonical main browser profile."""
    classes = _window_classes(window)
    if "Google-chrome" not in classes:
        return False
    variants = _main_chrome_profile_variants()
    pid = _window_pid(window)
    if pid is not None:
        payload = _read_proc_cmdline(pid)
        if payload is not None:
            return cmdline_matches_chrome_profile(payload, variants)
    instance = classes[0] if classes and isinstance(classes[0], str) else ""
    if instance.startswith("google-chrome (") and instance.endswith(")"):
        return _path_matches_variants(
            os.fsencode(instance[len("google-chrome ("):-1]),
            variants,
        )
    return False


MAIN_CHROME_MATCH = Match(wm_class="Google-chrome") & Match(func=is_main_chrome_window)


def _window_exe(window):
    cached = getattr(window, "_amos_cached_exe", None)
    if isinstance(cached, str) and cached:
        return cached
    pid = _window_pid(window)
    if pid is None:
        return None
    exe = _read_proc_exe(pid)
    if isinstance(exe, str) and exe:
        try:
            window._amos_cached_exe = exe
        except Exception:
            pass
    return exe


def matches_app_suite(window, classes, exe_prefix):
    win_classes = _window_classes(window)
    if any(cls in classes for cls in win_classes):
        return True
    if exe_prefix:
        exe = _window_exe(window)
        return isinstance(exe, str) and exe.startswith(exe_prefix)
    return False


WECOM_MATCH = Match(func=lambda win: matches_app_suite(win, WECOM_CLASSES, WECOM_EXE_PREFIX))
WECHAT_MATCH = Match(func=lambda win: matches_app_suite(win, WECHAT_CLASSES, WECHAT_EXE_PREFIX))
FEISHU_MATCH = Match(func=lambda win: matches_app_suite(win, FEISHU_CLASSES, FEISHU_EXE_PREFIX))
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


SUPPRESSED_MEETING_POPUP_NAMES = frozenset({"EmojiFloatWnd"})


def is_suppressed_meeting_popup(window) -> bool:
    """Identify unwanted Tencent Meeting floating popups (e.g. EmojiFloatWnd) kept hidden."""
    if window is None:
        return False
    if getattr(window, "name", None) not in SUPPRESSED_MEETING_POPUP_NAMES:
        return False
    return any(cls in MEETING_OVERLAY_CLASSES for cls in _window_classes(window))


def is_app_overlay(window):
    """Identify WeCom/WeChat non-focusable or stays-on-top notification/toast popups."""
    classes = _window_classes(window)
    if not any(cls in BORDERLESS_APP_CLASSES for cls in classes):
        return False
    hints = getattr(window, "hints", None)
    if isinstance(hints, dict) and hints.get("input") is not None and not hints.get("input"):
        return True
    if any(cls in MEETING_OVERLAY_CLASSES for cls in classes):
        return False
    if any(state in _APP_OVERLAY_STATES for state in _window_net_wm_states(window)):
        return True
    return False


APP_OVERLAY_MATCH = Match(func=is_app_overlay)


def is_meeting_pinned_window(window):
    """Identify focusable always-on-top meeting windows (e.g. PiP / mini bar / share HUD)."""
    classes = _window_classes(window)
    if not any(cls in MEETING_OVERLAY_CLASSES for cls in classes):
        return False
    hints = getattr(window, "hints", None)
    if isinstance(hints, dict) and hints.get("input") is not None and not hints.get("input"):
        return False
    return any(state in _APP_OVERLAY_STATES for state in _window_net_wm_states(window))


MEETING_PINNED_MATCH = Match(func=is_meeting_pinned_window)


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
FEISHU_PRIMARY_CLASSES = FEISHU_CLASSES
WECOM_MAIN_TITLES = frozenset({"企业微信", "WeCom"})
WECHAT_MAIN_TITLES = frozenset({"微信", "WeChat"})
FEISHU_MAIN_TITLES = frozenset({"飞书", "Feishu", "Lark"})
_NON_PRIMARY_WM_TYPES = frozenset({
    "dialog",
    "utility",
    "splash",
    "toolbar",
    *BORDERLESS_POPUP_WM_TYPES,
})


def _primary_app_family(window):
    """Return (primary_classes, main_titles) for WeCom/WeChat/Feishu core windows, else None."""
    classes = _window_classes(window)
    if any(cls in WECOM_PRIMARY_CLASSES for cls in classes):
        return (WECOM_PRIMARY_CLASSES, WECOM_MAIN_TITLES)
    if any(cls in WECHAT_PRIMARY_CLASSES for cls in classes):
        return (WECHAT_PRIMARY_CLASSES, WECHAT_MAIN_TITLES)
    if any(cls in FEISHU_PRIMARY_CLASSES for cls in classes):
        return (FEISHU_PRIMARY_CLASSES, FEISHU_MAIN_TITLES)
    return None


def _matches_main_title(title, main_titles):
    if not isinstance(title, str):
        return False
    if title in main_titles:
        return True
    if main_titles is FEISHU_MAIN_TITLES:
        return any(title.endswith(f" - {suffix}") for suffix in main_titles)
    return False


def _is_primary_candidate(window, main_titles):
    if not _matches_main_title(getattr(window, "name", None), main_titles):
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
    """Return True only for the single canonical primary main window of WeCom/WeChat/Feishu."""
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
        candidates = [
            other
            for other in windows_map.values()
            if any(cls in primary_classes for cls in _window_classes(other))
            and _is_primary_candidate(other, main_titles)
        ]
        if candidates:
            canonical = min(
                candidates,
                key=lambda w: (
                    getattr(w, "name", None) not in main_titles,
                    bool(getattr(w, "floating", False)),
                    not bool(getattr(w, "maximized", False)),
                    -(int(getattr(w, "width", 0) or 0) * int(getattr(w, "height", 0) or 0)),
                    getattr(w, "wid", 0),
                ),
            )
            return canonical is window
    return True


_FEISHU_QUIT_COOLDOWN = 2.0


def is_feishu_primary_window(window) -> bool:
    """Return True only for Feishu's single canonical primary main window."""
    if window is None:
        return False
    family = _primary_app_family(window)
    if family is None or family[0] is not FEISHU_PRIMARY_CLASSES:
        return False
    w = int(getattr(window, "width", 0) or 0)
    h = int(getattr(window, "height", 0) or 0)
    if w > 0 and h > 0 and (w < 600 or h < 400):
        return False
    return is_app_primary_window(window)


def quit_feishu_for_window(manager, window) -> bool:
    """Trigger a clean, non-blocking Feishu quit via `feishu-ctl quit` (deduped per PID)."""
    spawn = getattr(manager, "spawn", None)
    if not callable(spawn):
        return False
    pid = _window_pid(window)
    key = pid if (isinstance(pid, int) and pid > 1) else 0
    now = time.monotonic()
    state = getattr(manager, "_amos_runtime", None)
    if not isinstance(state, dict):
        state = {}
        try:
            manager._amos_runtime = state
        except Exception:
            pass
    cooldowns = state.setdefault("feishu_quit_cooldowns", {})
    last_ts = float(cooldowns.get(key, 0.0) or 0.0)
    if last_ts > 0.0 and (now - last_ts) < _FEISHU_QUIT_COOLDOWN:
        return True
    cooldowns[key] = now
    cmd = f"feishu-ctl quit --pid {pid}" if key else "feishu-ctl quit"
    try:
        spawn(cmd)
    except Exception:
        return False
    return True


def is_app_subwindow(window):
    """Float every non-primary WeCom/WeChat sub-window and WeChatAppEx, keeping main tiled."""
    if window is None or is_app_overlay(window):
        return False
    if SHARED_WMPF_CLASS in _window_classes(window):
        return True
    family = _primary_app_family(window)
    if family is None or family[0] is FEISHU_PRIMARY_CLASSES:
        return False
    return not is_app_primary_window(window)


APP_SUBWINDOW_MATCH = Match(func=is_app_subwindow)


def _is_large_standalone_window(window) -> bool:
    """Return True if a floating window covers >= 72% of its screen in both dimensions."""
    group = getattr(window, "group", None)
    qtile = getattr(window, "qtile", None)
    screen = (getattr(group, "screen", None) if group is not None else None) or getattr(
        qtile, "current_screen", None
    )
    if screen is None:
        return False
    sw = int(getattr(screen, "width", 0) or 0)
    sh = int(getattr(screen, "height", 0) or 0)
    ww = int(getattr(window, "width", 0) or 0)
    wh = int(getattr(window, "height", 0) or 0)
    if sw <= 0 or sh <= 0 or ww <= 0 or wh <= 0:
        return False
    return ww >= int(sw * 0.72) and wh >= int(sh * 0.72)


def is_esc_closable_popup(window):
    """Identify explicit small WeCom floating dialogs/popups where Qtile assists Escape-to-close.

    Never hijacks bare Escape on WeChat (handled natively + layered Back in
    libwechat_next_unread.so), WeChatAppEx (Chromium web/mini-program Escape),
    Feishu, or any primary, maximized, fullscreen, or large standalone window.
    """
    if window is None or not getattr(window, "floating", False):
        return False
    if getattr(window, "maximized", False) or getattr(window, "fullscreen", False):
        return False
    if (
        is_app_overlay(window)
        or is_exempt_floating_window(window)
        or is_meeting_pinned_window(window)
        or is_suppressed_meeting_popup(window)
        or is_app_primary_window(window)
    ):
        return False
    classes = _window_classes(window)
    if not any(cls in WECOM_PRIMARY_CLASSES for cls in classes):
        return False
    if _is_large_standalone_window(window):
        return False
    if is_bounded_app_dialog(window):
        return True
    get_wm_type = getattr(window, "get_wm_type", None)
    if callable(get_wm_type):
        try:
            if get_wm_type() == "dialog":
                return True
        except Exception:
            pass
    is_transient_for = getattr(window, "is_transient_for", None)
    if callable(is_transient_for):
        try:
            if is_transient_for() is not None:
                return True
        except Exception:
            pass
    has_fixed_size = getattr(window, "has_fixed_size", None)
    if callable(has_fixed_size):
        try:
            if has_fixed_size():
                return True
        except Exception:
            pass
    return False


def is_wechat_main_window(window):
    """Identify the WeChat main window."""
    if not is_app_primary_window(window):
        return False
    return any(cls in WECHAT_PRIMARY_CLASSES for cls in _window_classes(window))


def esc_action_for_window(window):
    """Return dynamic Escape action for window: 'close' or None.

    Only explicit small WeCom floating dialogs/popups use Qtile's bare-Escape close grab.
    WeChat (MainWindow layered Back in libwechat_next_unread.so + native Qt dialogs),
    WeChatAppEx, Feishu, and all normal/maximized/primary windows keep native Escape.
    """
    if is_esc_closable_popup(window):
        return "close"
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
        *(
            Group(
                name,
                layout="desktop" if mode == "desktop" else ("max" if mode == "max" else None),
                layouts=None if mode == "tiling" else build_workspace_layouts(mode),
            )
            for name, mode in WORKSPACE_MODES.items()
        ),
    ]
    dgroups_app_rules = [
        Rule(Match(wm_class="kitty", title="local"), group="e"),
        Rule(Match(wm_class="kitty", title="work"), group="v"),
        Rule(Match(wm_class="kitty", title="remote"), group="i"),
        Rule(WECOM_MATCH, group=WECOM_GROUP),
        Rule(WECHAT_MATCH, group=WECHAT_GROUP),
        Rule(FEISHU_MATCH, group=FEISHU_GROUP),
        Rule(Match(wm_class="xfreerdp"), group="w"),
        Rule(MAIN_CHROME_MATCH, group="f"),
    ]
    layouts = [layout.MonadTall(border_width=0), layout.Max()]
    screens = [
        Screen(bottom=ResponsiveBottomGap(DESKTOP_DOCK_LOGICAL_HEIGHT)),
        Screen(bottom=ResponsiveBottomGap(DESKTOP_DOCK_LOGICAL_HEIGHT)),
    ]
    floating_border_colors = patches.ConditionalBorderColor(
        default="#FFB300",
        matches=[
            (scratchpad_matches["ioa"], "#F94144"),
            (scratchpad_matches["tdesktop"], "#70A288"),
            (scratchpad_matches["webchat"], "#2A9D8F"),
            (scratchpad_matches["chatgpt"], "#84A98C"),
            (scratchpad_matches["bookmarks"], "#4F6D7A"),
            (scratchpad_matches["stardict"], "#E83E8C"),
            (scratchpad_matches["phone"], "#38BDF8"),
            (Match(wm_class="Google-chrome", role="pop-up"), "#6A994E"),
            (Match(wm_class="copyq"), "#E9C46A"),
        ],
    )
    floating_layout = layout.Floating(
        border_width=patches.ConditionalBorderWidth(
            default=8,
            matches=[
                (Match(title="urxvt_scratchpad"), 0),
                (scratchpad_matches["phone"], 0),
                (Match(wm_class="flameshot"), 0),
                (Match(wm_class="kitty", title="float"), 0),
                (Match(wm_class="kitty", title="dtpick"), 0),
                (Match(title="quickshell-dock-popup"), 0),
                (BORDERLESS_APP_MATCH, 0),
                (MEETING_PINNED_MATCH, 0),
                (BORDERLESS_POPUP_MATCH, 0),
            ],
        ),
        border_focus=floating_border_colors,
        border_normal=floating_border_colors,
        float_rules=[
            MatchAny(*layout.Floating.default_float_rules)
            & ~Match(wm_class="xfreerdp")
            & ~Match(wm_class="mpv"),
            DESKTOP_GROUP_MATCH,
            BORDERLESS_POPUP_MATCH,
            APP_OVERLAY_MATCH,
            MEETING_PINNED_MATCH,
            BOUNDED_APP_DIALOG_MATCH,
            APP_SUBWINDOW_MATCH,
            Match(wm_class="Google-chrome", role="pop-up"),
            Match(wm_class="copyq"),
            Match(wm_class="TelegramDesktop"),
            Match(wm_class="kitty", title="dtpick"),
            Match(title="quickshell-dock-popup"),
        ],
        no_reposition_rules=[
            APP_OVERLAY_MATCH,
            MEETING_PINNED_MATCH,
            BORDERLESS_POPUP_MATCH,
            Match(title="quickshell-dock-popup"),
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
