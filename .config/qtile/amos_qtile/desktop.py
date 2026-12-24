"""Pure desktop declarations."""

import json
import os
import pathlib
import socket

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

WECHAT_GROUP = "3"
WECHAT_CLASSES = frozenset({"wechat", "WeChat"})
WECHAT_EXE_PREFIX = "/opt/wechat/"

SHARED_WMPF_CLASS = "WeChatAppEx"
BORDERLESS_APP_CLASSES = WECOM_CLASSES | WECHAT_CLASSES | {SHARED_WMPF_CLASS}
BORDERLESS_APP_MATCH = MatchAny(*(Match(wm_class=cls) for cls in sorted(BORDERLESS_APP_CLASSES)))

# Global V1 quiet bottom status bar height:
# 34 logical px -> 68 physical px at 2x HiDPI (4K 192 DPI) / 34 physical px at 1x (<=1440p).
DESKTOP_DOCK_LOGICAL_HEIGHT = 34
DESKTOP_DOCK_RESERVE = 68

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
    "n": {"mode": "tiling", "name": "Notes", "icon_kind": "notes", "icon_path": "", "color": "#ec4899"},
    "i": {"mode": "tiling", "name": "Remote", "icon_kind": "remote", "icon_path": "", "color": "#818cf8"},
    "o": {"mode": "tiling", "name": "Ops", "icon_kind": "ops", "icon_path": "", "color": "#14b8a6"},
    "c": {"mode": "tiling", "name": "Lab", "icon_kind": "lab", "icon_path": "", "color": "#c084fc"},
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
    "quickshell-tray",
    "quickshell-dock-popup",
    "quickshell-dock",
    "quickshell",
    "dtpick",
})
_EXEMPT_WINDOW_CLASSES = frozenset({"copyq"})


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
        for dropdown in getattr(scratchpad, "dropdowns", {}).values():
            if getattr(dropdown, "window", None) is window:
                return True
        for cfg in getattr(scratchpad, "_dropdownconfig", {}).values():
            match = getattr(cfg, "match", None)
            if match is not None:
                try:
                    if match.compare(window):
                        return True
                except Exception:
                    pass
    state = getattr(manager, "_amos_state", None)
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


def raise_static_docks(manager) -> None:
    """Keep visible Quickshell Static taskbar windows above normal windows, below active scratchpads."""
    windows_map = getattr(manager, "windows_map", None)
    if not isinstance(windows_map, dict):
        return
    raised = False
    touched_screens = []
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
        if screen is not None:
            touched_screens.append(screen)
    for screen in touched_screens:
        if _raise_foreground_exempt_windows(manager, screen):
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
            win.unhide()
            if callable(getattr(win, "bring_to_front", None)):
                win.bring_to_front()
            _raise_foreground_exempt_windows(manager, screen)
            flushed = True
    if flushed:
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


def is_dock_visible_window(window) -> bool:
    """Return True for every real interactive workspace window on a desktop workspace."""
    if window is None:
        return False
    if is_exempt_floating_window(window):
        return False
    get_wm_type = getattr(window, "get_wm_type", None)
    if callable(get_wm_type):
        try:
            if get_wm_type() in BORDERLESS_POPUP_WM_TYPES:
                return False
        except Exception:
            pass
    # Only hide non-interactive notification overlays (WM_HINTS.input == 0);
    # real interactive windows (including pinned meeting / floating call windows)
    # must always appear in the taskbar.
    if is_app_overlay(window):
        hints = getattr(window, "hints", None)
        if isinstance(hints, dict) and hints.get("input") == 0:
            return False
    return True


def iter_desktop_group_windows(manager, group):
    """Yield every managed window belonging to `group` without missing minimized/migrated ones."""
    seen: set[int] = set()
    for win in getattr(group, "windows", ()):
        wid = int(getattr(win, "wid", 0) or 0)
        if wid and wid in seen:
            continue
        if wid:
            seen.add(wid)
        yield win
    windows_map = getattr(manager, "windows_map", None)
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
    if getattr(target, "floating", False) and callable(getattr(target, "bring_to_front", None)):
        target.bring_to_front()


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


def _screen_has_fullscreen_window(manager, group) -> bool:
    if group is None:
        return False
    for win in iter_desktop_group_windows(manager, group):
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


def build_desktop_dock_state(manager) -> dict:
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
        visible = group is not None and not _screen_has_fullscreen_window(manager, group)
        windows_out = []
        if group is not None:
            current = getattr(group, "current_window", None)
            for win in iter_desktop_group_windows(manager, group):
                if not is_dock_visible_window(win):
                    continue
                classes = _window_classes(win)
                app_name = classes[-1] if classes else ""
                title = (getattr(win, "name", None) or "").strip() or app_name or "Window"
                focused = win is current and not getattr(win, "minimized", False)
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
):
    """Push dock state immediately via SOCK_DGRAM + sync Static dock + atomic JSON snapshot."""
    if manager is None:
        return None
    if path is None:
        if type(manager) is not Qtile:
            return None
        path = desktop_dock_state_path()
        if socket_path is None:
            socket_path = desktop_dock_socket_path()
    payload = build_desktop_dock_state(manager)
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
            if getattr(next_win, "floating", False) and callable(getattr(next_win, "bring_to_front", None)):
                next_win.bring_to_front()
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
        if callable(reconf):
            reconf(x=x, y=y, w=w, h=h, new_float_state=FloatStates.FLOATING)
        else:
            window.enable_floating()
    sync_ewmh_hidden_state(window, False)
    if callable(getattr(window, "unhide", None)):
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


def desktop_dock_action(manager, action: str, xid: int):
    """Handle click actions from the Quickshell bottom taskbar."""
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
    """Return True only for the single canonical primary main window of WeCom or WeChat."""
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
                    bool(getattr(w, "floating", False)),
                    getattr(w, "wid", 0),
                ),
            )
            return canonical is window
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
        Rule(Match(wm_class="xfreerdp"), group="w"),
        Rule(Match(wm_class="Google-chrome"), group="f"),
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
                (Match(title="quickshell-dock-popup"), 0),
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
            DESKTOP_GROUP_MATCH,
            BORDERLESS_POPUP_MATCH,
            APP_OVERLAY_MATCH,
            BOUNDED_APP_DIALOG_MATCH,
            APP_SUBWINDOW_MATCH,
            Match(wm_class="Google-chrome", role="pop-up"),
            Match(wm_class="copyq"),
            Match(wm_class="TelegramDesktop"),
            Match(wm_class="kitty", title="dtpick"),
            Match(title="quickshell-tray"),
            Match(title="quickshell-dock-popup"),
        ],
        no_reposition_rules=[
            APP_OVERLAY_MATCH,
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
