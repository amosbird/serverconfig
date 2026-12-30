"""Small Qtile 0.37/X11 adapters, installed explicitly and never chained."""

from importlib.metadata import version
import copy
import time

import xcffib.xproto
from libqtile import hook
from libqtile.backend.base import Internal as QtileInternal, Window as QtileWindow
from libqtile.backend.base.window import FloatStates
from libqtile.backend.x11 import core as x11_core, xcbq
from libqtile.backend.x11.window import IconicState, NormalState, Static as _X11Static, Window, XWindow, _Window
from libqtile.config import Screen, ScreenRect
from libqtile.group import _Group
from libqtile.layout.floating import Floating
from libqtile.core.manager import Qtile
from libqtile.utils import remove_dbus_rules
from libqtile.scratchpad import ScratchPad, WindowVisibilityToggler

from . import bindings, runtime, scratchpads


# Chromium/Ozone only throttles background rendering on _NET_WM_STATE_HIDDEN,
# FreeRDP suppresses remote frame updates on UnmapNotify + IconicState, and
# Qt5/iOALinux needs IconicState + _NET_WM_STATE_HIDDEN to stay synchronized
# when hidden in ScratchPad. Keep main browser profiles out so background
# browser automation stays intact.
HIDDEN_STATE_CLASSES = frozenset({"chatgpt", "webchat", "xfreerdp", "iOALinux"})


def manages_hidden_state(win):
    get_wm_class = getattr(win, "get_wm_class", None)
    if not callable(get_wm_class):
        return False
    try:
        classes = get_wm_class() or ()
    except Exception:
        return False
    return any(cls in HIDDEN_STATE_CLASSES for cls in classes)


def sync_hidden_state(win, hidden):
    if not manages_hidden_state(win):
        return
    xwin = getattr(win, "window", None)
    core = getattr(getattr(win, "qtile", None), "core", None)
    conn = getattr(core, "conn", None)
    if xwin is None or conn is None:
        return
    try:
        atom = conn.atoms["_NET_WM_STATE_HIDDEN"]
        state = list(xwin.get_property("_NET_WM_STATE", "ATOM", unpack=int) or ())
        if hidden:
            if atom not in state:
                state.append(atom)
                xwin.set_property("_NET_WM_STATE", state)
            win.state = IconicState
        else:
            if atom in state:
                state = [value for value in state if value != atom]
                xwin.set_property("_NET_WM_STATE", state)
            win.state = NormalState
    except Exception:
        pass


def _atom(conn, name):
    atoms = getattr(conn, "atoms", None)
    if atoms is None:
        return None
    if isinstance(atoms, dict):
        return atoms.get(name)
    try:
        return atoms[name]
    except Exception:
        return None


def _resource_id_mask(conn):
    raw = getattr(conn, "conn", None)
    get_setup = getattr(raw, "get_setup", None)
    if not callable(get_setup):
        return None
    try:
        mask = get_setup().resource_id_mask
    except Exception:
        return None
    return mask if isinstance(mask, int) and mask > 0 else None


def _window_prop_int(win, prop, prop_type):
    cache = getattr(win, "_amos_immutable_props", None)
    if isinstance(cache, dict) and prop in cache:
        return cache[prop]
    xwin = getattr(win, "window", None)
    if xwin is None:
        return None
    try:
        values = xwin.get_property(prop, prop_type, unpack=int) or ()
    except Exception:
        return None
    val = values[0] if values else None
    if val is not None:
        try:
            if not isinstance(cache, dict):
                cache = {}
                win._amos_immutable_props = cache
            cache[prop] = val
        except Exception:
            pass
    return val


def _window_prop_str(win, prop, prop_type):
    cache = getattr(win, "_amos_immutable_props", None)
    if isinstance(cache, dict) and prop in cache:
        return cache[prop]
    xwin = getattr(win, "window", None)
    if xwin is None:
        return None
    try:
        value = xwin.get_property(prop, prop_type, unpack=str)
    except Exception:
        return None
    val = value or None
    if val is not None:
        try:
            if not isinstance(cache, dict):
                cache = {}
                win._amos_immutable_props = cache
            cache[prop] = val
        except Exception:
            pass
    return val


def dedup_focused_state(win):
    """Collapse duplicate _NET_WM_STATE_FOCUSED atoms written by Qtile 0.37's _Window.focus."""
    xwin = getattr(win, "window", None)
    conn = getattr(getattr(getattr(win, "qtile", None), "core", None), "conn", None)
    atom = _atom(conn, "_NET_WM_STATE_FOCUSED")
    if xwin is None or atom is None:
        return
    try:
        state = list(xwin.get_property("_NET_WM_STATE", "ATOM", unpack=int) or ())
        if state.count(atom) <= 1:
            return
        seen = False
        cleaned = []
        for value in state:
            if value == atom:
                if seen:
                    continue
                seen = True
            cleaned.append(value)
        xwin.set_property("_NET_WM_STATE", cleaned)
    except Exception:
        pass


def clear_focused_state(win):
    """Strip all copies of _NET_WM_STATE_FOCUSED from an unfocused or hidden window."""
    xwin = getattr(win, "window", None)
    conn = getattr(getattr(getattr(win, "qtile", None), "core", None), "conn", None)
    atom = _atom(conn, "_NET_WM_STATE_FOCUSED")
    if xwin is None or atom is None:
        return
    try:
        state = list(xwin.get_property("_NET_WM_STATE", "ATOM", unpack=int) or ())
        if atom not in state:
            return
        xwin.set_property("_NET_WM_STATE", [value for value in state if value != atom])
    except Exception:
        pass


def clear_demands_attention_state(win):
    """Strip _NET_WM_STATE_DEMANDS_ATTENTION from win's X11 _NET_WM_STATE if present."""
    xwin = getattr(win, "window", None)
    conn = getattr(getattr(getattr(win, "qtile", None), "core", None), "conn", None)
    atom = _atom(conn, "_NET_WM_STATE_DEMANDS_ATTENTION")
    if xwin is None or atom is None:
        return
    try:
        state = list(xwin.get_property("_NET_WM_STATE", "ATOM", unpack=int) or ())
        if atom not in state:
            return
        xwin.set_property("_NET_WM_STATE", [value for value in state if value != atom])
    except Exception:
        pass


def _is_actively_focused(win) -> bool:
    manager = getattr(win, "qtile", None)
    if manager is None or getattr(manager, "current_window", None) is not win:
        return False
    return not getattr(win, "minimized", False) and not getattr(win, "hidden", False)


def new_urgent_get(self):
    return _Window._amos_urgent.fget(self)


def new_urgent_set(self, value):
    want = bool(value)
    if want and _is_actively_focused(self):
        want = False
        clear_demands_attention_state(self)
    was_urgent = bool(_Window._amos_urgent.fget(self))
    _Window._amos_urgent.fset(self, want)
    now_urgent = bool(_Window._amos_urgent.fget(self))
    if now_urgent != was_urgent:
        hook.fire("client_urgent_hint_changed", self)


new_urgent = property(new_urgent_get, new_urgent_set)


def new_update_hints(self):
    was_hint_urgent = bool((getattr(self, "hints", None) or {}).get("urgent", False))
    result = self._amos_update_hints()
    hints = getattr(self, "hints", None)
    if isinstance(hints, dict):
        flags = hints.get("flags")
        if isinstance(flags, set) and "PAspect" in flags:
            min_aspect = hints.get("min_aspect")
            max_aspect = hints.get("max_aspect")
            aspect_values = (
                *(min_aspect if isinstance(min_aspect, (tuple, list)) else (0,)),
                *(max_aspect if isinstance(max_aspect, (tuple, list)) else (0,)),
            )
            if len(aspect_values) < 4 or any(
                not isinstance(v, (int, float)) or v <= 0 for v in aspect_values
            ):
                flags.discard("PAspect")
    now_hint_urgent = bool((hints or {}).get("urgent", False))
    if was_hint_urgent and not now_hint_urgent and bool(getattr(self, "urgent", False)):
        clear_demands_attention_state(self)
        self.urgent = False
    return result


def _is_non_focusable_window(window) -> bool:
    return bool(
        runtime.desktop.is_app_overlay(window)
        or runtime.desktop.is_suppressed_meeting_popup(window)
        or runtime.desktop.is_non_focusable_exempt_window(window)
    )


def new_can_steal_focus_get(self):
    if _is_non_focusable_window(self):
        return False
    return _Window._amos_can_steal_focus.fget(self)


def new_can_steal_focus_set(self, value):
    return _Window._amos_can_steal_focus.fset(self, value)


new_can_steal_focus = property(new_can_steal_focus_get, new_can_steal_focus_set)


_MAXIMIZED_STATES = ("_NET_WM_STATE_MAXIMIZED_HORZ", "_NET_WM_STATE_MAXIMIZED_VERT")

# EWMH _NET_WM_MOVERESIZE direction constants
_MOVERESIZE_SIZE_TOPLEFT = 0
_MOVERESIZE_SIZE_TOP = 1
_MOVERESIZE_SIZE_TOPRIGHT = 2
_MOVERESIZE_SIZE_RIGHT = 3
_MOVERESIZE_SIZE_BOTTOMRIGHT = 4
_MOVERESIZE_SIZE_BOTTOM = 5
_MOVERESIZE_SIZE_BOTTOMLEFT = 6
_MOVERESIZE_SIZE_LEFT = 7
_MOVERESIZE_MOVE = 8
_MOVERESIZE_CANCEL = 11


def ensure_moveresize_supported(manager) -> None:
    """Advertise _NET_WM_MOVERESIZE and _NET_WORKAREA in _NET_SUPPORTED for Qt/CEF/Electron apps."""
    core = getattr(manager, "core", None)
    conn = getattr(core, "conn", None)
    root = getattr(core, "_root", None)
    atoms = getattr(conn, "atoms", None)
    if root is None or atoms is None:
        return
    try:
        wanted = []
        for name in ("_NET_WM_MOVERESIZE", "_NET_WORKAREA"):
            atom = _atom(conn, name)
            if atom is not None:
                wanted.append(atom)
        current = list(root.get_property("_NET_SUPPORTED", "ATOM", unpack=int) or ())
        changed = False
        for atom in wanted:
            if atom not in current:
                current.append(atom)
                changed = True
        if changed:
            root.set_property("_NET_SUPPORTED", current)
            flush = getattr(conn, "flush", None)
            if callable(flush):
                flush()
    except Exception:
        pass


def publish_ewmh_workarea(manager, *, force: bool = False) -> tuple[int, ...] | None:
    """Publish EWMH _NET_WORKAREA on the X11 root window so Qt/GTK/Electron popups avoid the dock."""
    if manager is None:
        return None
    core = getattr(manager, "core", None)
    conn = getattr(core, "conn", None)
    root = getattr(core, "_root", None)
    if root is None or not callable(getattr(root, "set_property", None)):
        return None
    groups = list(getattr(manager, "groups", ()) or ())
    screens = [s for s in (getattr(manager, "screens", ()) or ()) if hasattr(s, "width")]
    if not groups or not screens:
        return None
    fallback_screen = getattr(manager, "current_screen", None)
    if fallback_screen is None or not hasattr(fallback_screen, "width"):
        fallback_screen = screens[0]
    values: list[int] = []
    for group in groups:
        scr = getattr(group, "screen", None)
        if scr is None or not hasattr(scr, "width"):
            scr = fallback_screen
        sx = int(getattr(scr, "dx", getattr(scr, "x", 0)) or 0)
        sy = int(getattr(scr, "dy", getattr(scr, "y", 0)) or 0)
        sw = int(getattr(scr, "dwidth", getattr(scr, "width", 0)) or 0)
        sh = int(getattr(scr, "dheight", getattr(scr, "height", 0)) or 0)
        rect = ScreenRect(sx, sy, max(1, sw), max(1, sh))
        dl = runtime.desktop.get_desktop_layout(group)
        if dl is not None:
            rect = dl.work_area(rect)
        values.extend((rect.x, rect.y, max(1, rect.width), max(1, rect.height)))
    payload = tuple(values)
    state = runtime.get_state(manager)
    if not force and state.get("ewmh_workarea") == payload:
        return payload
    try:
        root.set_property("_NET_WORKAREA", list(payload))
        flush = getattr(conn, "flush", None)
        if callable(flush):
            flush()
        state["ewmh_workarea"] = payload
    except Exception:
        return None
    return payload


def _desktop_work_area_for_window(window):
    dl = runtime.desktop.get_desktop_layout(window)
    if dl is None:
        return None
    group = getattr(window, "group", None)
    screen = getattr(group, "screen", None) if group is not None else None
    if screen is None:
        finder = getattr(getattr(window, "qtile", None), "find_closest_screen", None)
        if callable(finder):
            screen = finder(getattr(window, "x", 0), getattr(window, "y", 0))
    if screen is None:
        return None
    rect = ScreenRect(
        getattr(screen, "dx", getattr(screen, "x", 0)),
        getattr(screen, "dy", getattr(screen, "y", 0)),
        getattr(screen, "dwidth", getattr(screen, "width", 0)),
        getattr(screen, "dheight", getattr(screen, "height", 0)),
    )
    return dl.work_area(rect)


def _resolve_border_width(bw, window) -> int:
    if hasattr(bw, "get_border_for_window"):
        bw = bw.get_border_for_window(window)
    return max(0, int(bw or 0))


def _is_window_being_dragged(manager, window) -> bool:
    if manager is None or window is None:
        return False
    return bool(
        (getattr(manager, "_drag", None) and getattr(manager, "current_window", None) is window)
        or (
            getattr(manager, "_amos_moveresize", None)
            and manager._amos_moveresize.get("window") is window
        )
    )


def cancel_window_resize_nudge(window) -> None:
    if window is None:
        return
    timer = getattr(window, "_amos_nudge_timer", None)
    if timer is not None:
        cancel = getattr(timer, "cancel", None)
        if callable(cancel):
            try:
                cancel()
            except Exception:
                pass
    try:
        window._amos_nudge_timer = None
        window._amos_needs_resize_nudge = False
        window._amos_nudge_gen = int(getattr(window, "_amos_nudge_gen", 0) or 0) + 1
    except Exception:
        pass


def _target_maximized_or_fullscreen_rect(window):
    group = getattr(window, "group", None)
    screen = getattr(group, "screen", None) if group is not None else None
    if screen is None:
        return None
    fl = getattr(group, "floating_layout", None)
    if getattr(window, "fullscreen", False):
        sw = int(getattr(screen, "width", 0) or 0)
        sh = int(getattr(screen, "height", 0) or 0)
        if sw <= 0 or sh <= 0:
            return None
        bw = _resolve_border_width(getattr(fl, "fullscreen_border_width", 0), window)
        target = (int(screen.x), int(screen.y), max(1, sw - 2 * bw), max(1, sh - 2 * bw))
    elif getattr(window, "maximized", False):
        rect = ScreenRect(
            int(getattr(screen, "dx", getattr(screen, "x", 0)) or 0),
            int(getattr(screen, "dy", getattr(screen, "y", 0)) or 0),
            int(getattr(screen, "dwidth", getattr(screen, "width", 0)) or 0),
            int(getattr(screen, "dheight", getattr(screen, "height", 0)) or 0),
        )
        dl = runtime.desktop.get_desktop_layout(window)
        if dl is not None:
            rect = dl.work_area(rect)
        if rect.width <= 0 or rect.height <= 0:
            return None
        bw = _resolve_border_width(getattr(fl, "max_border_width", 0), window)
        target = (rect.x, rect.y, max(1, rect.width - 2 * bw), max(1, rect.height - 2 * bw))
    else:
        return None
    # Respect hint-constrained placed geometry (e.g. terminal PResizeInc or PMaxSize)
    # when the window already sits within the target bounds, avoiding X11/Qtile desync.
    hints = getattr(window, "hints", None)
    flags = hints.get("flags", ()) if isinstance(hints, dict) else ()
    if ("PResizeInc" in flags or "PMaxSize" in flags):
        wx = int(getattr(window, "x", 0) or 0)
        wy = int(getattr(window, "y", 0) or 0)
        ww = int(getattr(window, "width", 0) or 0)
        wh = int(getattr(window, "height", 0) or 0)
        tx, ty, tw, th = target
        if ww > 0 and wh > 0 and wx >= tx and wy >= ty and wx + ww <= tx + tw and wy + wh <= ty + th:
            return (wx, wy, ww, wh)
    return target


def nudge_window_geometry(window, *, delay: float = 0.05) -> bool:
    """Emit a real X11 ConfigureNotify size transition (h-step -> h) for Chromium/Electron.

    Chromium's Ozone/X11 GeometryCache ignores synthetic ConfigureNotify (send_event=true)
    and no-op same-size ConfigureWindow calls. After XRandR monitor switches or rejected
    ConfigureRequests (e.g. Feishu's OnDisplayMetricsChanged handler), a brief 1-step
    height nudge forces Xorg to deliver two real ConfigureNotify events separated across
    event-loop ticks so Chromium relayouts and repaints the full maximized surface.
    """
    if window is None or runtime.desktop.is_exempt_floating_window(window):
        return False
    if getattr(window, "minimized", False) or getattr(window, "hidden", False):
        return False
    manager = getattr(window, "qtile", None)
    if _is_window_being_dragged(manager, window):
        return False
    xwin = getattr(window, "window", None)
    configure = getattr(xwin, "configure", None)
    if not callable(configure):
        return False
    rect = _target_maximized_or_fullscreen_rect(window)
    if rect is None:
        return False
    x, y, w, h = rect
    hints = getattr(window, "hints", None)
    h_inc = int(hints.get("height_inc") or 1) if isinstance(hints, dict) else 1
    step = h_inc if 1 <= h_inc <= 4 else 1
    min_h = int(hints.get("min_height") or 0) if isinstance(hints, dict) else 0
    if h <= max(min_h, 64) + step:
        return False

    cancel_window_resize_nudge(window)
    gen = int(getattr(window, "_amos_nudge_gen", 0) or 0)
    conn = getattr(getattr(manager, "core", None), "conn", None)
    flush = getattr(conn, "flush", None)

    try:
        configure(x=x, y=y, width=w, height=h - step)
        if callable(flush):
            flush()
    except Exception:
        return False

    def _restore():
        if getattr(window, "_amos_nudge_gen", None) != gen:
            return
        try:
            window._amos_nudge_timer = None
        except Exception:
            pass
        if manager is not None:
            windows_map = getattr(manager, "windows_map", None)
            if isinstance(windows_map, dict) and windows_map.get(getattr(window, "wid", None)) is not window:
                return
        if getattr(window, "minimized", False):
            return
        if getattr(window, "hidden", False):
            try:
                window._amos_needs_resize_nudge = True
            except Exception:
                pass
            return
        if _is_window_being_dragged(manager, window):
            return
        live = _target_maximized_or_fullscreen_rect(window)
        if live is None:
            return
        lx, ly, lw, lh = live
        try:
            configure(x=lx, y=ly, width=lw, height=lh)
            send_notify = getattr(window, "send_configure_notify", None)
            if callable(send_notify):
                send_notify(lx, ly, lw, lh)
            if callable(flush):
                flush()
        except Exception:
            pass

    call_later = getattr(manager, "call_later", None)
    if delay > 0 and callable(call_later):
        try:
            window._amos_nudge_timer = call_later(delay, _restore)
            return True
        except Exception:
            pass
    _restore()
    return True


def reconcile_maximized_after_screen_change(manager) -> None:
    """Nudge visible maximized/fullscreen windows and arm off-screen ones after XRandR changes."""
    if manager is None:
        return
    windows_map = getattr(manager, "windows_map", None)
    if not isinstance(windows_map, dict):
        return
    live_screens = [s for s in (getattr(manager, "screens", None) or ()) if hasattr(s, "group")]
    live_ids = {id(s) for s in live_screens}
    for win in list(windows_map.values()):
        if not isinstance(win, QtileWindow):
            continue
        if runtime.desktop.is_exempt_floating_window(win):
            continue
        if getattr(win, "minimized", False):
            continue
        if not (getattr(win, "maximized", False) or getattr(win, "fullscreen", False)):
            continue
        group = getattr(win, "group", None)
        screen = getattr(group, "screen", None) if group is not None else None
        is_visible = (
            screen is not None
            and id(screen) in live_ids
            and getattr(screen, "group", None) is group
            and not getattr(win, "hidden", False)
        )
        if is_visible:
            nudge_window_geometry(win)
        else:
            try:
                win._amos_needs_resize_nudge = True
            except Exception:
                pass


def new_reconfigure_floating(
    self, x=None, y=None, w=None, h=None, new_float_state=FloatStates.FLOATING
):
    if new_float_state not in (FloatStates.MAXIMIZED, FloatStates.FULLSCREEN):
        cancel_window_resize_nudge(self)
    dl = runtime.desktop.get_desktop_layout(self)
    if dl is not None and new_float_state == FloatStates.MAXIMIZED and h is not None:
        area = _desktop_work_area_for_window(self)
        if area is not None:
            group = getattr(self, "group", None)
            bw = _resolve_border_width(
                getattr(getattr(group, "floating_layout", None), "max_border_width", 0),
                self,
            )
            max_h = max(1, area.height - 2 * bw)
            h = min(h, max_h)
    result = self._amos_reconfigure_floating(
        x=x, y=y, w=w, h=h, new_float_state=new_float_state
    )
    if dl is not None:
        if new_float_state == FloatStates.MAXIMIZED:
            runtime.desktop.sync_ewmh_maximized_state(self, True)
            runtime.desktop.sync_ewmh_hidden_state(self, False)
        elif new_float_state == FloatStates.MINIMIZED:
            runtime.desktop.sync_ewmh_hidden_state(self, True)
        elif new_float_state == FloatStates.FLOATING:
            runtime.desktop.sync_ewmh_maximized_state(self, False)
            runtime.desktop.sync_ewmh_hidden_state(self, False)
    manager = getattr(self, "qtile", None)
    if manager is not None and getattr(manager, "current_window", None) is self:
        runtime.sync_esc_close(manager, window=self)
    return result


def new_restore_float_state(self):
    if runtime.desktop.get_desktop_layout(self) is None:
        return self._amos_restore_float_state()
    area = _desktop_work_area_for_window(self)
    if area is not None:
        x, y, w, h = runtime.desktop.compute_desktop_restore_geometry(self, area)
        self.x, self.y, self.width, self.height = x, y, w, h
        self.base_x, self.base_y, self.base_width, self.base_height = x, y, w, h
        self.saved_float_state = FloatStates.FLOATING
        self._reconfigure_floating(x=x, y=y, w=w, h=h, new_float_state=FloatStates.FLOATING)
        return
    if self.saved_float_state == FloatStates.NOT_FLOATING:
        self.saved_float_state = FloatStates.FLOATING
    return self._amos_restore_float_state()


def new_update_state(self):
    self._amos_update_state()
    if getattr(self, "_amos_syncing_ewmh_state", False):
        return
    if runtime.desktop.get_desktop_layout(self) is None:
        return
    if (
        not getattr(self, "floating", False)
        or getattr(self, "fullscreen", False)
        or getattr(self, "minimized", False)
    ):
        return
    xwin = getattr(self, "window", None)
    get_state = getattr(xwin, "get_net_wm_state", None)
    if not callable(get_state):
        return
    try:
        states = get_state() or ()
    except Exception:
        return
    want_max = all(atom in states for atom in _MAXIMIZED_STATES)
    if bool(getattr(self, "maximized", False)) != want_max:
        self.maximized = want_max


def _cancel_desktop_moveresize(manager) -> bool:
    if manager is None or getattr(manager, "_amos_moveresize", None) is None:
        return False
    session = manager._amos_moveresize
    manager._amos_moveresize = None
    core = getattr(manager, "core", None)
    ungrab = getattr(core, "ungrab_pointer", None)
    if callable(ungrab):
        try:
            ungrab()
        except Exception:
            pass
    win = session.get("window")
    if win is not None and getattr(win, "_float_state", None) == FloatStates.FLOATING:
        win.base_x = win.x
        win.base_y = win.y
        win.base_width = win.width
        win.base_height = win.height
        win.saved_float_state = FloatStates.FLOATING
    runtime.desktop.publish_desktop_dock(manager)
    return True


def _start_desktop_moveresize(window, x_root: int, y_root: int, direction: int) -> bool:
    manager = getattr(window, "qtile", None)
    if manager is None or getattr(window, "fullscreen", False):
        return False
    if direction == _MOVERESIZE_CANCEL:
        return _cancel_desktop_moveresize(manager)
    if direction not in (
        _MOVERESIZE_SIZE_TOPLEFT,
        _MOVERESIZE_SIZE_TOP,
        _MOVERESIZE_SIZE_TOPRIGHT,
        _MOVERESIZE_SIZE_RIGHT,
        _MOVERESIZE_SIZE_BOTTOMRIGHT,
        _MOVERESIZE_SIZE_BOTTOM,
        _MOVERESIZE_SIZE_BOTTOMLEFT,
        _MOVERESIZE_SIZE_LEFT,
        _MOVERESIZE_MOVE,
    ):
        return False

    area = _desktop_work_area_for_window(window)
    if getattr(window, "maximized", False):
        old_w = max(1, int(getattr(window, "width", 1) or 1))
        old_x = int(getattr(window, "x", 0) or 0)
        ratio = max(0.05, min(0.95, (x_root - old_x) / old_w))
        window.maximized = False
        if direction == _MOVERESIZE_MOVE and area is not None:
            new_w = int(getattr(window, "width", old_w) or old_w)
            new_x = int(x_root - ratio * new_w)
            new_x = max(area.x - new_w + 80, min(new_x, area.x + area.width - 80))
            new_y = max(area.y, min(y_root - 24, area.y + area.height - 60))
            window.tweak_float(x=new_x, y=new_y)
    elif not getattr(window, "floating", False):
        window.enable_floating()

    group = getattr(window, "group", None)
    if group is not None and callable(getattr(group, "focus", None)):
        group.focus(window, warp=False)
    if callable(getattr(window, "bring_to_front", None)):
        window.bring_to_front()
    runtime.desktop.raise_static_docks(manager)

    manager._amos_moveresize = {
        "window": window,
        "direction": direction,
        "start_x": int(x_root),
        "start_y": int(y_root),
        "orig_x": int(getattr(window, "x", 0) or 0),
        "orig_y": int(getattr(window, "y", 0) or 0),
        "orig_w": max(1, int(getattr(window, "width", 1) or 1)),
        "orig_h": max(1, int(getattr(window, "height", 1) or 1)),
        "area": area,
    }
    core = getattr(manager, "core", None)
    grab = getattr(core, "grab_pointer", None)
    if callable(grab):
        grab()
    return True


def _apply_desktop_moveresize_motion(manager, x: int, y: int) -> bool:
    session = getattr(manager, "_amos_moveresize", None)
    if session is None:
        return False
    win = session["window"]
    if win is None or getattr(win, "wid", None) not in (getattr(manager, "windows_map", None) or {}):
        _cancel_desktop_moveresize(manager)
        return True
    direction = session["direction"]
    dx = int(x) - session["start_x"]
    dy = int(y) - session["start_y"]
    ox, oy, ow, oh = session["orig_x"], session["orig_y"], session["orig_w"], session["orig_h"]
    area = session.get("area")

    if direction == _MOVERESIZE_MOVE:
        nx = ox + dx
        ny = oy + dy
        if area is not None:
            ny = max(area.y, min(ny, area.y + area.height - 48))
        win.tweak_float(x=nx, y=ny)
        return True

    hints = getattr(win, "hints", None) or {}
    min_w = max(160, int(hints.get("min_width") or 0)) if isinstance(hints, dict) else 160
    min_h = max(120, int(hints.get("min_height") or 0)) if isinstance(hints, dict) else 120
    max_w = int(hints.get("max_width") or 0) if isinstance(hints, dict) else 0
    max_h = int(hints.get("max_height") or 0) if isinstance(hints, dict) else 0

    nx, ny, nw, nh = ox, oy, ow, oh
    from_left = direction in (_MOVERESIZE_SIZE_TOPLEFT, _MOVERESIZE_SIZE_LEFT, _MOVERESIZE_SIZE_BOTTOMLEFT)
    from_right = direction in (_MOVERESIZE_SIZE_TOPRIGHT, _MOVERESIZE_SIZE_RIGHT, _MOVERESIZE_SIZE_BOTTOMRIGHT)
    from_top = direction in (_MOVERESIZE_SIZE_TOPLEFT, _MOVERESIZE_SIZE_TOP, _MOVERESIZE_SIZE_TOPRIGHT)
    from_bottom = direction in (_MOVERESIZE_SIZE_BOTTOMLEFT, _MOVERESIZE_SIZE_BOTTOM, _MOVERESIZE_SIZE_BOTTOMRIGHT)

    if from_right:
        nw = ow + dx
        if max_w > 0:
            nw = min(nw, max_w)
        nw = max(min_w, nw)
    elif from_left:
        nw = ow - dx
        if max_w > 0:
            nw = min(nw, max_w)
        nw = max(min_w, nw)
        nx = ox + (ow - nw)

    if from_bottom:
        nh = oh + dy
        if max_h > 0:
            nh = min(nh, max_h)
        if area is not None:
            nh = min(nh, max(min_h, area.y + area.height - ny))
        nh = max(min_h, nh)
    elif from_top:
        nh = oh - dy
        if max_h > 0:
            nh = min(nh, max_h)
        nh = max(min_h, nh)
        ny = oy + (oh - nh)
        if area is not None and ny < area.y:
            nh = max(min_h, (oy + oh) - area.y)
            ny = (oy + oh) - nh

    win.tweak_float(x=nx, y=ny, w=nw, h=nh)
    return True


def new_static_grab_click(self):
    if getattr(self, "name", None) == "quickshell":
        return
    return self._amos_static_grab_click()


def new_process_button_motion(self, x: int, y: int) -> None:
    if _apply_desktop_moveresize_motion(self, x, y):
        return
    return self._amos_process_button_motion(x, y)


def new_process_button_release(self, button_code: int, modmask: int) -> bool:
    if _cancel_desktop_moveresize(self):
        return True
    return self._amos_process_button_release(button_code, modmask)


def new_atom_get_name(self, atom):
    """Guard all libqtile X11 AtomCache.get_name() callers against invalid/uninterned atoms."""
    if not isinstance(atom, int) or atom <= 0:
        return ""
    try:
        return self._amos_get_name(atom)
    except xcffib.xproto.AtomError:
        return ""


def _valid_x11_atom(atoms, atom) -> bool:
    if not isinstance(atom, int) or atom <= 0:
        return False
    get_name = getattr(atoms, "get_name", None)
    if not callable(get_name):
        return True
    try:
        return bool(get_name(atom))
    except xcffib.xproto.AtomError:
        return False


def new_get_wm_hints(self):
    """Guard XWindow.get_wm_hints against truncated WM_HINTS properties."""
    try:
        return self._amos_get_wm_hints()
    except IndexError:
        return None


def new_get_wm_normal_hints(self):
    """Guard XWindow.get_wm_normal_hints against truncated WM_NORMAL_HINTS properties."""
    try:
        return self._amos_get_wm_normal_hints()
    except IndexError:
        return None


def new_get_net_wm_state(self):
    """Read _NET_WM_STATE while ignoring invalid/uninterned X11 atom IDs (Qt/WeChat AtomError)."""
    r = self.get_property("_NET_WM_STATE", "ATOM", unpack=int)
    if not r:
        return []
    names = []
    for atom in r:
        if not isinstance(atom, int) or atom <= 0:
            continue
        try:
            name = self.conn.atoms.get_name(atom)
        except xcffib.xproto.AtomError:
            continue
        if name:
            names.append(name)
    return [xcbq.WindowStates.get(name, name) for name in names]


def _purge_orphan_group_window(manager, wid: int) -> bool:
    """Remove any half-constructed window leaked into group.windows without windows_map entry."""
    if manager is None or not wid:
        return False
    windows_map = getattr(manager, "windows_map", None)
    if isinstance(windows_map, dict) and wid in windows_map:
        return False
    purged = False
    affected_groups = []
    seen_fl = set()
    groups = list(getattr(manager, "groups", ()) or ())
    for group in groups:
        fl = getattr(group, "floating_layout", None)
        fl_clients = getattr(fl, "clients", None) if fl is not None else None
        candidates = []
        seen = set()
        sources = [
            getattr(group, "windows", ()) or (),
            getattr(group, "tiled_windows", ()) or (),
            getattr(group, "focus_history", ()) or (),
        ]
        for layout in getattr(group, "layouts", ()) or ():
            if layout is fl:
                continue
            clients = getattr(layout, "clients", None)
            if clients is None or (fl_clients is not None and clients is fl_clients):
                continue
            sources.append(clients)
        for seq in sources:
            for win in list(seq):
                if getattr(win, "wid", None) == wid and id(win) not in seen:
                    seen.add(id(win))
                    candidates.append(win)
        group_touched = False
        for win in candidates:
            purged = True
            group_touched = True
            cancel_window_resize_nudge(win)
            while win in (getattr(group, "windows", ()) or ()):
                try:
                    group.windows.remove(win)
                except ValueError:
                    break
            if getattr(group, "last_focused", None) is win:
                try:
                    group.last_focused = None
                except Exception:
                    pass
            for seq_name in ("focus_history", "tiled_windows"):
                seq = getattr(group, seq_name, None)
                if isinstance(seq, set):
                    seq.discard(win)
                elif isinstance(seq, list):
                    while win in seq:
                        seq.remove(win)
            for layout in getattr(group, "layouts", ()) or ():
                if layout is fl:
                    continue
                clients = getattr(layout, "clients", None)
                if fl_clients is not None and clients is fl_clients:
                    continue
                remove_l = getattr(layout, "remove", None)
                if callable(remove_l):
                    while clients is not None and win in clients:
                        try:
                            remove_l(win)
                        except Exception:
                            break
            try:
                win.group = None
            except Exception:
                pass
        if group_touched:
            affected_groups.append(group)
        if fl is not None and id(fl) not in seen_fl:
            seen_fl.add(id(fl))
            remove_fl = getattr(fl, "remove", None)
            if fl_clients is not None and callable(remove_fl):
                fl_matches = [win for win in list(fl_clients) if getattr(win, "wid", None) == wid]
                for win in fl_matches:
                    purged = True
                    cancel_window_resize_nudge(win)
                    owner = getattr(win, "group", None)
                    if owner in groups and owner not in affected_groups:
                        affected_groups.append(owner)
                    while win in fl_clients:
                        try:
                            remove_fl(win)
                        except Exception:
                            break
                    try:
                        win.group = None
                    except Exception:
                        pass
    for group in affected_groups:
        if getattr(group, "screen", None) is not None:
            layout_all = getattr(group, "layout_all", None)
            if callable(layout_all):
                try:
                    layout_all()
                except Exception:
                    pass
    if purged:
        runtime.desktop.publish_desktop_dock(manager)
    return purged


def new_window_init(self, window, qtile):
    """Roll back group/layout membership if Window.__init__ aborts before qtile.manage()."""
    try:
        return self._amos_window_init(window, qtile)
    except Exception:
        wid = getattr(window, "wid", None)
        if wid is not None:
            _purge_orphan_group_window(qtile, wid)
        raise


def new_kill(self):
    if runtime.desktop.is_feishu_primary_window(self):
        if runtime.desktop.quit_feishu_for_window(getattr(self, "qtile", None), self):
            return
    return self._amos_kill()


new_kill._cmd = True


def new_unmanage(self, wid: int) -> None:
    state = getattr(self, "_amos_runtime", None)
    reloading = isinstance(state, dict) and bool(state.get("reload_active"))
    windows_map = getattr(self, "windows_map", None)
    closing_win = windows_map.get(wid) if isinstance(windows_map, dict) else None
    feishu_primary_closing = (
        not reloading
        and closing_win is not None
        and runtime.desktop.is_feishu_primary_window(closing_win)
    )
    try:
        Qtile._amos_unmanage(self, wid)
    except Exception:
        if isinstance(windows_map, dict):
            windows_map.pop(wid, None)
        _purge_orphan_group_window(self, wid)
        raise
    _purge_orphan_group_window(self, wid)
    if feishu_primary_closing:
        runtime.desktop.quit_feishu_for_window(self, closing_win)


def new_handle_ClientMessage(self, event):
    conn = getattr(getattr(getattr(self, "qtile", None), "core", None), "conn", None)
    active_atom = _atom(conn, "_NET_ACTIVE_WINDOW")
    if active_atom is not None and active_atom == event.type:
        source = event.data.data32[0]
        if source == 2:
            if not isinstance(getattr(self, "group", None), ScratchPad):
                runtime.desktop.activate_window_from_tray(self.qtile, self)
                return
        elif runtime.desktop.consume_tray_activation(
            self.qtile, self, record_if_blocked=True
        ):
            return
    atoms = getattr(conn, "atoms", None)
    dl = runtime.desktop.get_desktop_layout(self)
    if atoms is not None:
        opcode = event.type
        data32 = event.data.data32
        state_atom = _atom(conn, "_NET_WM_STATE")
        if state_atom is not None and state_atom == opcode:
            raw_props = (data32[1], data32[2])
            has_invalid_prop = any(p and not _valid_x11_atom(atoms, p) for p in raw_props)
            if has_invalid_prop:
                xwin = getattr(self, "window", None)
                if xwin is not None:
                    prev_state = xwin.get_property("_NET_WM_STATE", "ATOM", unpack=int) or ()
                    current_state = {p for p in prev_state if _valid_x11_atom(atoms, p)}
                    action = data32[0]
                    for prop in raw_props:
                        if not _valid_x11_atom(atoms, prop):
                            continue
                        if action == 0:  # _NET_WM_STATE_REMOVE
                            current_state.discard(prop)
                        elif action == 1:  # _NET_WM_STATE_ADD
                            current_state.add(prop)
                        elif action == 2:  # _NET_WM_STATE_TOGGLE
                            current_state ^= {prop}
                    xwin.set_property("_NET_WM_STATE", list(current_state))
                result = None
            else:
                result = self._amos_handle_ClientMessage(event)
            if dl is not None:
                self.update_state()
                runtime.desktop.publish_desktop_dock(self.qtile)
            return result
        if dl is not None:
            moveresize_atom = _atom(conn, "_NET_WM_MOVERESIZE")
            if moveresize_atom is not None and moveresize_atom == opcode:
                _start_desktop_moveresize(self, data32[0], data32[1], data32[2])
                return
            change_state_atom = _atom(conn, "WM_CHANGE_STATE")
            if change_state_atom is not None and change_state_atom == opcode:
                req = data32[0]
                if req == IconicState:
                    runtime.desktop.minimize_desktop_window(self)
                    runtime.desktop.publish_desktop_dock(self.qtile)
                    return
                if req == NormalState:
                    if getattr(self, "minimized", False):
                        group = getattr(self, "group", None)
                        on_screen = group is not None and getattr(group, "screen", None) is not None
                        runtime.desktop.restore_desktop_window(self)
                        if on_screen:
                            group.focus(self, False)
                            if getattr(self, "floating", False):
                                self.bring_to_front()
                            runtime.desktop.raise_static_docks(self.qtile)
                        runtime.desktop.publish_desktop_dock(self.qtile)
                    return
    return self._amos_handle_ClientMessage(event)


def new_handle_ConfigureRequest(self, event):
    cw = xcffib.xproto.ConfigWindow
    if (
        (event.value_mask & cw.StackMode)
        and getattr(event, "stack_mode", None) == xcffib.xproto.StackMode.Above
        and runtime.desktop.consume_tray_activation(self.qtile, self, record_if_blocked=True)
    ):
        return False
    if runtime.desktop.get_desktop_layout(self) is None or not getattr(self, "floating", False):
        return self._amos_handle_ConfigureRequest(event)
    if getattr(self, "minimized", False):
        return False
    if (
        getattr(self.qtile, "_drag", None) and self.qtile.current_window == self
    ) or (
        getattr(self.qtile, "_amos_moveresize", None)
        and self.qtile._amos_moveresize.get("window") is self
    ):
        return
    cw = xcffib.xproto.ConfigWindow
    req_width = event.width if event.value_mask & cw.Width else self.width
    req_height = event.height if event.value_mask & cw.Height else self.height
    width = req_width
    height = req_height
    x = event.x if event.value_mask & cw.X else self.x
    y = event.y if event.value_mask & cw.Y else self.y

    area = _desktop_work_area_for_window(self)
    place_bw = self.borderwidth
    locked_mode = False
    if getattr(self, "fullscreen", False):
        group = getattr(self, "group", None)
        screen = getattr(group, "screen", None) if group is not None else None
        if screen is not None and getattr(screen, "width", 0) > 0 and getattr(screen, "height", 0) > 0:
            locked_mode = True
            place_bw = _resolve_border_width(
                getattr(getattr(group, "floating_layout", None), "fullscreen_border_width", 0),
                self,
            )
            x, y = screen.x, screen.y
            width = max(1, screen.width - 2 * place_bw)
            height = max(1, screen.height - 2 * place_bw)
    elif area is not None:
        if getattr(self, "maximized", False):
            # Per EWMH, maximized windows stay locked to the screen work area across
            # client ConfigureRequests (e.g. Chromium/Electron display-change updates);
            # unmaximizing happens via _NET_WM_STATE ClientMessage or _NET_WM_MOVERESIZE.
            locked_mode = True
            group = getattr(self, "group", None)
            place_bw = _resolve_border_width(
                getattr(getattr(group, "floating_layout", None), "max_border_width", 0),
                self,
            )
            x, y = area.x, area.y
            width = max(1, area.width - 2 * place_bw)
            height = max(1, area.height - 2 * place_bw)
        elif (
            y < area.y
            or y + height > area.y + area.height
            or (width >= area.width - 4 and height >= area.height - 4)
        ):
            x, y, width, height = runtime.desktop.clamp_desktop_window_geometry(
                x, y, width, height, area
            )

    size_overridden = locked_mode and (req_width != width or req_height != height)
    if self.group and self.group.screen:
        self.place(x, y, width, height, place_bw, self.bordercolor)
        if size_overridden:
            if not getattr(self, "hidden", False):
                now = time.monotonic()
                target_sig = (x, y, width, height)
                last_ts = float(getattr(self, "_amos_last_cr_nudge_ts", 0.0) or 0.0)
                last_sig = getattr(self, "_amos_last_cr_nudge_rect", None)
                # Rate-limit ConfigureRequest-driven nudges per target rect so a client
                # that replies to ConfigureNotify with another ConfigureRequest cannot loop.
                if last_sig != target_sig or (now - last_ts) >= 0.5:
                    if nudge_window_geometry(self):
                        self._amos_last_cr_nudge_ts = now
                        self._amos_last_cr_nudge_rect = target_sig
            else:
                self._amos_needs_resize_nudge = True
    elif locked_mode:
        self.x, self.y, self.width, self.height = x, y, width, height
        if size_overridden:
            self._amos_needs_resize_nudge = True
    if getattr(self, "_float_state", None) == FloatStates.FLOATING:
        self.base_x, self.base_y, self.base_width, self.base_height = x, y, width, height
        self.saved_float_state = FloatStates.FLOATING
    self.update_state()
    return False


def new_focus(self, warp=True):
    if _is_non_focusable_window(self):
        return
    manager = getattr(self, "qtile", None)
    root = getattr(getattr(manager, "core", None), "_root", None)
    old_wid = None
    if root is not None:
        try:
            active = root.get_property("_NET_ACTIVE_WINDOW", "WINDOW", unpack=int) or ()
            if active:
                old_wid = active[0]
        except Exception:
            old_wid = None
    result = self._amos_focus(warp)
    if (
        runtime.desktop.get_desktop_layout(self) is not None
        and getattr(self, "floating", False)
        and not getattr(self, "fullscreen", False)
        and callable(getattr(self, "bring_to_front", None))
    ):
        runtime.desktop.raise_window_below_dock(manager, self)
    elif (
        getattr(self, "name", None) == "quickshell-dock-popup"
        and not getattr(self, "fullscreen", False)
        and callable(getattr(self, "bring_to_front", None))
    ):
        self.bring_to_front()
    dedup_focused_state(self)
    current_wid = getattr(getattr(self, "window", None), "wid", getattr(self, "wid", None))
    if old_wid is not None and old_wid != current_wid and root is not None:
        try:
            new_active = root.get_property("_NET_ACTIVE_WINDOW", "WINDOW", unpack=int) or ()
        except Exception:
            new_active = ()
        if new_active and new_active[0] == current_wid:
            old_win = (getattr(manager, "windows_map", None) or {}).get(old_wid)
            if old_win is not None and not isinstance(old_win, QtileInternal):
                clear_focused_state(old_win)
    return result


new_focus._cmd = True


def ensure_focus_sink(core):
    """Create a 1x1 off-screen InputOnly sibling window so clear_focus delivers FocusOut."""
    wid = getattr(core, "_amos_focus_sink", None)
    if wid is not None:
        return wid
    conn = getattr(core, "conn", None)
    root = getattr(core, "_root", None)
    raw = getattr(conn, "conn", None)
    if raw is None or root is None:
        return None
    try:
        wid = raw.generate_id()
        raw.core.CreateWindow(
            0,
            wid,
            root.wid,
            -1,
            -1,
            1,
            1,
            0,
            xcffib.xproto.WindowClass.InputOnly,
            0,
            xcffib.xproto.CW.OverrideRedirect,
            [1],
        )
        raw.core.MapWindow(wid)
    except Exception:
        return None
    core._amos_focus_sink = wid
    return wid


def clear_focus(self):
    """Deactivate the previously active window cleanly when switching to an empty group."""
    manager = getattr(self, "qtile", None)
    root = getattr(self, "_root", None)
    if root is not None and manager is not None:
        try:
            active = root.get_property("_NET_ACTIVE_WINDOW", "WINDOW", unpack=int) or ()
        except Exception:
            active = ()
        if active:
            old_win = (getattr(manager, "windows_map", None) or {}).get(active[0])
            if old_win is not None and not isinstance(old_win, QtileInternal):
                grab_click = getattr(old_win, "_grab_click", None)
                if callable(grab_click):
                    try:
                        grab_click()
                    except Exception:
                        pass
                clear_focused_state(old_win)
    raw = getattr(getattr(self, "conn", None), "conn", None)
    if raw is not None:
        sink = ensure_focus_sink(self)
        target = sink if sink is not None else xcffib.xproto.InputFocus.PointerRoot
        try:
            raw.core.SetInputFocus(
                xcffib.xproto.InputFocus.PointerRoot,
                target,
                xcffib.xproto.Time.CurrentTime,
            )
        except Exception:
            pass
    return x11_core.Core._amos_clear_focus(self)


def is_window_hidden(manager, win):
    if getattr(win, "hidden", False):
        return True
    group = getattr(win, "group", None)
    if group is None:
        return True
    screen = getattr(group, "screen", None)
    if screen is None:
        return True
    screens = getattr(manager, "screens", None) or ()
    if screens:
        live_ids = {id(live) for live in screens}
        if id(screen) not in live_ids or getattr(screen, "group", None) is not group:
            return True
    return False


_IGNORED_OR_WINDOW_TYPES = (
    "_NET_WM_WINDOW_TYPE_NOTIFICATION",
    "_NET_WM_WINDOW_TYPE_DOCK",
    "_NET_WM_WINDOW_TYPE_DESKTOP",
)


def _xwin_wm_classes(xwin):
    get_wm_class = getattr(xwin, "get_wm_class", None)
    if callable(get_wm_class):
        try:
            classes = get_wm_class()
            if classes:
                return tuple(c for c in classes if c)
        except Exception:
            pass
    try:
        raw = xwin.get_property("WM_CLASS", "STRING", unpack=str)
    except Exception:
        return ()
    if not raw:
        return ()
    if isinstance(raw, (tuple, list)):
        return tuple(str(c) for c in raw if c)
    return tuple(part for part in str(raw).split("\0") if part)


def read_tooltip_owner(conn, wid):
    """Inspect an override-redirect X11 window; return owner metadata for tooltips and app popups."""
    tooltip_atom = _atom(conn, "_NET_WM_WINDOW_TYPE_TOOLTIP")
    if tooltip_atom is None:
        return None
    xwin = XWindow(conn, wid)
    types = xwin.get_property("_NET_WM_WINDOW_TYPE", "ATOM", unpack=int) or ()
    is_tooltip = tooltip_atom in types
    if not is_tooltip:
        ignored = {
            atom for name in _IGNORED_OR_WINDOW_TYPES if (atom := _atom(conn, name)) is not None
        }
        if any(t in ignored for t in types):
            return None
        classes = _xwin_wm_classes(xwin)
        if not any(cls in runtime.desktop.SWEEPABLE_OR_POPUP_CLASSES for cls in classes):
            return None
    transient = xwin.get_property("WM_TRANSIENT_FOR", "WINDOW", unpack=int) or ()
    leader = xwin.get_property("WM_CLIENT_LEADER", "WINDOW", unpack=int) or ()
    pid_vals = xwin.get_property("_NET_WM_PID", "CARDINAL", unpack=int) or ()
    machine = xwin.get_property("WM_CLIENT_MACHINE", "STRING", unpack=str) or None
    mask = _resource_id_mask(conn)
    return {
        "transient_for": transient[0] if transient else None,
        "client_leader": leader[0] if leader else None,
        "client_base": (wid & ~mask) if mask is not None else None,
        "pid": pid_vals[0] if pid_vals else None,
        "machine": machine,
    }


def is_tooltip_orphaned(manager, owner):
    """True when the tooltip's owning managed window(s) exist and are all currently hidden."""
    windows_map = getattr(manager, "windows_map", None) or {}
    transient_for = owner.get("transient_for")
    if transient_for is not None:
        target = windows_map.get(transient_for)
        if isinstance(target, QtileWindow):
            return is_window_hidden(manager, target)

    managed = [win for win in windows_map.values() if isinstance(win, QtileWindow)]
    if not managed:
        return False

    client_leader = owner.get("client_leader")
    if client_leader is not None:
        matched = [
            win for win in managed
            if _window_prop_int(win, "WM_CLIENT_LEADER", "WINDOW") == client_leader
        ]
        if matched:
            return all(is_window_hidden(manager, win) for win in matched)

    client_base = owner.get("client_base")
    conn = getattr(getattr(manager, "core", None), "conn", None)
    mask = _resource_id_mask(conn)
    if client_base is not None and mask is not None:
        matched = [
            win for win in managed
            if isinstance(getattr(win, "wid", None), int) and (win.wid & ~mask) == client_base
        ]
        if matched:
            return all(is_window_hidden(manager, win) for win in matched)

    pid = owner.get("pid")
    if pid is not None and pid > 2:
        machine = owner.get("machine")
        matched = []
        for win in managed:
            if _window_prop_int(win, "_NET_WM_PID", "CARDINAL") != pid:
                continue
            if machine:
                win_machine = _window_prop_str(win, "WM_CLIENT_MACHINE", "STRING")
                if win_machine and win_machine != machine:
                    continue
            matched.append(win)
        if matched:
            return all(is_window_hidden(manager, win) for win in matched)

    return False


def unmap_xwindow(conn, wid):
    if conn is None:
        return
    try:
        XWindow(conn, wid).unmap()
    except Exception:
        pass


def sweep_orphaned_tooltips(manager):
    if manager is None:
        return
    state = getattr(manager, "_amos_runtime", None)
    if not state or state.get("reload_active"):
        return
    tooltips = state.get("unmanaged_tooltips")
    if not tooltips:
        return
    conn = getattr(getattr(manager, "core", None), "conn", None)
    if conn is None:
        return
    for wid, owner in list(tooltips.items()):
        if is_tooltip_orphaned(manager, owner):
            unmap_xwindow(conn, wid)
            tooltips.pop(wid, None)


_NON_HUD_OR_WINDOW_TYPES = (
    *_IGNORED_OR_WINDOW_TYPES,
    "_NET_WM_WINDOW_TYPE_TOOLTIP",
    "_NET_WM_WINDOW_TYPE_MENU",
    "_NET_WM_WINDOW_TYPE_POPUP_MENU",
    "_NET_WM_WINDOW_TYPE_DROPDOWN_MENU",
    "_NET_WM_WINDOW_TYPE_COMBO",
    "_NET_WM_WINDOW_TYPE_DND",
    "_NET_WM_WINDOW_TYPE_SPLASH",
)


def is_unmanaged_meeting_hud(conn, wid):
    """True for persistent override-redirect meeting HUDs (screen-share bar / border)."""
    if conn is None:
        return False
    xwin = XWindow(conn, wid)
    classes = _xwin_wm_classes(xwin)
    if not any(cls in runtime.desktop.MEETING_OVERLAY_CLASSES for cls in classes):
        return False
    types = xwin.get_property("_NET_WM_WINDOW_TYPE", "ATOM", unpack=int) or ()
    excluded = {
        atom for name in _NON_HUD_OR_WINDOW_TYPES if (atom := _atom(conn, name)) is not None
    }
    if any(t in excluded for t in types):
        return False
    return True


def raise_unmanaged_meeting_huds(manager, *, flush=False):
    """Keep active override-redirect meeting HUDs above taskbar, desktop windows, and scratchpads."""
    if (
        manager is None
        or getattr(manager, "_amos_switching_group_depth", 0)
        or getattr(manager, "_amos_restacking_depth", 0)
    ):
        return False
    state = getattr(manager, "_amos_runtime", None)
    if not isinstance(state, dict):
        return False
    huds = state.get("unmanaged_meeting_huds")
    if not huds:
        return False
    conn = getattr(getattr(manager, "core", None), "conn", None)
    if conn is None:
        return False
    windows_map = getattr(manager, "windows_map", None) or {}
    raised = False
    stale = []
    for wid in list(huds):
        if wid in windows_map:
            stale.append(wid)
            continue
        try:
            XWindow(conn, wid).configure(stackmode=xcffib.xproto.StackMode.Above)
            raised = True
        except Exception:
            stale.append(wid)
    for wid in stale:
        while wid in huds:
            huds.remove(wid)
    if raised and flush:
        conn_flush = getattr(conn, "flush", None)
        if callable(conn_flush):
            conn_flush()
    return raised


def new_bring_to_front(self):
    result = self._amos_bring_to_front()
    raise_unmanaged_meeting_huds(getattr(self, "qtile", None), flush=True)
    return result


new_bring_to_front._cmd = True


def _stack_window_below_dock_or_parent(self, manager, dock_wid: int) -> bool:
    """Stack `self` above its live transient parent, or directly below the visible taskbar."""
    xwin = getattr(self, "window", None)
    configure = getattr(xwin, "configure", None) if xwin is not None else None
    if not callable(configure):
        return False
    core = getattr(manager, "core", None)
    windows_map = getattr(manager, "windows_map", None) or {}
    parent = None
    stack = None
    root = getattr(core, "_root", None)
    if root is not None and callable(getattr(root, "query_tree", None)):
        try:
            stack = set(root.query_tree())
        except Exception:
            stack = None
    try:
        parent = xwin.get_wm_transient_for()
    except Exception:
        parent = None
    self_wid = getattr(xwin, "wid", getattr(self, "wid", None))
    parent_in_stack = (
        parent
        and parent in windows_map
        and parent != self_wid
        and (stack is None or parent in stack)
    )
    try:
        if parent_in_stack:
            configure(stackmode=xcffib.xproto.StackMode.Above, sibling=parent)
        elif dock_wid > 0 and dock_wid != self_wid:
            configure(stackmode=xcffib.xproto.StackMode.Below, sibling=dock_wid)
        else:
            configure(stackmode=xcffib.xproto.StackMode.Above)
    except Exception:
        return False
    raise_children = getattr(self, "raise_children", None)
    if callable(raise_children):
        try:
            raise_children()
        except Exception:
            pass
    update_lists = getattr(core, "update_client_lists", None)
    if callable(update_lists):
        try:
            update_lists()
        except Exception:
            pass
    return True


def new_change_layer(self, up=True, top_bottom=False):
    manager = getattr(self, "qtile", None)
    group = getattr(self, "group", None)
    screen = getattr(group, "screen", None) if group is not None else None
    dock_win = (
        None
        if (not up or isinstance(self, _X11Static) or getattr(self, "fullscreen", False))
        else runtime.desktop._find_visible_static_dock(manager, screen)
    )
    dock_wid = int(getattr(dock_win, "wid", 0) or 0) if dock_win is not None else 0
    self_wid = getattr(getattr(self, "window", None), "wid", getattr(self, "wid", None))
    is_exempt = runtime.desktop.is_exempt_floating_window(self)
    # Upstream Qtile places Static docks and floats_kept_above windows in the same EWMH layer,
    # so Floating.layout() -> change_layer(up=True) would stack desktop windows (e.g. WeCom /
    # libwemeet.so) ABOVE the Quickshell taskbar and invert raise_window_below_dock() switching.
    # Cap normal non-fullscreen windows strictly below the visible taskbar instead.
    if (
        up
        and dock_wid > 0
        and dock_wid != self_wid
        and not isinstance(self, _X11Static)
        and not getattr(self, "fullscreen", False)
        and not is_exempt
        and not runtime.desktop.is_app_overlay(self)
        and not runtime.desktop.is_meeting_pinned_window(self)
        and _stack_window_below_dock_or_parent(self, manager, dock_wid)
    ):
        raise_unmanaged_meeting_huds(manager, flush=True)
        return None
    try:
        result = self._amos_change_layer(up=up, top_bottom=top_bottom)
    except ValueError:
        result = None
        if up:
            _stack_window_below_dock_or_parent(self, manager, dock_wid)
    if (
        up
        and is_exempt
        and not runtime.desktop.is_non_focusable_exempt_window(self)
        and not getattr(self, "fullscreen", False)
        and dock_wid > 0
        and dock_wid != self_wid
    ):
        xwin = getattr(self, "window", None)
        configure = getattr(xwin, "configure", None) if xwin is not None else None
        if callable(configure):
            try:
                configure(stackmode=xcffib.xproto.StackMode.Above, sibling=dock_wid)
            except Exception:
                pass
    if up:
        raise_unmanaged_meeting_huds(manager, flush=True)
    return result


def seed_unmanaged_tooltips(manager):
    """Passively record already-mapped override-redirect tooltips and meeting HUDs."""
    core = getattr(manager, "core", None)
    if getattr(core, "name", None) != "x11":
        return
    conn = getattr(core, "conn", None)
    root = getattr(core, "_root", None)
    raw = getattr(conn, "conn", None)
    if raw is None or root is None:
        return
    state = runtime.get_state(manager)
    tooltips = state["unmanaged_tooltips"]
    huds = state["unmanaged_meeting_huds"]
    windows_map = getattr(manager, "windows_map", None) or {}
    focus_sink = getattr(core, "_amos_focus_sink", None)
    try:
        children = raw.core.QueryTree(root.wid).reply().children
    except Exception:
        return
    huds.clear()
    for wid in children:
        if wid in windows_map or wid == focus_sink:
            continue
        try:
            attrs = XWindow(conn, wid).get_attributes()
        except Exception:
            continue
        if not attrs or not attrs.override_redirect:
            continue
        if attrs.map_state != xcffib.xproto.MapState.Viewable:
            continue
        if is_unmanaged_meeting_hud(conn, wid):
            huds.append(wid)
            tooltips.pop(wid, None)
            continue
        if wid in tooltips:
            continue
        owner = read_tooltip_owner(conn, wid)
        if owner is not None:
            tooltips[wid] = owner


def handle_map_notify(self, event):
    if not getattr(event, "override_redirect", False):
        return
    wid = event.window
    manager = getattr(self, "qtile", None)
    if manager is None or wid == getattr(self, "_amos_focus_sink", None):
        return
    if wid in (getattr(manager, "windows_map", None) or {}):
        return
    conn = getattr(self, "conn", None)
    if conn is None:
        return
    if is_unmanaged_meeting_hud(conn, wid):
        state = runtime.get_state(manager)
        huds = state["unmanaged_meeting_huds"]
        if wid in huds:
            huds.remove(wid)
        huds.append(wid)
        state["unmanaged_tooltips"].pop(wid, None)
        return
    owner = read_tooltip_owner(conn, wid)
    if owner is None:
        return
    state = runtime.get_state(manager)
    if not state.get("reload_active") and is_tooltip_orphaned(manager, owner):
        unmap_xwindow(conn, wid)
        state["unmanaged_tooltips"].pop(wid, None)
        return
    state["unmanaged_tooltips"][wid] = owner


def _forget_unmanaged_window(manager, wid):
    state = getattr(manager, "_amos_runtime", None) if manager is not None else None
    if isinstance(state, dict):
        tooltips = state.get("unmanaged_tooltips")
        if isinstance(tooltips, dict):
            tooltips.pop(wid, None)
        huds = state.get("unmanaged_meeting_huds")
        if isinstance(huds, list):
            while wid in huds:
                huds.remove(wid)


def new_core_handle_configure_request(self, event):
    """Clamp unmanaged ConfigureRequest width/height to >= 1 to prevent X11 BadValue."""
    cw = xcffib.xproto.ConfigWindow
    args = {}
    if event.value_mask & cw.X:
        args["x"] = max(event.x, 0)
    if event.value_mask & cw.Y:
        args["y"] = max(event.y, 0)
    if event.value_mask & cw.Height:
        args["height"] = max(event.height, 1)
    if event.value_mask & cw.Width:
        args["width"] = max(event.width, 1)
    if event.value_mask & cw.BorderWidth:
        args["borderwidth"] = max(event.border_width, 0)
    w = XWindow(self.conn, event.window)
    w.configure(**args)


def handle_unmap_notify(self, event):
    _forget_unmanaged_window(getattr(self, "qtile", None), event.window)
    return x11_core.Core._amos_handle_unmap_notify(self, event)


def new_hide(self):
    sync_hidden_state(self, True)
    clear_focused_state(self)
    result = self._amos_hide()
    manager = getattr(self, "qtile", None)
    if not getattr(manager, "_amos_switching_group_depth", 0):
        sweep_orphaned_tooltips(manager)
    return result


def new_unhide(self):
    if runtime.desktop.is_suppressed_meeting_popup(self):
        self.hidden = True
        return
    sync_hidden_state(self, False)
    return self._amos_unhide()


def new_raise_children(self, stack=None):
    """Raise transient/modal descendants recursively while avoiding needless QueryTree."""
    self_group = getattr(self, "group", None)
    self_wid = self.window.wid
    windows_map = self.qtile.windows_map
    by_parent = {}
    for k, v in windows_map.items():
        if (
            k == self_wid
            or not isinstance(v, QtileWindow)
            or (self_group is not None and getattr(v, "group", None) is not self_group)
        ):
            continue
        try:
            parent_wid = v.window.get_wm_transient_for()
        except Exception:
            continue
        if parent_wid is not None and parent_wid != k:
            by_parent.setdefault(parent_wid, []).append(k)
    direct_children = by_parent.get(self_wid)
    if not direct_children:
        return

    stack_set = None

    def _ensure_stack():
        nonlocal stack, stack_set
        if stack is None:
            try:
                stack = list(self.qtile.core._root.query_tree())
            except Exception:
                return False
        if stack_set is None:
            stack_set = set(stack)
        return True

    visited = {self_wid}

    def _raise_under(parent_wid):
        children = [k for k in by_parent.get(parent_wid, ()) if k not in visited]
        if not children:
            return parent_wid
        if len(children) > 1:
            if not _ensure_stack():
                return parent_wid
            children = [k for k in children if k in stack_set]
            if not children:
                return parent_wid
            children.sort(key=stack.index)
        sibling = parent_wid
        for child in children:
            if child in visited:
                continue
            visited.add(child)
            try:
                windows_map[child].window.configure(
                    stackmode=xcffib.xproto.StackMode.Above, sibling=sibling
                )
                sibling = child
            except Exception:
                continue
            sibling = _raise_under(child)
        return sibling

    _raise_under(self_wid)


def screen_set_group(self, new_group, save_prev=True, warp=True):
    """Cancel active drag, pre-hide focus-lost scratchpads, batch switch work, and guard hide."""
    manager = getattr(self, "qtile", None)
    if manager is not None:
        _cancel_desktop_moveresize(manager)
    old_group = getattr(self, "group", None)
    if new_group is None or new_group is old_group:
        return Screen._amos_set_group(self, new_group, save_prev=save_prev, warp=warp)
    switching = old_group is not None and getattr(new_group, "screen", None) != self
    if manager is not None:
        manager._amos_switching_group_depth = (
            int(getattr(manager, "_amos_switching_group_depth", 0) or 0) + 1
        )
    try:
        if switching and manager is not None:
            scratchpads.hide_focus_lost_on_group(manager, old_group)
        return Screen._amos_set_group(self, new_group, save_prev=save_prev, warp=warp)
    finally:
        if (
            switching
            and getattr(self, "group", None) is new_group
            and getattr(old_group, "screen", None) is self
        ):
            old_group.hide()
        if manager is not None:
            depth = max(0, int(getattr(manager, "_amos_switching_group_depth", 1) or 1) - 1)
            manager._amos_switching_group_depth = depth
            if depth == 0:
                sweep_orphaned_tooltips(manager)
                runtime.sync_esc_close(manager)
                runtime.desktop.publish_desktop_dock(manager)
                runtime.desktop.raise_static_docks(manager)


class ConditionalBorderColor(str):
    def __new__(cls, default, matches):
        color = super().__new__(cls, default)
        color.default, color.matches = default, matches
        return color

    def get_border_for_window(self, win):
        for rule, value in self.matches:
            if rule.compare(win):
                return value
        return self.default


class ConditionalBorderWidth(int):
    def __new__(cls, default, matches):
        border_width = super().__new__(cls, default)
        border_width.default, border_width.matches = default, matches
        return border_width

    def get_border_for_window(self, win):
        for rule, value in self.matches:
            if rule.compare(win):
                return value
        return self.default


def new_paint_borders(self, color, width):
    if hasattr(width, "get_border_for_window"):
        width = width.get_border_for_window(self)
        self._old_bw = width
    if hasattr(color, "get_border_for_window"):
        color = color.get_border_for_window(self)
    return self._amos_paint_borders(color, width)


def new_place(self, x, y, width, height, borderwidth, bordercolor, above=False,
              margin=None, respect_hints=False):
    if hasattr(borderwidth, "get_border_for_window"):
        old = getattr(self, "_old_bw", borderwidth.default)
        if not isinstance(old, int):
            old = borderwidth.default
        newborder = borderwidth.get_border_for_window(self)
        width += (old - newborder) * 2
        height += (old - newborder) * 2
    else:
        newborder = borderwidth
    self._old_bw = newborder
    if hasattr(bordercolor, "get_border_for_window"):
        bordercolor = bordercolor.get_border_for_window(self)
    width = max(1, width)
    height = max(1, height)
    self._place(x, y, width, height, newborder, bordercolor, above=above,
                margin=margin, respect_hints=respect_hints)


def new_current_group(self):
    return getattr(getattr(self, "current_screen", None), "group", None)


def new_current_window(self):
    group = getattr(getattr(self, "current_screen", None), "group", None)
    return getattr(group, "current_window", None)


def process_screens(self, reloading=False):
    # Qtile can invent a group-less screen while the only output is waking up.
    live = [screen for screen in self.screens if hasattr(screen, "group")]
    if len(live) != len(self.screens):
        self.screens = live
        if hasattr(self, "current_screen") and not hasattr(self.current_screen, "group"):
            del self.current_screen
    return self._process_screens_unpatched(reloading)


def reconcile_floating(window, group, state):
    saved = state["window_visibility"][window.wid]
    screen = group.screen
    hidden = getattr(window, "hidden", saved["hidden"])
    if screen is None:
        if not hidden:
            window.hide()
        state["preserve_floating"].add(window.wid)
        return
    dl = runtime.desktop.get_desktop_layout(window)
    work_tuple = runtime.screen_work_area(screen)
    if dl is not None:
        wa = dl.work_area(ScreenRect(*work_tuple))
        work_tuple = (wa.x, wa.y, wa.width, wa.height)
    if window.fullscreen or window.maximized:
        if window.fullscreen:
            rectangle, previous = runtime.screen_rect(screen), saved["screen"]
            border = group.floating_layout.fullscreen_border_width
        else:
            rectangle, previous = work_tuple, saved["work_area"]
            border = group.floating_layout.max_border_width
        if rectangle == previous and not hidden:
            state["preserve_floating"].add(window.wid)
            return
        x, y, width, height = rectangle
        # Keep the float mode, saved base geometry and stacking unchanged.
        window.x, window.y = x, y
        window.width, window.height = max(1, width - 2 * border), max(1, height - 2 * border)
    elif runtime.screen_rect(screen) == saved["screen"] and not hidden and dl is None:
        state["preserve_floating"].add(window.wid)
        return
    else:
        x, y, width, height = saved["geometry"]
        previous = saved["screen"]
        if previous is not None:
            x += screen.x - previous[0]
            y += screen.y - previous[1]
        if dl is not None:
            wx, wy, ww, wh = work_tuple
            window.x, window.y, window.width, window.height = (
                runtime.desktop.clamp_desktop_window_geometry(
                    x, y, width, height, ScreenRect(wx, wy, ww, wh)
                )
            )
        else:
            window.x = max(screen.dx, min(x, screen.dx + screen.dwidth - width))
            window.y = max(screen.dy, min(y, screen.dy + screen.dheight - height))
    window.float_x = window.x - screen.x
    window.float_y = window.y - screen.y


def on_config_load(self, initial):
    manager = self.qtile
    state = runtime.get_state(manager)
    if initial or not getattr(manager, "_state", None) or "window_snapshot" not in state:
        return x11_core.Core._amos_on_config_load(self, initial)
    # Native X11 re-adds every client with focus and float-rule side effects.
    self.wmname = manager.config.wmname
    self.update_client_lists()
    self.conn.enable_screen_change_notifications()
    self.fire_screen_change(None)
    live_screens = list(getattr(manager, "screens", None) or ())
    if live_screens:
        by_index = {getattr(s, "index", i): s for i, s in enumerate(live_screens)}
        for win in list((getattr(manager, "windows_map", None) or {}).values()):
            if isinstance(win, _X11Static):
                old_scr = getattr(win, "screen", None)
                old_idx = getattr(old_scr, "index", 0)
                win.screen = by_index.get(old_idx, live_screens[0])
    for wid, (window, group_name) in state["window_snapshot"].items():
        if manager.windows_map.get(wid) is not window or not isinstance(window, Window):
            continue
        group = manager.groups_map.get(group_name)
        if group is None:
            group = manager.current_group
        window.group = group
        if window not in group.windows:
            group.windows.append(window)
        if window.floating and not window.fullscreen:
            if window not in group.floating_layout.clients:
                group.floating_layout.add_client(window)
        else:
            group.tiled_windows.add(window)
        if window.floating:
            reconcile_floating(window, group, state)
        elif group.screen is None and not getattr(window, "hidden", False):
            window.hide()
    for group in manager.groups:
        saved = state["group_snapshot"].get(group.name, {"focus_history": [], "clients": {},
                                                        "layout": None, "monadtall": {}})
        group.focus_history = [window for window in saved["focus_history"]
                               if window in group.windows
                               and manager.windows_map.get(window.wid) is window]
        if saved.get("floating_focus") in group.floating_layout.clients:
            group.floating_layout.focused = saved["floating_focus"]
        for layout in group.layouts:
            ordered = [window for window in saved["clients"].get(layout.name, [])
                       if window in group.tiled_windows]
            ordered.extend(window for window in group.windows
                           if window in group.tiled_windows and window not in ordered)
            if hasattr(getattr(layout, "clients", None), "clients"):
                layout.clients.clients = ordered
                focused = saved.get("layout_focus", {}).get(layout.name)
                if focused in ordered:
                    layout.clients.current_client = focused
                elif group.current_window in ordered:
                    layout.clients.current_client = group.current_window
                monad = saved.get("monadtall", {}).get(layout.name)
                if monad is not None and type(layout).__name__ == "MonadTall":
                    layout.ratio, layout.align = monad["ratio"], monad["align"]
                    layout.auto_maximize = monad["auto_maximize"]
                    layout.relative_sizes = list(monad["relative_sizes"])
                    layout.do_normalize = monad["do_normalize"] or len(
                        layout.relative_sizes) != max(0, len(ordered) - 1)
            else:
                for window in ordered:
                    layout.add_client(window)
        if saved["layout"] is not None:
            for index, layout in enumerate(group.layouts):
                if layout.name == saved["layout"]:
                    group.current_layout = index
                    break


def focus_screen(self, index, warp=True):
    state = runtime.get_state(self)
    if "window_snapshot" in state and getattr(self, "_state", None):
        if index < len(self.screens):
            previous = self.current_screen
            self.current_screen = self.screens[index]
            if previous is not self.current_screen:
                hook.fire("current_screen_change")
                hook.fire("setgroup")
        return
    return Qtile._amos_focus_screen(self, index, warp)


def group_add(self, win, force=False):
    if runtime.desktop.is_suppressed_meeting_popup(win):
        hook.fire("group_window_add", self, win)
        if win not in self.windows:
            self.windows.append(win)
        win.group = self
        win.floating = True
        self.floating_layout.add_client(win)
        if not getattr(win, "hidden", False) and callable(getattr(win, "hide", None)):
            win.hide()
        else:
            win.hidden = True
        return
    return _Group._amos_add(self, win, force=force)


def group_focus(self, *args, **kwargs):
    state = runtime.get_state(self.qtile)
    if "window_snapshot" in state and getattr(self.qtile, "_state", None):
        return
    win = args[0] if args else kwargs.get("win")
    if win is not None and _is_non_focusable_window(win):
        current = getattr(self, "current_window", None)
        if current in self.windows and not _is_non_focusable_window(current):
            return
        candidates = [w for w in self.windows if not _is_non_focusable_window(w)]
        fallback = next(
            (w for w in candidates if runtime.desktop.is_app_primary_window(w)),
            candidates[0] if candidates else None,
        )
        if args:
            args = (fallback, *args[1:])
        else:
            kwargs["win"] = fallback
    return _Group._amos_focus(self, *args, **kwargs)


def _reconcile_group_tiled(group) -> bool:
    """Keep tiled_windows, tiled layouts, and floating_layout aligned with group.windows."""
    if group is None:
        return False
    windows = list(getattr(group, "windows", ()) or ())
    valid_tiled = {
        win for win in windows
        if getattr(win, "group", None) is group
        and (not getattr(win, "floating", False) or getattr(win, "fullscreen", False))
    }
    changed = False
    tiled = getattr(group, "tiled_windows", None)
    if isinstance(tiled, set):
        stale = [win for win in tiled if win not in valid_tiled]
        for win in stale:
            tiled.discard(win)
            changed = True
    elif isinstance(tiled, list):
        stale = [win for win in tiled if win not in valid_tiled]
        for win in stale:
            while win in tiled:
                tiled.remove(win)
            changed = True
    fl = getattr(group, "floating_layout", None)
    fl_clients = getattr(fl, "clients", None) if fl is not None else None
    for layout in getattr(group, "layouts", ()) or ():
        if layout is fl:
            continue
        clients = getattr(layout, "clients", None)
        if clients is None or (fl_clients is not None and clients is fl_clients):
            continue
        seen = set()
        stale = []
        for win in list(clients):
            if win not in valid_tiled or id(win) in seen:
                stale.append(win)
            else:
                seen.add(id(win))
        if stale:
            remove_l = getattr(layout, "remove", None)
            if callable(remove_l):
                for win in stale:
                    remove_l(win)
                    changed = True
    if fl is not None and fl_clients is not None:
        remove_fl = getattr(fl, "remove", None)
        if callable(remove_fl):
            fl_seen = set()
            fl_stale = []
            for win in list(fl_clients):
                win_group = getattr(win, "group", None)
                is_dup = id(win) in fl_seen
                is_bad_for_group = win_group is group and (
                    win not in windows
                    or not getattr(win, "floating", False)
                    or (
                        getattr(win, "fullscreen", False)
                        and tiled is not None
                        and win in tiled
                    )
                )
                if is_dup or is_bad_for_group:
                    fl_stale.append((win, is_dup))
                else:
                    fl_seen.add(id(win))
            for win, is_dup in fl_stale:
                prev_focused = getattr(fl, "focused", None)
                remove_fl(win)
                if is_dup and prev_focused is win and win in fl_clients:
                    fl.focused = prev_focused
                changed = True
        add_fl = getattr(fl, "add_client", None)
        if callable(add_fl):
            for win in windows:
                if (
                    getattr(win, "group", None) is group
                    and getattr(win, "floating", False)
                    and not getattr(win, "fullscreen", False)
                    and win not in fl_clients
                ):
                    prev_focused = getattr(fl, "focused", None)
                    add_fl(win)
                    if not (
                        win is getattr(group, "current_window", None)
                        and getattr(group, "screen", None) is not None
                    ):
                        fl.focused = prev_focused
                    changed = True
    return changed


def group_layout_all(self, *args, **kwargs):
    _reconcile_group_tiled(self)
    return _Group._amos_layout_all(self, *args, **kwargs)


def group_remove(self, win, force=False):
    # Suppressed hidden meeting popups (e.g. EmojiFloatWnd) unmap on FocusOut right when
    # rofi, win11-alttab, or Quickshell popups open. Never trigger layout_all(focus=True)
    # on their removal or Qtile will re-stack and steal focus back to the meeting window.
    if runtime.desktop.is_suppressed_meeting_popup(win) and win is not getattr(
        self, "current_window", None
    ):
        hook.fire("group_window_remove", self, win)
        if win in self.windows:
            self.windows.remove(win)
        remove_hist = getattr(self, "_remove_from_focus_history", None)
        if callable(remove_hist):
            remove_hist(win)
        elif hasattr(self, "focus_history") and win in self.focus_history:
            self.focus_history.remove(win)
        win.group = None
        if getattr(win, "floating", False):
            self.floating_layout.remove(win)
        if hasattr(self, "tiled_windows"):
            self.tiled_windows.discard(win)
        _reconcile_group_tiled(self)
        return
    # Reconcile BEFORE native remove so focus_first() cannot pick `win` from a
    # stale tiled layout slot after `win._float_state` was mutated directly.
    _reconcile_group_tiled(self)
    result = _Group._amos_remove(self, win, force=force)
    if _reconcile_group_tiled(self) and getattr(self, "screen", None) is not None:
        layout_all = getattr(self, "layout_all", None)
        if callable(layout_all):
            qtile_mgr = getattr(self, "qtile", None)
            whk = getattr(qtile_mgr, "widget_has_keyboard", None)
            layout_all(focus=not (callable(whk) and whk()))
    return result


def new_floating_get(self):
    return Window._amos_floating.fget(self)


def new_floating_set(self, do_float):
    was_floating = bool(Window._amos_floating.fget(self))
    Window._amos_floating.fset(self, do_float)
    now_floating = bool(Window._amos_floating.fget(self))
    group = getattr(self, "group", None)
    if do_float and not was_floating and now_floating and group is not None:
        # Upstream Window.floating.fset skips mark_floating() when not is_placed()
        # (for example, enable_floating() on a hidden tiling group). Only reconcile
        # when `self` is actually in tiled structures; mid-_Group.add() it is not
        # yet classified and _Group.add() itself calls floating_layout.add_client().
        fl = getattr(group, "floating_layout", None)
        fl_clients = getattr(fl, "clients", None) if fl is not None else None
        in_tiled = self in (getattr(group, "tiled_windows", None) or ()) or any(
            layout is not fl
            and (fl_clients is None or getattr(layout, "clients", None) is not fl_clients)
            and self in (getattr(layout, "clients", None) or ())
            for layout in (getattr(group, "layouts", ()) or ())
        )
        if in_tiled:
            _reconcile_group_tiled(group)


new_floating = property(new_floating_get, new_floating_set)


def new_toggler_show(self):
    if (not self.visible) or (not self.shown):
        win = getattr(self, "window", None)
        if win is not None:
            scratchpads._ensure_top_floating(win)
    return WindowVisibilityToggler._amos_show(self)


def floating_configure(self, window, screen_rect):
    if runtime.desktop.is_suppressed_meeting_popup(window):
        if not getattr(window, "hidden", False) and callable(getattr(window, "hide", None)):
            window.hide()
        else:
            window.hidden = True
        return
    manager = window.qtile
    state = runtime.get_state(manager)
    saved = state.get("window_snapshot", {}).get(window.wid)
    if (saved is not None and saved[0] is window
            and window.wid in state.get("preserve_floating", ())
            and getattr(manager, "_state", None)):
        # Membership was reattached without unmapping; native final layout may observe it.
        return
    dl = runtime.desktop.get_desktop_layout(window)
    if dl is not None:
        screen_rect = dl.work_area(screen_rect)
    dragging = (
        (getattr(manager, "_drag", None) and getattr(manager, "current_window", None) is window)
        or (
            getattr(manager, "_amos_moveresize", None)
            and manager._amos_moveresize.get("window") is window
        )
    )
    no_reposition = any(m.compare(window) for m in getattr(self, "no_reposition_rules", ()))
    if (
        not dragging
        and not getattr(window, "minimized", False)
        and not no_reposition
        and not runtime.desktop.is_exempt_floating_window(window)
    ):
        if getattr(window, "fullscreen", False):
            group = getattr(window, "group", None)
            screen = getattr(group, "screen", None) if group is not None else None
            if (
                screen is not None
                and getattr(screen, "width", 0) > 0
                and getattr(screen, "height", 0) > 0
            ):
                bw = _resolve_border_width(
                    getattr(self, "fullscreen_border_width", 0), window
                )
                window.x = screen.x
                window.y = screen.y
                window.width = max(1, screen.width - 2 * bw)
                window.height = max(1, screen.height - 2 * bw)
                window.float_x = 0
                window.float_y = 0
        elif getattr(window, "maximized", False):
            if screen_rect.width > 0 and screen_rect.height > 0:
                bw = _resolve_border_width(
                    getattr(self, "max_border_width", 0), window
                )
                window.x = screen_rect.x
                window.y = screen_rect.y
                window.width = max(1, screen_rect.width - 2 * bw)
                window.height = max(1, screen_rect.height - 2 * bw)
                group = getattr(window, "group", None)
                screen = getattr(group, "screen", None) if group is not None else None
                window.float_x = screen_rect.x - screen.x if screen is not None else 0
                window.float_y = screen_rect.y - screen.y if screen is not None else 0
        elif (
            dl is not None
            and getattr(window, "float_x", None) is not None
            and getattr(window, "float_y", None) is not None
        ):
            cx, cy, cw, ch = runtime.desktop.clamp_desktop_window_geometry(
                window.x, window.y, window.width, window.height, screen_rect
            )
            window.x, window.y, window.width, window.height = cx, cy, cw, ch
    result = Floating._amos_configure(self, window, screen_rect)
    if (
        no_reposition
        and not dragging
        and not getattr(window, "minimized", False)
        and not getattr(window, "fullscreen", False)
        and runtime.desktop.is_app_overlay(window)
        and screen_rect.width > 0
        and screen_rect.height > 0
    ):
        # Keep bottom-right app overlays (e.g. WeCom meeting reminders) above the bottom dock
        # without re-centering or resizing them.
        wy = int(getattr(window, "y", 0) or 0)
        wh = int(getattr(window, "height", 0) or 0)
        bottom_limit = screen_rect.y + screen_rect.height
        if 0 < wh < screen_rect.height and wy + wh > bottom_limit:
            new_y = max(screen_rect.y, bottom_limit - wh)
            if new_y != wy:
                xwin = getattr(window, "window", None)
                configure = getattr(xwin, "configure", None)
                if callable(configure):
                    try:
                        configure(y=new_y)
                    except Exception:
                        pass
                window.y = new_y
                group = getattr(window, "group", None)
                screen = getattr(group, "screen", None) if group is not None else None
                if screen is not None:
                    window.float_y = new_y - screen.y
                send_notify = getattr(window, "send_configure_notify", None)
                if callable(send_notify):
                    try:
                        send_notify(window.x, new_y, window.width, wh)
                    except Exception:
                        pass
    if (
        getattr(window, "_amos_needs_resize_nudge", False)
        and not dragging
        and not getattr(window, "minimized", False)
        and not no_reposition
        and not runtime.desktop.is_exempt_floating_window(window)
        and (getattr(window, "maximized", False) or getattr(window, "fullscreen", False))
    ):
        nudge_window_geometry(window)
    return result


def restore_state(self, state, restart):
    return scratchpads.restore(self, state, restart)


def reload_config(self):
    """Snapshot before import; evaluate and validate once, then use native rebuilding."""
    state = runtime.get_state(self)
    if state["reload_active"]:
        raise RuntimeError("Qtile config reload already in progress")
    recovery = state.get("reload_failure")
    if recovery is None:
        runtime.capture_reload(self)
    state["migration_snapshot"] = False
    state["reload_active"] = True
    self._state = None
    runtime.cancel_input(self)
    old_settings = vars(self.config).copy()
    original_load = self.config.load
    had_override = "load" in vars(self.config)
    previous_override = vars(self.config).get("load")
    loaded = False
    failed = False

    def load_once():
        nonlocal loaded
        if not loaded:
            try:
                original_load()
                self.config.validate()
            except Exception:
                vars(self.config).clear()
                vars(self.config).update(old_settings)
                self.config.load = load_once
                raise
            loaded = True
        else:
            # Native reload clears hooks between its two config.load calls.
            runtime.install_hooks(self)

    self.config.load = load_once
    try:
        if recovery is None:
            Qtile._amos_reload_config(self)
        else:
            # Rebuild fresh configurable objects, retaining the last coherent window snapshot.
            runtime.reconcile_recovery(self)
            load_once()
            self._finalize_configurables()
            hook.clear()
            self.ungrab_keys()
            self.chord_stack.clear()
            self.core.ungrab_buttons()
            self._mouse_map.clear()
            self.groups_map.clear()
            self.groups.clear()
            self.screens.clear()
            remove_dbus_rules()
            self._state = copy.copy(state["native_snapshot"])
            self._state.scratchpads = copy.deepcopy(state["native_snapshot"].scratchpads)
            runtime.install_hooks(self)
            self.load_config()
    except Exception as error:
        failed = True
        self._state = None
        state["reload_failure"] = str(error)
        state["failure_groups"] = list(self.groups)
        state["failure_restored_groups"] = [group for group in self.groups
                                             if getattr(group, "_amos_restored", False)]
        runtime.install_hooks(self)
        runtime.logger.exception("Qtile config rebuild failed; retry explicit full reload")
        runtime.send_notification("Qtile configuration failed",
                                  str(error) + "; retry explicit full reload")
        raise
    finally:
        if had_override:
            self.config.load = previous_override
        else:
            del self.config.load
        if not loaded:
            runtime.install_hooks(self)
        state["reload_active"] = False
        if not failed:
            state.pop("reload_failure", None)
            runtime.finish_reload(self)


def check_compatible(manager):
    if version("qtile").split(".")[:2] != ["0", "37"]:
        raise RuntimeError(
            "Qtile lifecycle adapter supports 0.37; run offline tests before upgrading")
    if manager.core.name not in ("x11", "fixture"):
        raise RuntimeError("This configuration's reload preservation supports X11 only")


def install(manager):
    check_compatible(manager)
    if not hasattr(Qtile, "_amos_reload_config"):
        Qtile._amos_reload_config = Qtile.reload_config
        Qtile.reload_config = reload_config
    commands = getattr(Qtile, "_commands", {}).copy()
    commands["reload_config"] = Qtile.reload_config
    Qtile._commands = commands
    if not hasattr(ScratchPad, "_amos_restore_state"):
        ScratchPad._amos_restore_state = ScratchPad.restore_state
        ScratchPad.restore_state = restore_state
    if not hasattr(WindowVisibilityToggler, "_amos_show"):
        WindowVisibilityToggler._amos_show = WindowVisibilityToggler.show
    WindowVisibilityToggler.show = new_toggler_show
    if not hasattr(_Group, "_amos_layout_all"):
        _Group._amos_layout_all = _Group.layout_all
    _Group.layout_all = group_layout_all
    if not hasattr(_Group, "_amos_remove"):
        _Group._amos_remove = _Group.remove
    _Group.remove = group_remove
    if manager.core.name == "x11":
        if not hasattr(xcbq.AtomCache, "_amos_get_name"):
            xcbq.AtomCache._amos_get_name = xcbq.AtomCache.get_name
        xcbq.AtomCache.get_name = new_atom_get_name
        if not hasattr(XWindow, "_amos_get_net_wm_state"):
            XWindow._amos_get_net_wm_state = XWindow.get_net_wm_state
        XWindow.get_net_wm_state = new_get_net_wm_state
        if not hasattr(XWindow, "_amos_get_wm_hints"):
            XWindow._amos_get_wm_hints = XWindow.get_wm_hints
        XWindow.get_wm_hints = new_get_wm_hints
        if not hasattr(XWindow, "_amos_get_wm_normal_hints"):
            XWindow._amos_get_wm_normal_hints = XWindow.get_wm_normal_hints
        XWindow.get_wm_normal_hints = new_get_wm_normal_hints
        if not hasattr(Window, "_amos_window_init"):
            Window._amos_window_init = Window.__init__
        Window.__init__ = new_window_init
        if not hasattr(Qtile, "_amos_unmanage"):
            Qtile._amos_unmanage = Qtile.unmanage
        Qtile.unmanage = new_unmanage
        if not hasattr(_Window, "_place"):
            _Window._place = _Window.place
        _Window.place = new_place
        if not hasattr(_Window, "_amos_paint_borders"):
            _Window._amos_paint_borders = _Window.paint_borders
        _Window.paint_borders = new_paint_borders
        if not hasattr(_Window, "_amos_hide"):
            _Window._amos_hide = _Window.hide
        _Window.hide = new_hide
        if not hasattr(_Window, "_amos_unhide"):
            _Window._amos_unhide = _Window.unhide
        _Window.unhide = new_unhide
        if not hasattr(_Window, "_amos_raise_children"):
            _Window._amos_raise_children = _Window.raise_children
        _Window.raise_children = new_raise_children
        if not hasattr(_Window, "_amos_focus"):
            _Window._amos_focus = _Window.focus
        _Window.focus = new_focus
        if not hasattr(_Window, "_amos_kill"):
            _Window._amos_kill = _Window.kill
        _Window.kill = new_kill
        if not hasattr(_Window, "_amos_bring_to_front"):
            _Window._amos_bring_to_front = _Window.bring_to_front
        _Window.bring_to_front = new_bring_to_front
        if not hasattr(_Window, "_amos_change_layer"):
            _Window._amos_change_layer = _Window.change_layer
        _Window.change_layer = new_change_layer
        if not hasattr(_Window, "_amos_can_steal_focus"):
            _Window._amos_can_steal_focus = _Window.can_steal_focus
        _Window.can_steal_focus = new_can_steal_focus
        if not hasattr(_Window, "_amos_urgent"):
            _Window._amos_urgent = _Window.urgent
        _Window.urgent = new_urgent
        if not hasattr(_Window, "_amos_update_hints"):
            _Window._amos_update_hints = _Window.update_hints
        _Window.update_hints = new_update_hints
        if not hasattr(_Window, "_amos_update_state"):
            _Window._amos_update_state = _Window.update_state
        _Window.update_state = new_update_state
        if not hasattr(Window, "_amos_handle_ClientMessage"):
            Window._amos_handle_ClientMessage = Window.handle_ClientMessage
        Window.handle_ClientMessage = new_handle_ClientMessage
        if not hasattr(Window, "_amos_handle_ConfigureRequest"):
            Window._amos_handle_ConfigureRequest = Window.handle_ConfigureRequest
        Window.handle_ConfigureRequest = new_handle_ConfigureRequest
        if not hasattr(Window, "_amos_reconfigure_floating"):
            Window._amos_reconfigure_floating = Window._reconfigure_floating
        Window._reconfigure_floating = new_reconfigure_floating
        if not hasattr(Window, "_amos_floating"):
            Window._amos_floating = Window.floating
        Window.floating = new_floating
        if not hasattr(Window, "_amos_restore_float_state"):
            Window._amos_restore_float_state = Window.restore_float_state
        Window.restore_float_state = new_restore_float_state
        if not hasattr(_X11Static, "_amos_static_grab_click"):
            _X11Static._amos_static_grab_click = _X11Static._grab_click
        _X11Static._grab_click = new_static_grab_click
        if not hasattr(Qtile, "_amos_process_button_motion"):
            Qtile._amos_process_button_motion = Qtile.process_button_motion
        Qtile.process_button_motion = new_process_button_motion
        if not hasattr(Qtile, "_amos_process_button_release"):
            Qtile._amos_process_button_release = Qtile.process_button_release
        Qtile.process_button_release = new_process_button_release
        if not hasattr(Qtile, "_process_screens_unpatched"):
            Qtile._process_screens_unpatched = Qtile._process_screens
        Qtile._process_screens = process_screens
        if not hasattr(Qtile, "_amos_current_group"):
            Qtile._amos_current_group = Qtile.current_group
        Qtile.current_group = property(new_current_group)
        if not hasattr(Qtile, "_amos_current_window"):
            Qtile._amos_current_window = Qtile.current_window
        Qtile.current_window = property(new_current_window)
        if hasattr(x11_core.Core, "_amos_handle_KeyPress"):
            x11_core.Core.handle_KeyPress = x11_core.Core._amos_handle_KeyPress
        x11_core._IGNORED_EVENTS.discard(xcffib.xproto.KeyReleaseEvent)
        x11_core.EVENT_TO_HANDLER[xcffib.xproto.KeyReleaseEvent] = "handle_KeyRelease"
        x11_core.Core.handle_KeyRelease = bindings.handle_key_release
        x11_core._IGNORED_EVENTS.discard(xcffib.xproto.MapNotifyEvent)
        x11_core.EVENT_TO_HANDLER[xcffib.xproto.MapNotifyEvent] = "handle_MapNotify"
        x11_core.Core.handle_MapNotify = handle_map_notify
        if not hasattr(x11_core.Core, "_amos_handle_unmap_notify"):
            x11_core.Core._amos_handle_unmap_notify = x11_core.Core.handle_UnmapNotify
        x11_core.Core.handle_UnmapNotify = handle_unmap_notify
        if not hasattr(x11_core.Core, "_amos_core_handle_configure_request"):
            x11_core.Core._amos_core_handle_configure_request = (
                x11_core.Core.handle_ConfigureRequest
            )
        x11_core.Core.handle_ConfigureRequest = new_core_handle_configure_request
        if not hasattr(x11_core.Core, "_amos_clear_focus"):
            x11_core.Core._amos_clear_focus = x11_core.Core.clear_focus
        x11_core.Core.clear_focus = clear_focus
        if not hasattr(x11_core.Core, "_amos_on_config_load"):
            x11_core.Core._amos_on_config_load = x11_core.Core.on_config_load
        x11_core.Core.on_config_load = on_config_load
        if not hasattr(Qtile, "_amos_focus_screen"):
            Qtile._amos_focus_screen = Qtile.focus_screen
        Qtile.focus_screen = focus_screen
        if not hasattr(_Group, "_amos_add"):
            _Group._amos_add = _Group.add
        _Group.add = group_add
        if not hasattr(_Group, "_amos_focus"):
            _Group._amos_focus = _Group.focus
        _Group.focus = group_focus
        if not hasattr(Screen, "_amos_set_group"):
            Screen._amos_set_group = Screen.set_group
        Screen.set_group = screen_set_group
        if not hasattr(Floating, "_amos_configure"):
            Floating._amos_configure = Floating.configure
        Floating.configure = floating_configure
