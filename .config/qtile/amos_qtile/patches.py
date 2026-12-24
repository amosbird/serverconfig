"""Small Qtile 0.37/X11 adapters, installed explicitly and never chained."""

from importlib.metadata import version
import copy

import xcffib.xproto
from libqtile import hook
from libqtile.backend.base import Internal as QtileInternal, Window as QtileWindow
from libqtile.backend.base.window import FloatStates
from libqtile.backend.x11 import core as x11_core
from libqtile.backend.x11.window import IconicState, NormalState, Static as _X11Static, Window, XWindow, _Window
from libqtile.config import ScreenRect
from libqtile.group import _Group
from libqtile.layout.floating import Floating
from libqtile.core.manager import Qtile
from libqtile.utils import remove_dbus_rules
from libqtile.scratchpad import ScratchPad

from . import bindings, runtime, scratchpads


# Chromium/Ozone only throttles background rendering on _NET_WM_STATE_HIDDEN,
# while FreeRDP suppresses remote frame updates on UnmapNotify + IconicState.
# Keep main browser profiles out so background browser automation stays intact.
HIDDEN_STATE_CLASSES = frozenset({"chatgpt", "webchat", "xfreerdp"})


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
    xwin = getattr(win, "window", None)
    if xwin is None:
        return None
    try:
        values = xwin.get_property(prop, prop_type, unpack=int) or ()
    except Exception:
        return None
    return values[0] if values else None


def _window_prop_str(win, prop, prop_type):
    xwin = getattr(win, "window", None)
    if xwin is None:
        return None
    try:
        value = xwin.get_property(prop, prop_type, unpack=str)
    except Exception:
        return None
    return value or None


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
    now_hint_urgent = bool((getattr(self, "hints", None) or {}).get("urgent", False))
    if was_hint_urgent and not now_hint_urgent and bool(getattr(self, "urgent", False)):
        clear_demands_attention_state(self)
        self.urgent = False
    return result


def new_can_steal_focus_get(self):
    if runtime.desktop.is_app_overlay(self):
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
    """Advertise _NET_WM_MOVERESIZE in _NET_SUPPORTED so Qt/CEF CSD apps use WM resize/move."""
    core = getattr(manager, "core", None)
    conn = getattr(core, "conn", None)
    root = getattr(core, "_root", None)
    atoms = getattr(conn, "atoms", None)
    if root is None or atoms is None:
        return
    try:
        atom = atoms["_NET_WM_MOVERESIZE"]
        current = list(root.get_property("_NET_SUPPORTED", "ATOM", unpack=int) or ())
        if atom not in current:
            current.append(atom)
            root.set_property("_NET_SUPPORTED", current)
            flush = getattr(conn, "flush", None)
            if callable(flush):
                flush()
    except Exception:
        pass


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


def new_reconfigure_floating(
    self, x=None, y=None, w=None, h=None, new_float_state=FloatStates.FLOATING
):
    dl = runtime.desktop.get_desktop_layout(self)
    if dl is not None and new_float_state == FloatStates.MAXIMIZED and h is not None:
        area = _desktop_work_area_for_window(self)
        if area is not None:
            group = getattr(self, "group", None)
            bw = getattr(getattr(group, "floating_layout", None), "max_border_width", 0)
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


def new_handle_ClientMessage(self, event):
    dl = runtime.desktop.get_desktop_layout(self)
    if dl is not None:
        conn = getattr(getattr(getattr(self, "qtile", None), "core", None), "conn", None)
        atoms = getattr(conn, "atoms", None)
        if atoms is not None:
            opcode = event.type
            data32 = event.data.data32
            if atoms["_NET_WM_MOVERESIZE"] == opcode:
                _start_desktop_moveresize(self, data32[0], data32[1], data32[2])
                return
            if atoms["WM_CHANGE_STATE"] == opcode:
                req = data32[0]
                if req == IconicState:
                    runtime.desktop.minimize_desktop_window(self)
                    runtime.desktop.publish_desktop_dock(self.qtile)
                    return
                if req == NormalState:
                    if getattr(self, "minimized", False):
                        runtime.desktop.restore_desktop_window(self)
                        if self.group is not None:
                            self.group.focus(self, False)
                        if getattr(self, "floating", False):
                            self.bring_to_front()
                        runtime.desktop.raise_static_docks(self.qtile)
                        runtime.desktop.publish_desktop_dock(self.qtile)
                    return
            if atoms["_NET_WM_STATE"] == opcode:
                result = self._amos_handle_ClientMessage(event)
                self.update_state()
                runtime.desktop.publish_desktop_dock(self.qtile)
                return result
    return self._amos_handle_ClientMessage(event)


def new_handle_ConfigureRequest(self, event):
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
    width = event.width if event.value_mask & cw.Width else self.width
    height = event.height if event.value_mask & cw.Height else self.height
    x = event.x if event.value_mask & cw.X else self.x
    y = event.y if event.value_mask & cw.Y else self.y

    area = _desktop_work_area_for_window(self)
    if area is not None:
        if getattr(self, "maximized", False):
            # Client resized itself smaller than the work area -> cleanly exit maximized state.
            if width < area.width - 16 or height < area.height - 16:
                self._float_state = FloatStates.FLOATING
                runtime.desktop.sync_ewmh_maximized_state(self, False)
                x, y, width, height = runtime.desktop.clamp_desktop_window_geometry(
                    x, y, width, height, area
                )
            else:
                x, y = area.x, area.y
                width = min(width, area.width)
                height = min(height, area.height)
        elif (
            y < area.y
            or y + height > area.y + area.height
            or (width >= area.width - 4 and height >= area.height - 4)
        ):
            x, y, width, height = runtime.desktop.clamp_desktop_window_geometry(
                x, y, width, height, area
            )

    if self.group and self.group.screen:
        self.place(x, y, width, height, self.borderwidth, self.bordercolor)
    if getattr(self, "_float_state", None) == FloatStates.FLOATING:
        self.base_x, self.base_y, self.base_width, self.base_height = x, y, width, height
        self.saved_float_state = FloatStates.FLOATING
    self.update_state()
    return False


def new_focus(self, warp=True):
    if runtime.desktop.is_app_overlay(self):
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
        self.bring_to_front()
        runtime.desktop.raise_static_docks(manager)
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


def read_tooltip_owner(conn, wid):
    """Inspect an override-redirect X11 window; return owner metadata only for tooltips."""
    tooltip_atom = _atom(conn, "_NET_WM_WINDOW_TYPE_TOOLTIP")
    if tooltip_atom is None:
        return None
    xwin = XWindow(conn, wid)
    types = xwin.get_property("_NET_WM_WINDOW_TYPE", "ATOM", unpack=int) or ()
    if tooltip_atom not in types:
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


def seed_unmanaged_tooltips(manager):
    """Passively record already-mapped override-redirect tooltips without hiding anything."""
    core = getattr(manager, "core", None)
    if getattr(core, "name", None) != "x11":
        return
    conn = getattr(core, "conn", None)
    root = getattr(core, "_root", None)
    raw = getattr(conn, "conn", None)
    if raw is None or root is None:
        return
    tooltips = runtime.get_state(manager)["unmanaged_tooltips"]
    windows_map = getattr(manager, "windows_map", None) or {}
    focus_sink = getattr(core, "_amos_focus_sink", None)
    try:
        children = raw.core.QueryTree(root.wid).reply().children
    except Exception:
        return
    for wid in children:
        if wid in tooltips or wid in windows_map or wid == focus_sink:
            continue
        try:
            attrs = XWindow(conn, wid).get_attributes()
        except Exception:
            continue
        if not attrs or not attrs.override_redirect:
            continue
        if attrs.map_state != xcffib.xproto.MapState.Viewable:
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
    owner = read_tooltip_owner(conn, wid)
    if owner is None:
        return
    state = runtime.get_state(manager)
    if not state.get("reload_active") and is_tooltip_orphaned(manager, owner):
        unmap_xwindow(conn, wid)
        state["unmanaged_tooltips"].pop(wid, None)
        return
    state["unmanaged_tooltips"][wid] = owner


def handle_unmap_notify(self, event):
    manager = getattr(self, "qtile", None)
    state = getattr(manager, "_amos_runtime", None) if manager is not None else None
    if isinstance(state, dict):
        tooltips = state.get("unmanaged_tooltips")
        if isinstance(tooltips, dict):
            tooltips.pop(event.window, None)
    return x11_core.Core._amos_handle_unmap_notify(self, event)


def new_hide(self):
    sync_hidden_state(self, True)
    clear_focused_state(self)
    result = self._amos_hide()
    sweep_orphaned_tooltips(getattr(self, "qtile", None))
    return result


def new_unhide(self):
    sync_hidden_state(self, False)
    return self._amos_unhide()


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


def center_tray(win):
    if getattr(win, "name", None) != "quickshell-tray":
        return
    screen = (win.group.screen if win.group else None) or win.qtile.current_screen
    if screen is None:
        return
    x = int(screen.x + (screen.width - win.width) / 2)
    y = int(screen.y + (screen.height - win.height) / 2)
    if (win.x, win.y) != (x, y):
        win._place(x, y, win.width, win.height, win.borderwidth, win.bordercolor, above=True)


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
    self._place(x, y, width, height, newborder, bordercolor, above=above,
                margin=margin, respect_hints=respect_hints)
    center_tray(self)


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


def group_focus(self, *args, **kwargs):
    state = runtime.get_state(self.qtile)
    if "window_snapshot" in state and getattr(self.qtile, "_state", None):
        return
    win = args[0] if args else kwargs.get("win")
    if win is not None and runtime.desktop.is_app_overlay(win):
        current = getattr(self, "current_window", None)
        if current in self.windows and not runtime.desktop.is_app_overlay(current):
            return
        candidates = [w for w in self.windows if not runtime.desktop.is_app_overlay(w)]
        fallback = next(
            (w for w in candidates if runtime.desktop.is_app_primary_window(w)),
            candidates[0] if candidates else None,
        )
        if args:
            args = (fallback, *args[1:])
        else:
            kwargs["win"] = fallback
    return _Group._amos_focus(self, *args, **kwargs)


def floating_configure(self, window, screen_rect):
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
        if (
            not dragging
            and not getattr(window, "maximized", False)
            and not getattr(window, "fullscreen", False)
            and not getattr(window, "minimized", False)
            and not any(m.compare(window) for m in getattr(self, "no_reposition_rules", ()))
            and getattr(window, "float_x", None) is not None
            and getattr(window, "float_y", None) is not None
        ):
            cx, cy, cw, ch = runtime.desktop.clamp_desktop_window_geometry(
                window.x, window.y, window.width, window.height, screen_rect
            )
            window.x, window.y, window.width, window.height = cx, cy, cw, ch
    return Floating._amos_configure(self, window, screen_rect)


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
    if manager.core.name == "x11":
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
        if not hasattr(_Window, "_amos_focus"):
            _Window._amos_focus = _Window.focus
        _Window.focus = new_focus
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
        x11_core._IGNORED_EVENTS.discard(xcffib.xproto.KeyReleaseEvent)
        x11_core.EVENT_TO_HANDLER[xcffib.xproto.KeyReleaseEvent] = "handle_KeyRelease"
        x11_core.Core.handle_KeyRelease = bindings.handle_key_release
        x11_core._IGNORED_EVENTS.discard(xcffib.xproto.MapNotifyEvent)
        x11_core.EVENT_TO_HANDLER[xcffib.xproto.MapNotifyEvent] = "handle_MapNotify"
        x11_core.Core.handle_MapNotify = handle_map_notify
        if not hasattr(x11_core.Core, "_amos_handle_unmap_notify"):
            x11_core.Core._amos_handle_unmap_notify = x11_core.Core.handle_UnmapNotify
        x11_core.Core.handle_UnmapNotify = handle_unmap_notify
        if not hasattr(x11_core.Core, "_amos_clear_focus"):
            x11_core.Core._amos_clear_focus = x11_core.Core.clear_focus
        x11_core.Core.clear_focus = clear_focus
        if not hasattr(x11_core.Core, "_amos_on_config_load"):
            x11_core.Core._amos_on_config_load = x11_core.Core.on_config_load
            x11_core.Core.on_config_load = on_config_load
        if not hasattr(Qtile, "_amos_focus_screen"):
            Qtile._amos_focus_screen = Qtile.focus_screen
            Qtile.focus_screen = focus_screen
        if not hasattr(_Group, "_amos_focus"):
            _Group._amos_focus = _Group.focus
            _Group.focus = group_focus
        if not hasattr(Floating, "_amos_configure"):
            Floating._amos_configure = Floating.configure
            Floating.configure = floating_configure
