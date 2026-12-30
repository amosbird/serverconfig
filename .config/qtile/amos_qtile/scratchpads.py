"""Scratchpad actions and passive same-process restoration."""

from threading import Lock

from libqtile import hook, qtile
from libqtile.backend.base import Window as QtileWindow
from libqtile.backend.base.window import FloatStates
from libqtile.config import Match
from libqtile.lazy import lazy
from libqtile.log_utils import logger
from libqtile.scratchpad import DropDownToggler

from . import runtime


class Shell:
    def __init__(self, window):
        self.scratchpad_name = "scratchpad"
        self.window = window

    def visible(self):
        return (self.window.group is not None
                and self.window.group.name != self.scratchpad_name
                and self.window.group is self.window.qtile.current_group
                and self.window.has_focus)

    def show_left(self):
        self.show_float(0, 0)

    def show_right(self):
        screen = self.window.qtile.current_screen
        if screen is not None and self.window.qtile.screens:
            self.show_float(int(screen.width / 2), 0)

    def toggle_left(self):
        if self.visible() and self.window.float_x == 0:
            self.hide()
        else:
            self.show_left()

    def toggle_right(self):
        screen = self.window.qtile.current_screen
        if screen is None or not self.window.qtile.screens:
            return
        if self.visible() and self.window.float_x == int(screen.width / 2):
            self.hide()
        else:
            self.show_right()

    def show_float(self, x, y):
        win = self.window
        screen = win.qtile.current_screen
        if screen is None or not win.qtile.screens:
            return
        win.togroup(win.qtile.current_group.name)
        win.opacity = 0.95
        win.enable_floating()
        win.place(int(screen.x + x), int(screen.y + y), int(screen.width / 2),
                  int(screen.height), win.qtile.current_group.floating_layout.border_width,
                  win.qtile.current_group.floating_layout.border_focus, above=True)
        win.bring_to_front()
        win.focus()

    def show_tiled(self):
        win = self.window
        win.qtile.groups_map["h"].toscreen()
        win.togroup("h")
        win.disable_floating()
        win.opacity = 1
        win.focus()

    def hide(self):
        self.window.togroup(self.scratchpad_name)


class ShellHolder:
    def __init__(self):
        self.shell = None
        self._spawned = None
        self.spawn_lock = Lock()

    def _show(self, mode):
        if mode == 2:
            self.shell.show_left()
        elif mode == 1:
            self.shell.show_right()
        else:
            self.shell.show_tiled()

    def _spawn(self, mode):
        with self.spawn_lock:
            if self.shell is not None or self._spawned is not None:
                return
            pid = qtile.spawn([
                "kitty", "-T", "urxvt_scratchpad", "-c",
                "/home/amos/.config/kitty/kitty-mux.conf", "--listen-on",
                "unix:/tmp/kitty-mux-socket",
            ], shell=True)
            self._spawned = (Match(net_wm_pid=pid), mode)
            if pid <= 0:
                self._spawned = None
                raise RuntimeError("Scratchpad shell launcher failed")

    def register(self, window):
        if self.shell is not None or window.name != "urxvt_scratchpad":
            return False
        if self._spawned is not None and not self._spawned[0].compare(window):
            return False
        mode = self._spawned[1] if self._spawned is not None else None
        self.shell = Shell(window)
        self._spawned = None
        if mode is not None:
            self._show(mode)
        return True

    def recover(self, windows):
        windows = list(windows)
        if self.shell is not None and self.shell.window in windows:
            return
        self.shell = None
        found = [window for window in windows
                 if isinstance(window, QtileWindow) and window.name == "urxvt_scratchpad"]
        if not found or self._spawned is not None:
            return
        self.shell = Shell(next((window for window in found if window.has_focus), found[0]))
        if len(found) > 1:
            logger.warning("Multiple scratchpad shells; preserving all %d windows", len(found))

    def on_client_killed(self, client):
        if self.shell is not None and self.shell.window is client:
            self.shell = None
            self._spawned = None

    def toggle_left(self):
        if self.shell:
            self.shell.toggle_left()
        else:
            self._spawn(2)

    def toggle_right(self):
        if self.shell:
            self.shell.toggle_right()
        else:
            self._spawn(1)

    def show_shell(self):
        if self.shell:
            self.shell.show_tiled()
        else:
            self._spawn(0)


def shell_holder(manager):
    state = runtime.get_state(manager)
    if state["shell"] is None:
        state["shell"] = ShellHolder()
    holder = state["shell"]
    if holder.shell is not None and not window_alive(manager, holder.shell.window):
        holder.shell = None
    return holder


def upgrade_shell(manager):
    state = runtime.get_state(manager)
    old = state["shell"]
    if old is None:
        return
    holder = ShellHolder()
    holder._spawned = old._spawned
    if old.shell is not None and window_alive(manager, old.shell.window):
        holder.shell = Shell(old.shell.window)
    state["shell"] = holder


def require_controls(manager):
    if runtime.get_state(manager).get("reload_failure"):
        raise RuntimeError("Scratchpad controls paused until explicit full reload recovery")


@lazy.function
def toggle_shell_left(manager):
    require_controls(manager)
    shell_holder(manager).toggle_left()


@lazy.function
def toggle_shell_right(manager):
    require_controls(manager)
    shell_holder(manager).toggle_right()


@lazy.function
def show_shell(manager):
    require_controls(manager)
    shell_holder(manager).show_shell()


def window_alive(manager, window):
    return window is not None and manager.windows_map.get(window.wid) is window


def _pid_alive(pid):
    if not isinstance(pid, int) or pid <= 0:
        return False
    try:
        with open(f"/proc/{pid}/stat", encoding="utf-8") as fh:
            data = fh.read()
    except OSError:
        return False
    rparen = data.rfind(")")
    if rparen == -1:
        return False
    rest = data[rparen + 1:].lstrip()
    return bool(rest) and rest[0] not in ("Z", "X", "x")


def consume_pending(scratchpad, name):
    removed = scratchpad._spawned.pop(name, None)
    manager = getattr(scratchpad, "qtile", None)
    if manager is not None:
        runtime.get_state(manager)["pending_spawn_pids"].pop(name, None)
    callbacks = hook.subscriptions.get("qtile", {}).get("client_new", [])
    if removed is not None and not scratchpad._spawned and scratchpad.on_client_new in callbacks:
        hook.unsubscribe.client_new(scratchpad.on_client_new)


def drop_dropdown(scratchpad, name):
    dropdown = scratchpad.dropdowns.pop(name, None)
    if dropdown is not None:
        dropdown.unsubscribe()
    consume_pending(scratchpad, name)


def _cleanup_hooks(scratchpad):
    hook.subscribe.client_killed(scratchpad.on_client_killed)
    hook.subscribe.float_change(scratchpad.on_float_change)


def bound_name(scratchpad, window):
    return next((name for name, dropdown in scratchpad.dropdowns.items()
                 if dropdown.window is window), None)


def _set_skip_taskbar(window):
    manager = getattr(window, "qtile", None)
    core = getattr(manager, "core", None)
    if getattr(core, "name", None) == "x11":
        xwin = getattr(window, "window", None)
        conn = getattr(core, "conn", None)
        atoms = getattr(conn, "atoms", None)
        if xwin is None or atoms is None:
            return
        try:
            skip_taskbar = atoms["_NET_WM_STATE_SKIP_TASKBAR"]
            net_wm_state = list(xwin.get_property("_NET_WM_STATE", "ATOM", unpack=int) or ())
            if skip_taskbar not in net_wm_state:
                net_wm_state.append(skip_taskbar)
                xwin.set_property("_NET_WM_STATE", net_wm_state)
        except Exception:
            pass
    else:
        try:
            window.skip_taskbar = True
        except Exception:
            pass


def _ensure_top_floating(window, *, relayout=True):
    """Promote `window` to FloatStates.TOP while keeping group tiled/floating sets consistent."""
    group = getattr(window, "group", None)
    was_floating = getattr(window, "floating", False)
    window._float_state = FloatStates.TOP
    if group is None:
        return
    tiled = getattr(group, "tiled_windows", None)
    in_tiled = tiled is not None and window in tiled
    fl = getattr(group, "floating_layout", None)
    fl_clients = getattr(fl, "clients", None) if fl is not None else None
    in_layout = any(
        layout is not fl
        and (fl_clients is None or getattr(layout, "clients", None) is not fl_clients)
        and window in (getattr(layout, "clients", None) or ())
        for layout in (getattr(group, "layouts", ()) or ())
    )
    if was_floating and not in_tiled and not in_layout:
        return
    mark_floating = getattr(group, "mark_floating", None)
    if relayout and callable(mark_floating) and in_tiled and (
        fl_clients is None or window not in fl_clients
    ):
        mark_floating(window, True)
        return
    if isinstance(tiled, set):
        tiled.discard(window)
    elif isinstance(tiled, list):
        while window in tiled:
            tiled.remove(window)
    for layout in getattr(group, "layouts", ()) or ():
        if layout is fl:
            continue
        clients = getattr(layout, "clients", None)
        if fl_clients is not None and clients is fl_clients:
            continue
        if clients is not None and window in clients:
            remove_l = getattr(layout, "remove", None)
            if callable(remove_l):
                while window in clients:
                    remove_l(window)
                if window is getattr(group, "current_window", None):
                    blur = getattr(layout, "blur", None)
                    if callable(blur):
                        blur()
    if fl is not None and (fl_clients is None or window not in fl_clients):
        add_fl = getattr(fl, "add_client", None)
        if callable(add_fl):
            prev_focused = getattr(fl, "focused", None)
            add_fl(window)
            if (
                window is getattr(group, "current_window", None)
                and getattr(group, "screen", None) is not None
            ):
                focus_fl = getattr(fl, "focus", None)
                if callable(focus_fl):
                    focus_fl(window)
            else:
                fl.focused = prev_focused
    if relayout and getattr(group, "screen", None) is not None:
        layout_all = getattr(group, "layout_all", None)
        if callable(layout_all):
            layout_all()


class RestoredDropDownToggler(DropDownToggler):
    _FOCUS_EVENTS = ("client_focus", "setgroup", "focus_change", "current_screen_change")

    def show(self):
        if (not self.visible) or (not self.shown):
            _ensure_top_floating(self.window)
        return super().show()

    def subscribe(self):
        if not self._hooked:
            for event in self._FOCUS_EVENTS:
                getattr(hook.subscribe, event)(self.on_focus_change)
            self._hooked = True

    def unsubscribe(self):
        if self._hooked:
            subs = hook.subscriptions.get("qtile", {})
            for event in self._FOCUS_EVENTS:
                if self.on_focus_change in subs.get(event, []):
                    getattr(hook.unsubscribe, event)(self.on_focus_change)
            self._hooked = False

    def hide(self):
        in_other_group = (
            self.window.group is not None
            and self.window.group.name != self.scratchpad_name
        )
        if self.visible or self.shown or in_other_group:
            self.unsubscribe()
            if (self.visible or self.shown) and getattr(self.window, "floating", False):
                win = self.window
                screen = win.group.screen if win.group else None
                if screen is not None:
                    self.geometry = (
                        (win.x - screen.dx) / screen.dwidth,
                        (win.y - screen.dy) / screen.dheight,
                        (win.width + 2 * self.border_width) / screen.dwidth,
                        (win.height + 2 * self.border_width) / screen.dheight,
                    )
            _ensure_top_floating(self.window, relayout=False)
            self.window.togroup(self.scratchpad_name)
            self.shown = False

    def on_focus_change(self, *args, **kwargs):
        manager = self.window.qtile
        if runtime.get_state(manager)["reload_active"] or getattr(manager, "_state", None):
            return
        if self.shown and self.on_focus_lost_hide:
            current_group = manager.current_group
            if (
                self.window.group is not current_group
                or self.window is not current_group.current_window
                or not self.window.has_focus
            ):
                self.hide()


def attach_existing(scratchpad, name, window, previous=None):
    """Bind without window effects; the constructor is only for newly launched clients."""
    if not window_alive(scratchpad.qtile, window):
        raise ValueError("scratchpad window identity changed")
    if previous is not None and previous.window is not window:
        raise ValueError("scratchpad toggler belongs to another window object")
    owner = bound_name(scratchpad, window)
    if owner is not None:
        if owner != name:
            raise ValueError(f"Window {window.wid} is already bound to scratchpad {owner}")
        consume_pending(scratchpad, name)
        return scratchpad.dropdowns[name]
    current = scratchpad.dropdowns.get(name)
    if current is not None and window_alive(scratchpad.qtile, current.window):
        raise ValueError(f"Scratchpad {name} is already bound to another window")
    config = scratchpad._dropdownconfig[name]
    dropdown = object.__new__(RestoredDropDownToggler)
    dropdown.name = name
    dropdown.x, dropdown.y = config.x, config.y
    dropdown.width, dropdown.height = config.width, config.height
    dropdown.geometry = (config.x, config.y, config.width, config.height)
    dropdown.border_width = window.qtile.config.floating_layout.border_width
    dropdown.scratchpad_name, dropdown.window = scratchpad.name, window
    dropdown.on_focus_lost_hide = config.on_focus_lost_hide
    dropdown.warp_pointer = config.warp_pointer
    dropdown.shown = window.group is not None and window.group.name != scratchpad.name
    dropdown._hooked = False
    if previous is not None:
        dropdown.geometry = previous.geometry
        dropdown.border_width = previous.border_width
        dropdown.shown = previous.shown
        dropdown.on_focus_lost_hide = previous.on_focus_lost_hide
        dropdown.warp_pointer = previous.warp_pointer
    scratchpad.dropdowns[name] = dropdown
    consume_pending(scratchpad, name)
    _cleanup_hooks(scratchpad)
    if not runtime.get_state(scratchpad.qtile)["reload_snapshot"]:
        arm_dropdown(dropdown)
    return dropdown


def arm_dropdown(dropdown):
    if dropdown.shown and dropdown.on_focus_lost_hide:
        dropdown.subscribe()


def matches(manager, name, window):
    scratchpad = manager.groups_map.get("scratchpad")
    config = scratchpad._dropdownconfig.get(name) if scratchpad is not None else None
    return config is not None and config.match is not None and config.match.compare(window)


def route_background_window(manager, window):
    """Route unsolicited background scratchpad windows into scratchpad before manage() maps them."""
    if not isinstance(window, QtileWindow):
        return False
    if runtime.get_state(manager).get("initializing"):
        return False
    groups_map = getattr(manager, "groups_map", None)
    if not isinstance(groups_map, dict):
        return False
    scratchpad = groups_map.get("scratchpad")
    if scratchpad is None:
        return False
    if getattr(window, "group", None) is not None:
        return False
    for name, config in scratchpad._dropdownconfig.items():
        if name == "bookmarks" or name in scratchpad._spawned:
            continue
        if config.match is None or not config.match.compare(window):
            continue
        old = scratchpad.dropdowns.get(name)
        if old is not None and window_alive(manager, old.window):
            return False
        _set_skip_taskbar(window)
        window.opacity = config.opacity
        _ensure_top_floating(window)
        window.togroup(scratchpad.name)
        return True
    return False


def hide_focus_lost_on_group(manager, group):
    """Hide on_focus_lost_hide dropdowns on `group` before Screen.set_group switches away."""
    if manager is None or group is None:
        return
    if runtime.get_state(manager).get("reload_active") or getattr(manager, "_state", None):
        return
    groups_map = getattr(manager, "groups_map", None)
    scratchpad = groups_map.get("scratchpad") if isinstance(groups_map, dict) else None
    if scratchpad is None:
        return
    for dropdown in list(getattr(scratchpad, "dropdowns", {}).values()):
        if not getattr(dropdown, "on_focus_lost_hide", False):
            continue
        win = getattr(dropdown, "window", None)
        if win is not None and getattr(win, "group", None) is group:
            dropdown.hide()


def register_window(manager, window, hide=True):
    if not isinstance(window, QtileWindow):
        return
    scratchpad = manager.groups_map["scratchpad"]
    for name, dropdown in list(scratchpad.dropdowns.items()):
        if dropdown.window is window:
            consume_pending(scratchpad, name)
            if type(dropdown) is not RestoredDropDownToggler:
                dropdown.unsubscribe()
                scratchpad.dropdowns.pop(name, None)
                attach_existing(scratchpad, name, window, previous=dropdown)
            return
    for name, config in scratchpad._dropdownconfig.items():
        if config.match is None or not config.match.compare(window):
            continue
        old = scratchpad.dropdowns.get(name)
        if old is not None:
            if window_alive(manager, old.window):
                logger.warning("Scratchpad %s already bound; leaving window %s alone",
                               name, window.wid)
                continue
            drop_dropdown(scratchpad, name)
        consume_pending(scratchpad, name)
        _set_skip_taskbar(window)
        window.opacity = config.opacity
        _ensure_top_floating(window, relayout=not hide)
        if hide:
            if getattr(window, "group", None) is not scratchpad:
                window.togroup(scratchpad.name)
            elif not getattr(window, "hidden", False):
                window.hide()
            dropdown = attach_existing(scratchpad, name, window)
            dropdown.shown = False
            return
        dropdown = attach_existing(scratchpad, name, window)
        dropdown.shown = False
        dropdown.show()
        return


def recover_windows(manager):
    """Cold discovery is passive too: binding is not a request to show or hide."""
    shell_holder(manager).recover(manager.windows_map.values())
    scratchpad = manager.groups_map["scratchpad"]
    for name, config in scratchpad._dropdownconfig.items():
        if name in scratchpad.dropdowns or name in scratchpad._spawned or config.match is None:
            continue
        found = [window for window in manager.windows_map.values()
                 if isinstance(window, QtileWindow) and config.match.compare(window)
                 and bound_name(scratchpad, window) is None]
        if len(found) == 1:
            attach_existing(scratchpad, name, found[0])
        elif len(found) > 1:
            logger.warning("Ambiguous scratchpad %s: %d windows; no automatic adoption",
                           name, len(found))


exclusive_scratchpads = ("chatgpt", "webchat", "tdesktop")
foreground_spawn_scratchpads = ("phone",)


def hide_exclusive(scratchpad, name):
    if name in exclusive_scratchpads:
        for other in exclusive_scratchpads:
            if other != name and other in scratchpad.dropdowns:
                scratchpad.dropdowns[other].hide()


def adopt_window(manager, name):
    scratchpad = manager.groups_map["scratchpad"]
    candidates = [window for window in manager.windows_map.values()
                  if isinstance(window, QtileWindow) and matches(manager, name, window)]
    found = [window for window in candidates if bound_name(scratchpad, window) in (None, name)]
    if candidates and not found:
        raise ValueError(f"Matching window for {name} already belongs to another scratchpad")
    if len(found) > 1:
        raise ValueError(f"Ambiguous scratchpad {name}: select or close a duplicate explicitly")
    if not found:
        return False
    attach_existing(scratchpad, name, found[0])
    return True


def _toggle_foreground_dropdown(manager, scratchpad, name):
    """Spawn a foreground dropdown, clearing stale pending state if the prior launcher exited."""
    pending_pids = runtime.get_state(manager)["pending_spawn_pids"]
    if name in scratchpad._spawned:
        if _pid_alive(pending_pids.get(name)):
            return
        consume_pending(scratchpad, name)
    hide_exclusive(scratchpad, name)
    orig_spawn = manager.spawn
    spawned_pid = None

    def record_spawn(*args, **kwargs):
        nonlocal spawned_pid
        spawned_pid = orig_spawn(*args, **kwargs)
        return spawned_pid

    manager.spawn = record_spawn
    try:
        scratchpad.dropdown_toggle(name)
    finally:
        manager.spawn = orig_spawn
    if name in scratchpad._spawned and isinstance(spawned_pid, int) and spawned_pid > 0:
        pending_pids[name] = spawned_pid


def toggle_scratchpad(name):
    @lazy.function
    def toggle(manager):
        require_controls(manager)
        scratchpad = manager.groups_map["scratchpad"]
        if name in scratchpad.dropdowns and not window_alive(
                manager, scratchpad.dropdowns[name].window):
            drop_dropdown(scratchpad, name)
        if name not in scratchpad.dropdowns:
            if not adopt_window(manager, name):
                if name in foreground_spawn_scratchpads:
                    _toggle_foreground_dropdown(manager, scratchpad, name)
                    return
                hide_exclusive(scratchpad, name)
                scratchpad.dropdown_toggle(name)
                return
        dropdown = scratchpad.dropdowns[name]
        if dropdown.window.has_focus:
            dropdown.hide()
            return
        hide_exclusive(scratchpad, name)
        current_group = manager.current_group
        was_floating = getattr(dropdown.window, "floating", False)
        was_visible_here = (
            dropdown.window.group is current_group and dropdown.shown and was_floating
        )
        _ensure_top_floating(dropdown.window, relayout=False)
        dropdown.window.togroup(current_group.name)
        if not was_visible_here:
            # Ensure show() never short-circuits after togroup() flips .visible to True.
            dropdown.shown = False
        dropdown.show()
        if dropdown.on_focus_lost_hide:
            dropdown.subscribe()
        if manager.current_group is not current_group:
            current_group.toscreen()
        dropdown.window.bring_to_front()
        dropdown.window.focus(warp=True)
    return toggle()


def show_scratchpad(manager, name):
    require_controls(manager)
    scratchpad = manager.groups_map["scratchpad"]
    if name in scratchpad.dropdowns:
        hide_exclusive(scratchpad, name)
        dropdown = scratchpad.dropdowns[name]
        dropdown.show()
        dropdown.window.bring_to_front()
        dropdown.window.focus(warp=True)


def snapshot(manager):
    result = {}
    for group in manager.groups:
        if not hasattr(group, "dropdowns"):
            continue
        result[group.name] = {
            "dropdowns": dict(group.dropdowns),
            "spawned": dict(group._spawned),
            "to_hide": list(group._to_hide),
        }
    return result


def restore(scratchpad, state, restart):
    from libqtile.scratchpad import ScratchPad

    if restart:
        return ScratchPad._amos_restore_state(scratchpad, state, restart)
    saved = runtime.get_state(scratchpad.qtile)["reload_snapshot"]
    saved = saved.get(scratchpad.name) if saved is not None else None
    if saved is None:
        # Also protect the first migration from an old config's native reload path.
        for name, wid, _visible in state:
            window = scratchpad.qtile.windows_map.get(wid)
            if name in scratchpad._dropdownconfig and isinstance(window, QtileWindow):
                attach_existing(scratchpad, name, window)
        return []
    for name, previous in saved["dropdowns"].items():
        if name not in scratchpad._dropdownconfig:
            logger.warning("Removed scratchpad %s: leaving its existing window untouched", name)
            continue
        if window_alive(scratchpad.qtile, previous.window):
            attach_existing(scratchpad, name, previous.window, previous)
    for name, match in saved["spawned"].items():
        if name not in scratchpad._dropdownconfig or name in scratchpad.dropdowns:
            continue
        if runtime.get_state(scratchpad.qtile).get("reload_failure"):
            arrived = [window for window in scratchpad.qtile.windows_map.values()
                       if isinstance(window, QtileWindow) and match.compare(window)
                       and bound_name(scratchpad, window) is None]
            if len(arrived) == 1:
                attach_existing(scratchpad, name, arrived[0])
                continue
        scratchpad._spawned[name] = match
    scratchpad._to_hide = [name for name in saved["to_hide"] if name in scratchpad._spawned]
    if scratchpad._spawned:
        hook.subscribe.client_new(scratchpad.on_client_new)
    scratchpad._amos_restored = True
    return []
