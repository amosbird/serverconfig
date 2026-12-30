"""Manager-owned state and explicit, repeatable configuration installation."""

import subprocess

from libqtile import hook, qtile
from libqtile.backend.base import Window as QtileWindow
from libqtile.core.manager import Qtile
from libqtile.core.state import QtileState
from libqtile.log_utils import logger
from libqtile.utils import send_notification

from . import bindings, browser, desktop, patches, scratchpads


SCHEMA = 1


def get_state(manager):
    state = getattr(manager, "_amos_runtime", None)
    if state is None:
        state = {
            "schema": SCHEMA, "shell": None, "previous_focused": [], "hooks": [],
            "input_generation": 0, "input_timer": None, "pending_inputstr": None,
            "super_r_keycodes": [], "reload_snapshot": None, "reload_active": False,
            "installed": False, "unmanaged_tooltips": {}, "unmanaged_meeting_huds": [],
            "esc_close_key": None,
        }
        manager._amos_runtime = state
    if not isinstance(state, dict) or state.get("schema") != SCHEMA:
        raise RuntimeError("Unsupported Qtile runtime state; explicit restart migration required")
    state.setdefault("unmanaged_tooltips", {})
    state.setdefault("unmanaged_meeting_huds", [])
    state.setdefault("esc_close_key", None)
    state.setdefault("pending_spawn_pids", {})
    return state


def screen_rect(screen):
    if screen is None:
        return None
    return (screen.x, screen.y, screen.width, screen.height)


def screen_work_area(screen):
    if screen is None:
        return None
    return (screen.dx, screen.dy, screen.dwidth, screen.dheight)


def capture_reload(manager):
    state = get_state(manager)
    state["esc_close_key"] = None
    state["initializing"] = False
    state["native_snapshot"] = QtileState(manager, restart=False)
    state["reload_snapshot"] = scratchpads.snapshot(manager)
    state["window_snapshot"] = {
        wid: (window, window.group.name if window.group is not None else None)
        for wid, window in manager.windows_map.items() if isinstance(window, QtileWindow)
    }
    state["window_visibility"] = {
        wid: {"screen": screen_rect(window.group.screen) if window.group is not None else None,
              "work_area": (screen_work_area(window.group.screen)
                            if window.group is not None else None),
              "hidden": getattr(window, "hidden", window.group is None
                                or window.group.screen is None),
              "geometry": (window.x, window.y, window.width, window.height)}
        for wid, (window, _group) in state["window_snapshot"].items()
    }
    state["preserve_floating"] = set()
    state["group_snapshot"] = {
        group.name: {
            "focus_history": list(getattr(group, "focus_history", [])),
            "floating_focus": getattr(getattr(group, "floating_layout", None), "focused", None),
            "layout": group.layout.name if getattr(group, "layouts", None) else None,
            "clients": {
                layout.name: list(layout.clients.clients)
                for layout in getattr(group, "layouts", [])
                if hasattr(getattr(layout, "clients", None), "clients")
            },
            "layout_focus": {
                layout.name: layout.clients.current_client
                for layout in getattr(group, "layouts", [])
                if hasattr(getattr(layout, "clients", None), "current_client")
            },
            "monadtall": {
                layout.name: {
                    "ratio": layout.ratio, "align": layout.align,
                    "relative_sizes": list(layout.relative_sizes),
                    "do_normalize": getattr(layout, "do_normalize", True),
                    "auto_maximize": layout.auto_maximize,
                } for layout in getattr(group, "layouts", [])
                if type(layout).__module__ == "libqtile.layout.xmonad"
                and type(layout).__name__ == "MonadTall"
            },
        } for group in manager.groups
    }


def reconcile_recovery(manager):
    """Merge accepted failure-frame arrivals; never replay a consumed launch waiter."""
    state = get_state(manager)
    windows = {wid: pair for wid, pair in state["window_snapshot"].items()
               if manager.windows_map.get(wid) is pair[0]}
    for wid, window in manager.windows_map.items():
        if isinstance(window, QtileWindow) and wid not in windows:
            windows[wid] = (window, window.group.name if window.group is not None else None)
            state["window_visibility"][wid] = {
                "screen": screen_rect(window.group.screen) if window.group is not None else None,
                "work_area": (screen_work_area(window.group.screen)
                              if window.group is not None else None),
                "hidden": getattr(window, "hidden", True),
                "geometry": (window.x, window.y, window.width, window.height),
            }
    state["window_snapshot"] = windows
    for group in manager.groups:
        saved = state["reload_snapshot"].get(group.name)
        failed_groups = state.get("failure_groups", [])
        if (saved is None or not hasattr(group, "dropdowns")
                or not any(group is failed for failed in failed_groups)):
            continue
        for name, dropdown in group.dropdowns.items():
            if scratchpads.window_alive(manager, dropdown.window):
                saved["dropdowns"][name] = dropdown
                saved["spawned"].pop(name, None)
        if any(group is restored for restored in state.get("failure_restored_groups", [])):
            for name in list(saved["spawned"]):
                if name not in group._spawned and name not in group.dropdowns:
                    saved["spawned"].pop(name)
            saved["to_hide"] = list(group._to_hide)
        saved["spawned"].update(group._spawned)


def cancel_input(manager):
    state = get_state(manager)
    state["input_generation"] += 1
    timer, state["input_timer"] = state["input_timer"], None
    if timer is not None:
        timer.cancel()
    state["pending_inputstr"] = None


def _subscribe(manager, event, callback):
    getattr(hook.subscribe, event)(callback)
    get_state(manager)["hooks"].append((event, callback))


def _unsubscribe_owned(manager):
    state = get_state(manager)
    for event, callback in state["hooks"]:
        if callback in hook.subscriptions.get("qtile", {}).get(event, []):
            getattr(hook.unsubscribe, event)(callback)
    state["hooks"].clear()


def _install_commands():
    browser.install_browser_commands()
    desktop.install_desktop_commands()


def _retire_refresh_commands():
    commands = getattr(Qtile, "_commands", None)
    if isinstance(commands, dict):
        updated = {k: v for k, v in commands.items() if k not in ("config_plan", "config_apply")}
        if len(updated) != len(commands):
            Qtile._commands = updated
    for retired in ("config_plan", "config_apply"):
        if hasattr(Qtile, retired):
            delattr(Qtile, retired)


def install(manager, legacy_shell=None):
    if not hasattr(manager, "config"):
        return
    state = get_state(manager)
    if state.get("reload_active") and getattr(manager, "_state", None):
        raise RuntimeError("Refusing config evaluation during an active rebuild")
    patches.check_compatible(manager)
    if not state["installed"] and legacy_shell is not None:
        state["shell"] = legacy_shell
    if (not state["reload_active"] and not getattr(manager, "_state", None)
            and getattr(manager, "no_spawn", False)
            and manager.groups_map.get("scratchpad") is not None):
        # Existing signal handlers may still hold the old native reload function.
        capture_reload(manager)
        state["migration_snapshot"] = True
    scratchpads.upgrade_shell(manager)
    patches.install(manager)
    _install_commands()
    state["installed"] = True
    if not getattr(manager, "no_spawn", True) or getattr(manager, "_state", None):
        state["initializing"] = True
    install_hooks(manager)
    manager.show_scratchpad = lambda name: scratchpads.show_scratchpad(manager, name)


def install_hooks(manager):
    _unsubscribe_owned(manager)
    for event, callback in (
        ("startup", on_startup), ("startup_complete", on_startup_complete),
        ("startup_once", startup_once),
        ("screens_reconfigured", on_screens_reconfigured),
        ("group_window_add", on_group_window_add),
        ("group_window_remove", publish_desktop_dock_hook),
        ("layout_change", publish_desktop_dock_hook),
        ("client_new", before_window_created), ("client_managed", after_window_created),
        ("client_killed", window_killed), ("client_focus", client_focused),
        ("client_name_updated", publish_desktop_dock_hook),
        ("client_urgent_hint_changed", publish_desktop_dock_hook),
        ("focus_change", sync_esc_close_hook),
        ("focus_change", publish_desktop_dock_hook),
        ("float_change", sync_esc_close_hook),
        ("float_change", publish_desktop_dock_hook),
        ("setgroup", sync_esc_close_hook),
        ("setgroup", sweep_tooltips_hook),
        ("setgroup", publish_desktop_dock_hook),
        ("current_screen_change", sync_esc_close_hook),
        ("current_screen_change", publish_desktop_dock_hook),
    ):
        _subscribe(manager, event, callback)


def on_startup():
    manager = qtile
    state = get_state(manager)
    for retired in ("declarations", "source_digest", "candidate_declarations", "candidate_sources"):
        state.pop(retired, None)
    _retire_refresh_commands()
    bindings.enable_key_release_events(manager)
    patches.seed_unmanaged_tooltips(manager)
    state["initializing"] = False
    if state["reload_snapshot"] is None:
        scratchpads.recover_windows(manager)
    # Delay focus-lost subscriptions until native state/core reconstruction has finished.
    if not state["reload_active"]:
        finish_reload(manager)


def reconcile_current_screen(manager):
    """Work around Qtile 0.37 Screen.__eq__ aliasing and stale current_screen after reconfigure.

    When shrinking from multi-monitor to single-monitor, Qtile reuses screen 0 for
    the surviving Output while a removed screen 1 still holds that same Output.
    Because Screen.__eq__ compares Output, ``s1 in manager.screens`` is True and
    reconfigure_screens() leaves s1's group mapped on top of screen 0. Use object
    identity and verify ``screen.group is group``.
    """
    screens = getattr(manager, "screens", None) or []
    if not screens:
        return
    live_screens = [screen for screen in screens if hasattr(screen, "group")]
    live_ids = {id(screen) for screen in live_screens}
    for group in getattr(manager, "groups", ()):
        screen = group.screen
        if screen is not None and (
            id(screen) not in live_ids or getattr(screen, "group", None) is not group
        ):
            group.hide()
    if live_screens and id(getattr(manager, "current_screen", None)) not in live_ids:
        manager.current_screen = live_screens[0]
        hook.fire("current_screen_change")
        hook.fire("setgroup")
        group = getattr(live_screens[0], "group", None)
        if group is not None:
            group.focus(getattr(group, "current_window", None), warp=False)


def on_screens_reconfigured():
    reconcile_current_screen(qtile)
    patches.publish_ewmh_workarea(qtile, force=True)
    patches.reconcile_maximized_after_screen_change(qtile)
    desktop.publish_desktop_dock(qtile)
    patches.raise_unmanaged_meeting_huds(qtile, flush=True)


def on_startup_complete():
    bindings.enable_key_release_events(qtile)
    patches.ensure_moveresize_supported(qtile)
    patches.publish_ewmh_workarea(qtile, force=True)
    desktop.publish_desktop_dock(qtile)


def on_group_window_add(group, window):
    """Auto-float normal windows entering a DesktopLayout group, and re-tile when leaving."""
    if not isinstance(window, QtileWindow):
        return
    if desktop.is_exempt_floating_window(window):
        return
    if desktop.get_desktop_layout(group) is not None:
        if not getattr(window, "floating", False) and not getattr(window, "fullscreen", False):
            fl = getattr(group, "floating_layout", None)
            other_rules = [
                rule
                for rule in getattr(fl, "float_rules", ())
                if rule is not desktop.DESKTOP_GROUP_MATCH
            ]
            if not any(rule.compare(window) for rule in other_rules):
                window._amos_desktop_auto_float = True
    elif getattr(window, "_amos_desktop_auto_float", False):
        window._amos_desktop_auto_float = False
        if getattr(window, "floating", False):
            window.floating = False
    desktop.publish_desktop_dock(getattr(window, "qtile", None) or qtile)


def finish_reload(manager):
    state = get_state(manager)
    state["reload_snapshot"] = None
    migrating = state.pop("migration_snapshot", False)
    if not migrating:
        state.pop("window_snapshot", None)
        state.pop("group_snapshot", None)
        state.pop("window_visibility", None)
        state.pop("preserve_floating", None)
        state.pop("native_snapshot", None)
        state.pop("failure_groups", None)
        state.pop("failure_restored_groups", None)
    for group in manager.groups:
        for dropdown in getattr(group, "dropdowns", {}).values():
            scratchpads.arm_dropdown(dropdown)
        dl = desktop.get_desktop_layout(group)
        if dl is not None:
            for win in list(getattr(group, "windows", ())):
                if (
                    not isinstance(win, QtileWindow)
                    or getattr(win, "fullscreen", False)
                    or desktop.is_exempt_floating_window(win)
                ):
                    continue
                if not getattr(win, "floating", False) and callable(getattr(win, "enable_floating", None)):
                    win._amos_desktop_auto_float = True
                    win.enable_floating()
                elif getattr(win, "maximized", False):
                    # Re-align maximized windows to the current DesktopLayout bottom reserve.
                    win.maximized = True
                elif not getattr(win, "minimized", False):
                    area = patches._desktop_work_area_for_window(win)
                    if area is not None:
                        cx, cy, cw, ch = desktop.clamp_desktop_window_geometry(
                            win.x, win.y, win.width, win.height, area
                        )
                        if (cx, cy, cw, ch) != (win.x, win.y, win.width, win.height):
                            win.x, win.y, win.width, win.height = cx, cy, cw, ch
                            if group.screen is not None and callable(getattr(win, "place", None)):
                                win.place(cx, cy, cw, ch, win.borderwidth, win.bordercolor)
    holder = scratchpads.shell_holder(manager)
    holder.recover(manager.windows_map.values())
    patches.ensure_moveresize_supported(manager)
    patches.publish_ewmh_workarea(manager, force=True)
    for win in list((getattr(manager, "windows_map", None) or {}).values()):
        if isinstance(win, QtileWindow):
            desktop.sync_skip_taskbar_hint(win)
            if desktop.is_suppressed_meeting_popup(win) and callable(getattr(win, "hide", None)):
                win.hide()
    sync_esc_close(manager)
    patches.seed_unmanaged_tooltips(manager)
    desktop.publish_desktop_dock(manager)
    patches.raise_unmanaged_meeting_huds(manager, flush=True)


def startup_once():
    subprocess.Popen("startup")


def before_window_created(client):
    manager = getattr(client, "qtile", None)
    if manager is not None and scratchpads.route_background_window(manager, client):
        return
    classes = client.get_wm_class() or ()
    if "copyq" in classes:
        client.enable_floating()
        client.set_size_floating(2000, 1200)
        client.center()
    elif "kitty" in classes and client.window.get_name() == "float":
        client.enable_floating()
        client.set_size_floating(2000, 1200)
        client.center()
    elif "kitty" in classes and client.window.get_name() == "dtpick":
        client.enable_floating()
        client.set_size_floating(400, 120)
        client.center()
    elif "xfreerdp" in classes:
        client.focus()
        client.togroup("w", switch_group=True)


def after_window_created(client):
    manager = client.qtile
    if isinstance(client, QtileWindow):
        desktop.sync_skip_taskbar_hint(client)
        if desktop.is_suppressed_meeting_popup(client):
            if callable(getattr(client, "hide", None)):
                client.hide()
            desktop.publish_desktop_dock(manager)
            return
    if scratchpads.shell_holder(manager).register(client):
        return
    bookmarks = scratchpads.matches(manager, "bookmarks", client)
    if get_state(manager).get("initializing"):
        scratchpad = manager.groups_map["scratchpad"]
        for name in scratchpad._dropdownconfig:
            if scratchpads.matches(manager, name, client):
                scratchpads.attach_existing(scratchpad, name, client)
                return
    scratchpads.register_window(manager, client, hide=not bookmarks)
    if bookmarks:
        return
    classes = client.get_wm_class() or ()
    if "Google-chrome" in classes and client.get_wm_role() == "pop-up":
        group = getattr(client, "group", None)
        group_screen = getattr(group, "screen", None) if group is not None else None
        screen = group_screen or manager.current_screen
        client.enable_floating()
        target_w = int(screen.width * 0.7)
        target_h = int(screen.height * 0.8)
        target_x = int(screen.x + screen.width * 0.15)
        target_y = int(screen.y + screen.height * 0.1)
        if group_screen is not None:
            client.set_size_floating(target_w, target_h)
            client.set_position_floating(target_x, target_y)
        else:
            client.float_x = target_x - screen.x
            client.float_y = target_y - screen.y
            client._float_width = target_w
            client._float_height = target_h
            client.width = target_w
            client.height = target_h
    elif getattr(client, "floating", False) and desktop.is_app_subwindow(client):
        group = getattr(client, "group", None)
        group_screen = getattr(group, "screen", None) if group is not None else None
        screen = group_screen or getattr(manager, "current_screen", None)
        geom = desktop.clamp_app_popup_geometry(
            getattr(client, "width", 0),
            getattr(client, "height", 0),
            screen,
            getattr(client, "hints", None),
        )
        if geom is not None:
            target_x, target_y, target_w, target_h = geom
            if group_screen is not None:
                client.set_position_floating(target_x, target_y)
                client.set_size_floating(target_w, target_h)
            else:
                client.float_x = target_x - screen.x
                client.float_y = target_y - screen.y
                client._float_width = target_w
                client._float_height = target_h
                client.width = target_w
                client.height = target_h
    elif "chatgpt" in classes:
        client.keep_above()
    group = getattr(client, "group", None)
    if (
        group is not None
        and getattr(group, "screen", None) is None
        and not desktop.is_app_overlay(client)
        and not desktop.is_exempt_floating_window(client)
    ):
        desktop.consume_tray_activation(manager, client)
    desktop.publish_desktop_dock(manager)


def sync_esc_close(manager, window=None, *, excluding=None):
    """Dynamically grab bare Escape while focused on WeCom/WeChat floating popups."""
    if manager is None:
        return
    if getattr(manager, "_amos_switching_group_depth", 0):
        return
    grab_key = getattr(manager, "grab_key", None)
    ungrab_key = getattr(manager, "ungrab_key", None)
    keys_map = getattr(manager, "keys_map", None)
    if not callable(grab_key) or not callable(ungrab_key) or not isinstance(keys_map, dict):
        return
    if window is None:
        window = getattr(manager, "current_window", None)
    if excluding is not None and window is excluding:
        window = None
    state = get_state(manager)
    grabbed = state.get("esc_close_key")
    is_grabbed = grabbed is not None and any(key is grabbed for key in keys_map.values())
    if grabbed is not None and not is_grabbed:
        state["esc_close_key"] = None
        grabbed = None

    should_grab = (
        not getattr(manager, "chord_stack", None)
        and desktop.esc_action_for_window(window) is not None
    )
    if should_grab:
        if is_grabbed:
            return
        if any(
            getattr(key, "key", None) == "Escape" and not getattr(key, "modifiers", ())
            for key in keys_map.values()
        ):
            return
        key = bindings.build_esc_close_key()
        grab_key(key)
        state["esc_close_key"] = key
    elif is_grabbed:
        ungrab_key(grabbed)
        state["esc_close_key"] = None


def sync_esc_close_hook():
    sync_esc_close(qtile)


def sweep_tooltips_hook():
    if not getattr(qtile, "_amos_switching_group_depth", 0):
        patches.sweep_orphaned_tooltips(qtile)


def publish_desktop_dock_hook(*args):
    if len(args) == 1 and isinstance(args[0], QtileWindow):
        if (
            desktop.is_suppressed_meeting_popup(args[0])
            and callable(getattr(args[0], "hide", None))
        ):
            args[0].hide()
        if getattr(qtile, "current_window", None) is args[0]:
            sync_esc_close(qtile, window=args[0])
    # group_window_remove fires before Qtile removes the window from group.windows.
    excluding = args[1] if len(args) == 2 and isinstance(args[1], QtileWindow) else None
    desktop.publish_desktop_dock(qtile, excluding=excluding)


def window_killed(client):
    manager = client.qtile
    patches.cancel_window_resize_nudge(client)
    sync_esc_close(manager, excluding=client)
    scratchpads.shell_holder(manager).on_client_killed(client)
    state = get_state(manager)
    state["previous_focused"] = [
        window for window in state["previous_focused"] if window is not client]
    scratchpad = manager.groups_map.get("scratchpad")
    if scratchpad is not None:
        for name, dropdown in list(scratchpad.dropdowns.items()):
            if dropdown.window is client:
                scratchpads.drop_dropdown(scratchpad, name)
                break
    desktop.publish_desktop_dock(manager, excluding=client)


def client_focused(window):
    if not isinstance(window, QtileWindow):
        return
    if window.name == "urxvt_scratchpad":
        window.border_width = 0
    history = get_state(window.qtile)["previous_focused"]
    if not history or history[-1] is not window:
        history.append(window)
        del history[:-2]
    sync_esc_close(window.qtile, window=window)
