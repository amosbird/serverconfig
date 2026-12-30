#!/usr/bin/env python3

import pathlib
import unittest
from types import SimpleNamespace
from unittest import mock

from qtile_test_support import FakeWindow, OfflineQtile, window_effects

ROOT = pathlib.Path(__file__).resolve().parents[1]
TELEGRAM = ROOT / "scripts/tdesktop-open"


class QtileScratchpadTest(unittest.TestCase):
    def setUp(self):
        self.fixture = self.enterContext(OfflineQtile())
        self.config = self.fixture.load()
        self.manager = self.fixture.manager
        self.manager.rebuild()
        self.module = self.fixture.module("scratchpads")
        self.runtime = self.fixture.module("runtime")
        self.manager.trace.clear()

    def test_all_dropdown_shortcuts_use_unified_raise_and_focus_toggle(self):
        shortcuts = {"1": "ioa", "8": "chatgpt", "9": "webchat",
                     "0": "tdesktop", "minus": "stardict", "b": "bookmarks", "n": "phone"}
        for key, name in shortcuts.items():
            with self.subTest(key=key):
                binding = [binding for binding in self.config.keys
                           if binding.key == key and set(binding.modifiers) == {"control", "mod1"}]
                self.assertEqual(len(binding), 1)
                scratchpad = self.manager.groups_map["scratchpad"]
                with mock.patch.object(scratchpad, "dropdown_toggle") as toggle:
                    call = binding[0].commands[0]
                    self.assertEqual(call.name, "function")
                    call.args[0](self.manager)
                    toggle.assert_called_once_with(name)

        feishu_binding = [binding for binding in self.config.keys
                          if binding.key == "4" and set(binding.modifiers) == {"control", "mod1"}]
        self.assertEqual(len(feishu_binding), 1)
        self.assertEqual(feishu_binding[0].commands[0].name, "function")

    def test_toggle_adopts_existing_window_instead_of_hanging_on_systemd_spawn(self):
        window = FakeWindow(self.manager, name="iOA")
        self.module.toggle_scratchpad("ioa").args[0](self.manager)
        self.assertIs(self.manager.groups_map["scratchpad"].dropdowns["ioa"].window, window)
        self.assertFalse(any(event[0] == "spawn" for event in self.manager.trace))
        self.assertIn("window.focus", [event[0] for event in self.manager.trace])

    def test_reload_recovers_orphan_dropdown_windows_before_state_is_saved(self):
        window = FakeWindow(self.manager, name="iOA")
        before = window.snapshot()
        self.module.recover_windows(self.manager)
        dropdown = self.manager.groups_map["scratchpad"].dropdowns["ioa"]
        self.assertIs(dropdown.window, window)
        self.assertTrue(dropdown.shown)
        self.assertEqual(window.snapshot(), before)
        self.assertEqual(window_effects(self.manager), [])

    def test_quickshell_tray_replaces_legacy_stalonetray_stack(self):
        startup = (ROOT / "scripts/startup").read_text()
        self.assertIn('run "qs-tray" systemctl --user start qs-tray.service', startup)
        self.assertIn('run "qs-tray-ready" qs-tray wait-ready', startup)
        self.assertLess(
            startup.index('run "qs-tray-ready" qs-tray wait-ready'),
            startup.index('run "copyq" systemctl --user start copyq.service'),
        )
        self.assertLess(
            startup.index('run "qs-tray-ready" qs-tray wait-ready'),
            startup.index('run "flameshot" systemctl --user start flameshot.service'),
        )
        self.assertNotRegex(startup, r"(?<![-\w])tray\.service\b")
        unit = (ROOT / "systemd/qs-tray.service").read_text()
        self.assertIn("ExecStart=/home/amos/scripts/qs-tray run", unit)
        self.assertIn("Restart=always", unit)
        for name, exec_path in (("copyq.service", "/usr/bin/copyq"),
                                ("flameshot.service", "/usr/bin/flameshot")):
            svc = (ROOT / "systemd" / name).read_text()
            self.assertIn(f"ExecStart={exec_path}", svc)
            self.assertIn("Restart=on-failure", svc)
        restore = (ROOT / "restore.sh").read_text()
        self.assertIn("systemd/qs-tray.service", restore)
        self.assertIn("systemd/copyq.service", restore)
        self.assertIn("systemd/flameshot.service", restore)
        self.assertIn('"$HOME/.config/systemd/user/tray.service"', restore)
        self.assertFalse((ROOT / "scripts/tray").exists())
        self.assertFalse((ROOT / ".stalonetrayrc").exists())

    def test_bookmark_manager_is_a_reusable_scratchpad(self):
        source = (ROOT / "scripts/bookmark-manager").read_text()
        for expected in ('--app="$url"', "rofi-chrome-mode id",
                         'chrome-extension://$extension_id/bookmarks.html',
                         'profile=${ABUSH_BOOKMARK_PROFILE:-${ABUSH_CHROME_PROFILE:-',
                         '$HOME/.config/google-chrome-main', 'exec "$chrome"'):
            self.assertIn(expected, source)
        for forbidden in ('google-chrome-bookmarks', '--class=', '/home/amos/scripts/chromium'):
            self.assertNotIn(forbidden, source)
        chromium = (ROOT / "scripts/chromium").read_text()
        for expected in ('if [[ ${1:-} == --current-group ]]; then', 'focus_group=false',
                         'flags and app launches require a dedicated profile',
                         'if $focus_group; then'):
            self.assertIn(expected, chromium)
        self.assertLess(
            chromium.index('exec python3 "$root/scripts/ordinary-open-client.py" "$url"'),
            chromium.rindex("focus_main_group"))
        self.assertEqual(self.manager.groups_map["scratchpad"]._dropdownconfig["bookmarks"].command,
                         "bookmark-manager")

    def test_bookmark_toggle_moves_hidden_window_to_current_group_before_showing(self):
        window = FakeWindow(self.manager, name="iOA", group="scratchpad")
        self.module.recover_windows(self.manager)
        self.module.toggle_scratchpad("ioa").args[0](self.manager)
        effects = window_effects(self.manager)
        move = next(index for index, event in enumerate(effects) if event[0] == "window.togroup")
        place = next(index for index, event in enumerate(effects) if event[0] == "window.place")
        self.assertLess(move, place)
        self.assertEqual(window.group.name, "h")
        self.assertTrue(window.has_focus)

    def test_matching_bookmark_window_is_registered_before_generic_popup_geometry(self):
        from test_bookmark_manager import OfflineWindow, DEV_ID
        events = []
        self.enterContext(mock.patch.object(self.module, "QtileWindow", OfflineWindow))
        window = OfflineWindow(self.manager, events, 101,
                               (f"{DEV_ID}__bookmarks.html", "Google-chrome"), "pop-up")
        self.manager.windows_map[101] = window
        self.runtime.after_window_created(window)
        self.assertFalse(any(event[0].startswith("generic") for event in events))
        self.assertIs(self.manager.groups_map["scratchpad"].dropdowns["bookmarks"].window, window)

    def test_shell_is_recovered_after_reload_without_spawning_duplicates(self):
        first = FakeWindow(self.manager, name="urxvt_scratchpad")
        focused = FakeWindow(self.manager, 102, name="urxvt_scratchpad", focused=True)
        before = (first.snapshot(), focused.snapshot())
        self.module.recover_windows(self.manager)
        self.module.recover_windows(self.manager)
        self.assertIs(self.module.shell_holder(self.manager).shell.window, focused)
        self.assertEqual((first.snapshot(), focused.snapshot()), before)
        self.assertEqual(self.manager.trace, [])

    def test_shell_spawn_action_runs_only_after_window_is_managed(self):
        holder = self.module.shell_holder(self.manager)
        holder.toggle_left()
        holder.toggle_left()
        self.assertEqual(sum(event[0] == "spawn" for event in self.manager.trace), 1)
        window = FakeWindow(self.manager, name="urxvt_scratchpad", focused=True)
        self.assertEqual(window_effects(self.manager), [])
        self.runtime.after_window_created(window)
        self.assertIsNone(holder._spawned)
        self.assertEqual((window.x, window.y, window.width, window.height), (0, 0, 960, 1080))
        self.assertEqual(window.group.name, "h")

    def test_a_shell_spawned_to_be_shown_is_not_toggled_away_again(self):
        holder = self.module.shell_holder(self.manager)
        holder.toggle_left()
        window = FakeWindow(self.manager, name="urxvt_scratchpad", focused=True)
        window.x, window.float_x, window.width, window.height = 0, 0, 960, 1080
        self.runtime.after_window_created(window)
        self.assertEqual(window.group.name, "h")
        holder.toggle_left()
        self.assertEqual(window.group.name, "scratchpad")
        holder.toggle_left()
        self.assertEqual(window.group.name, "h")

    def test_shell_right_and_tiled_spawn_requests_show_once_after_manage(self):
        for mode, action, floating, x in ((1, "toggle_right", True, 960),
                                          (0, "show_shell", False, 111)):
            with self.subTest(mode=mode):
                holder = self.module.ShellHolder()
                self.manager.groups_map["h"].toscreen = mock.Mock()
                getattr(holder, action)()
                window = FakeWindow(self.manager, wid=200 + mode, name="urxvt_scratchpad",
                                    focused=True)
                self.assertTrue(holder.register(window))
                self.assertIsNone(holder._spawned)
                self.assertEqual((window.group.name, window.floating, window.x), ("h", floating, x))
                self.assertFalse(holder.register(window))

    def test_a_screen_qtile_invented_without_an_output_is_thrown_away(self):
        invalid = SimpleNamespace()
        valid = SimpleNamespace(group=object())
        native = mock.Mock(return_value="processed")
        manager = SimpleNamespace(screens=[invalid, valid], current_screen=invalid,
                                  _process_screens_unpatched=native)
        result = self.fixture.module("patches").process_screens(manager, True)
        self.assertEqual(result, "processed")
        self.assertEqual(manager.screens, [valid])
        self.assertFalse(hasattr(manager, "current_screen"))
        native.assert_called_once_with(True)

    def test_shell_moves_to_current_group_and_marks_it_floating_before_resizing(self):
        window = FakeWindow(self.manager, group="scratchpad")
        self.module.Shell(window).show_left()
        names = [event[0] for event in window_effects(self.manager)]
        self.assertLess(names.index("window.togroup"), names.index("window.enable_floating"))
        self.assertLess(names.index("window.enable_floating"), names.index("window.place"))

    def test_floating_shell_is_not_left_in_tiled_window_list(self):
        window = FakeWindow(self.manager)
        self.manager.groups_map["h"].toscreen = mock.Mock()
        shell = self.module.Shell(window)
        shell.show_tiled()
        self.assertFalse(window.floating)
        shell.show_left()
        self.assertTrue(window.floating)
        self.assertEqual(window.group.name, "h")

    def test_floating_geometry_hooks_use_public_floating_api(self):
        for classes, title, size in ((["copyq"], "copyq", (2000, 1200)),
                                     (["kitty"], "float", (2000, 1200)),
                                     (["kitty"], "dtpick", (400, 120))):
            with self.subTest(title=title):
                window = mock.Mock()
                window.get_wm_class.return_value = classes
                window.window.get_name.return_value = title
                self.runtime.before_window_created(window)
                window.enable_floating.assert_called_once_with()
                window.set_size_floating.assert_called_once_with(*size)
                window.center.assert_called_once_with()
                calls = window.mock_calls
                self.assertLess(calls.index(mock.call.enable_floating()),
                                calls.index(mock.call.set_size_floating(*size)))

    def test_telegram_uri_handler_does_not_use_eval_or_private_qtile_api(self):
        launcher = TELEGRAM.read_text()
        self.assertNotIn("eval", launcher)
        self.assertNotIn("show_telegram", launcher)
        self.assertIn('exec /opt/telegram/Telegram -- "$@"', launcher)

    def test_ioa_background_restart_and_toggle_preserve_focus_lost_hide(self):
        from libqtile import hook

        sp = self.manager.groups_map["scratchpad"]
        group_f = self.manager.groups_map["f"]
        group_h = self.manager.groups_map["h"]
        self.manager.screens[0].set_group(group_f)
        self.manager.current_screen = self.manager.screens[0]

        # 1. Background restart of iOALinux (even before title becomes "iOA") is routed silently
        #    into scratchpad without flashing onto the current workspace.
        ioa = FakeWindow(self.manager, wid=701, group="f", name="")
        if ioa in group_f.windows:
            group_f.windows.remove(ioa)
        ioa._group = None
        ioa.hidden = True
        ioa.get_wm_class = lambda: ("iOALinux", "iOALinux")
        routed = self.module.route_background_window(self.manager, ioa)
        self.assertTrue(routed)
        self.assertIs(ioa.group, sp)
        self.assertTrue(ioa.hidden)

        # Registering with hide=True attaches silently without calling show()/unhide().
        unhide_calls = []
        ioa.unhide = lambda: unhide_calls.append("unhide")
        self.module.register_window(self.manager, ioa, hide=True)
        self.assertEqual(unhide_calls, [])
        self.assertIn("ioa", sp.dropdowns)
        dd = sp.dropdowns["ioa"]
        self.assertFalse(dd.shown)
        self.assertIs(ioa.group, sp)

        # 2. Even if dropdown.shown was left stale True (e.g. after recovery/anomaly),
        #    toggle_scratchpad still runs show() and subscribes focus-lost hooks.
        dd.shown = True
        dd.unsubscribe()
        self.assertFalse(dd._hooked)
        self.module.toggle_scratchpad("ioa").args[0](self.manager)
        self.assertIs(ioa.group, group_f)
        self.assertTrue(dd.shown)
        self.assertTrue(dd._hooked)

        # 3. Losing focus via focus_change (even without client_focus, e.g. empty/clear_focus) hides ioa.
        ioa._focused = False
        group_f.current_window = None
        hook.fire("focus_change")
        self.assertIs(ioa.group, sp)
        self.assertFalse(dd.shown)

        # 4. Switching workspace via Screen.set_group pre-hides focus-lost dropdowns on old_group.
        self.module.toggle_scratchpad("ioa").args[0](self.manager)
        self.assertIs(ioa.group, group_f)
        self.assertTrue(dd.shown)
        self.module.hide_focus_lost_on_group(self.manager, group_f)
        self.assertIs(ioa.group, sp)
        self.assertFalse(dd.shown)

    def test_toggle_recovers_from_dead_pending_spawn_without_duplicating_live_spawn(self):
        sp = self.manager.groups_map["scratchpad"]
        self.module.toggle_scratchpad("phone").args[0](self.manager)
        self.assertIn("phone", sp._spawned)
        spawns = [event for event in self.manager.trace if event[0] == "spawn"]
        self.assertEqual(len(spawns), 1)

        # While the spawned process is still alive, pressing the hotkey again does not respawn.
        with mock.patch.object(self.module, "_pid_alive", return_value=True):
            self.module.toggle_scratchpad("phone").args[0](self.manager)
        spawns = [event for event in self.manager.trace if event[0] == "spawn"]
        self.assertEqual(len(spawns), 1)

        # Once the process exits without creating a window (e.g. phone unplugged), retry spawns.
        with mock.patch.object(self.module, "_pid_alive", return_value=False):
            self.module.toggle_scratchpad("phone").args[0](self.manager)
        spawns = [event for event in self.manager.trace if event[0] == "spawn"]
        self.assertEqual(len(spawns), 2)

    def _make_real_tiling_group(self, name):
        import contextlib
        from libqtile import layout as qtile_layout
        from libqtile.config import ScreenRect
        from libqtile.group import _Group

        self.manager._drag = None
        self.manager.config.focus_previous_on_window_remove = False
        self.manager.config.auto_fullscreen = False
        self.manager.widget_has_keyboard = lambda: False
        self.manager.core.masked = contextlib.nullcontext
        for scr in self.manager.screens:
            if not hasattr(scr, "get_rect"):
                scr.get_rect = lambda s=scr: ScreenRect(s.dx, s.dy, s.dwidth, s.dheight)
        fl = getattr(self, "_shared_real_floating", None)
        if fl is None:
            fl = qtile_layout.Floating()
            self._shared_real_floating = fl
            sp = self.manager.groups_map["scratchpad"]
            sp._configure([fl], fl, self.manager)
        group = _Group(name)
        layouts = [qtile_layout.MonadTall(), qtile_layout.Max()]
        group._configure(layouts, fl, self.manager)
        self.manager.groups.append(group)
        self.manager.groups_map[name] = group
        return group

    def _make_tiled_window(self, group, wid, name, wm_class=None):
        from libqtile.backend.base.window import FloatStates

        class _RealFloatWindow(FakeWindow):
            @property
            def floating(self):
                return self._float_state != FloatStates.NOT_FLOATING

            @floating.setter
            def floating(self, value):
                self._float_state = (
                    FloatStates.FLOATING if value else FloatStates.NOT_FLOATING
                )

            def togroup(self, group_name=None, *, switch_group=False, toggle=False):
                target = (
                    self.qtile.current_group
                    if group_name is None
                    else self.qtile.groups_map[group_name]
                )
                if self.group is target:
                    return
                self.hide()
                if self.group is not None:
                    self.group.remove(self)
                target.add(self)

        window = _RealFloatWindow(self.manager, wid=wid, group="h", name=name)
        window.group.windows.remove(window)
        window._group = None
        window._float_state = FloatStates.NOT_FLOATING
        window._can_steal_focus = True
        window.is_placed = lambda: window.group is not None and window.group.screen is not None
        if wm_class is not None:
            window.get_wm_class = lambda cls=wm_class: cls
        group.add(window)
        return window

    def test_adopting_tiled_webchat_window_does_not_leave_ghost_in_tiled_layouts(self):
        group_i = self._make_real_tiling_group("i")
        group_f = self._make_real_tiling_group("real_f")

        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        remote = self._make_tiled_window(group_i, 801, "remote")
        extra_chat = self._make_tiled_window(
            group_i, 802, "WhatsApp - Google Chrome", wm_class=("google-chrome", "webchat")
        )
        self.assertIn(extra_chat, group_i.tiled_windows)
        self.assertEqual(len(group_i.layouts[0].clients), 2)

        # Toggle webchat while on another group: adopts tiled window from group_i and floats it.
        screen.set_group(group_f)
        extra_chat._focused = False
        self.module.toggle_scratchpad("webchat").args[0](self.manager)
        self.assertIs(extra_chat.group, group_f)
        self.assertTrue(extra_chat.floating)
        self.assertNotIn(extra_chat, group_i.tiled_windows)
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.layouts[1].clients), [remote])
        self.assertNotIn(extra_chat, group_f.tiled_windows)
        self.assertEqual(list(group_f.layouts[0].clients), [])
        self.assertEqual(list(group_f.layouts[1].clients), [])

        # Closing/removing the adopted window leaves no ghost on either group.
        group_f.remove(extra_chat)
        self.assertEqual(list(group_f.tiled_windows), [])
        self.assertEqual(list(group_f.layouts[0].clients), [])
        self.assertEqual(list(group_i.tiled_windows), [remote])
        self.assertEqual(list(group_i.layouts[0].clients), [remote])

    def test_adopting_tiled_window_on_same_group_floats_and_clears_tiled_layouts(self):
        group_i = self._make_real_tiling_group("i_same")

        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        remote = self._make_tiled_window(group_i, 805, "remote")
        extra_chat = self._make_tiled_window(
            group_i, 806, "WhatsApp - Google Chrome", wm_class=("google-chrome", "webchat")
        )
        extra_chat._focused = False
        group_i.focus(remote)

        self.module.toggle_scratchpad("webchat").args[0](self.manager)
        self.assertIs(extra_chat.group, group_i)
        self.assertTrue(extra_chat.floating)
        self.assertNotIn(extra_chat, group_i.tiled_windows)
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.layouts[1].clients), [remote])

        # Hiding back to scratchpad leaves only remote tiled on group_i.
        self.manager.groups_map["scratchpad"].dropdowns["webchat"].hide()
        self.assertEqual(list(group_i.tiled_windows), [remote])
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.layouts[1].clients), [remote])

    def test_register_window_on_already_tiled_window_cleans_source_layouts(self):
        group_i = self._make_real_tiling_group("i2")

        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        remote = self._make_tiled_window(group_i, 811, "remote")
        bm = self._make_tiled_window(
            group_i, 812, "Bookmark Manager", wm_class=("bookmark-manager", "Google-chrome")
        )
        self.assertIn(bm, group_i.tiled_windows)

        # Registering as non-hidden dropdown (like bookmarks) must vacate tiled layouts first.
        self.module.register_window(self.manager, bm, hide=False)
        self.assertTrue(bm.floating)
        self.assertNotIn(bm, group_i.tiled_windows)
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.layouts[1].clients), [remote])

        # Hiding back to scratchpad leaves only remote in group_i.
        self.manager.groups_map["scratchpad"].dropdowns["bookmarks"].hide()
        self.assertEqual(list(group_i.tiled_windows), [remote])
        self.assertEqual(list(group_i.layouts[0].clients), [remote])

    def test_group_remove_and_orphan_purge_scrub_stale_tiled_clients(self):
        from libqtile.backend.base.window import FloatStates

        group_i = self._make_real_tiling_group("i3")

        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        remote = self._make_tiled_window(group_i, 821, "remote")
        ghost = self._make_tiled_window(group_i, 822, "WhatsApp - Google Chrome")

        # Simulate upstream direct mutation of _float_state = FloatStates.TOP without mark_floating.
        ghost._float_state = FloatStates.TOP
        group_i.remove(ghost)
        self.assertNotIn(ghost, group_i.windows)
        self.assertNotIn(ghost, group_i.tiled_windows)
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.layouts[1].clients), [remote])

        # Simulate a leaked ghost only in tiled_windows/layouts (not group.windows).
        group_i.tiled_windows.add(ghost)
        group_i.layouts[0].add_client(ghost)
        group_i.layouts[1].add_client(ghost)
        self.manager.windows_map.pop(ghost.wid, None)
        patches = self.fixture.module("patches")
        self.assertTrue(patches._purge_orphan_group_window(self.manager, ghost.wid))
        self.assertNotIn(ghost, group_i.tiled_windows)
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.layouts[1].clients), [remote])

    def test_layout_all_reconciles_hidden_group_floating_drift_and_keeps_fullscreen_tile(self):
        from libqtile.backend.base.window import FloatStates

        group_bg = self._make_real_tiling_group("bg_tile")
        group_fg = self._make_real_tiling_group("fg_tile")
        screen = self.manager.screens[0]
        screen.set_group(group_fg)
        self.manager.current_screen = screen

        # Window opens tiled on hidden group_bg, then gets floated while group_bg.screen is None
        # (simulating upstream Window.floating.fset skipping mark_floating when not is_placed()).
        base = self._make_tiled_window(group_bg, 831, "base")
        popup = self._make_tiled_window(group_bg, 832, "popup")
        fs_win = self._make_tiled_window(group_bg, 833, "fullscreen-tile")
        popup._float_state = FloatStates.FLOATING
        fs_win._float_state = FloatStates.FULLSCREEN
        self.assertTrue(fs_win.fullscreen)

        # Switching to group_bg runs layout_all(), which reconciles tiled/floating invariants:
        # popup leaves tiled layouts and enters floating_layout; fullscreen tile is preserved.
        screen.set_group(group_bg)
        group_bg.layout_all()
        self.assertNotIn(popup, group_bg.tiled_windows)
        self.assertIn(popup, group_bg.floating_layout.clients)
        self.assertIn(base, group_bg.tiled_windows)
        self.assertIn(fs_win, group_bg.tiled_windows)
        self.assertEqual(list(group_bg.layouts[0].clients), [base, fs_win])
        self.assertEqual(list(group_bg.layouts[1].clients), [base, fs_win])

    def test_floating_setter_patch_reconciles_unplaced_window_on_hidden_group(self):
        from libqtile.backend.base.window import FloatStates
        from libqtile.backend.x11.window import Window as X11Window

        group_bg = self._make_real_tiling_group("bg_float_set")
        group_fg = self._make_real_tiling_group("fg_float_set")
        screen = self.manager.screens[0]
        screen.set_group(group_fg)
        self.manager.current_screen = screen

        base = self._make_tiled_window(group_bg, 835, "base")
        popup = self._make_tiled_window(group_bg, 836, "popup")
        patches = self.fixture.module("patches")

        def fake_orig_fset(win, do_float):
            if do_float and win._float_state == FloatStates.NOT_FLOATING:
                win._float_state = FloatStates.FLOATING

        fake_prop = property(
            lambda win: win._float_state != FloatStates.NOT_FLOATING,
            fake_orig_fset,
        )
        with mock.patch.object(X11Window, "_amos_floating", fake_prop, create=True):
            patches.new_floating_set(popup, True)

        self.assertTrue(popup.floating)
        self.assertNotIn(popup, group_bg.tiled_windows)
        self.assertIn(popup, group_bg.floating_layout.clients)
        self.assertEqual(list(group_bg.layouts[0].clients), [base])
        self.assertEqual(list(group_bg.layouts[1].clients), [base])

    def test_fresh_dropdown_toggler_init_does_not_leak_into_scratchpad_tiled_windows(self):
        from libqtile.scratchpad import DropDownToggler

        group_i = self._make_real_tiling_group("i4")
        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        sp = self.manager.groups_map["scratchpad"]
        win = self._make_tiled_window(group_i, 841, "WhatsApp - Google Chrome")
        # Simulate fresh client_new (window not yet in any group).
        group_i.remove(win)
        ddconfig = sp._dropdownconfig["webchat"]
        toggler = DropDownToggler(win, sp.name, ddconfig)
        self.assertTrue(toggler.shown)
        self.assertIs(win.group, group_i)
        self.assertTrue(win.floating)
        self.assertEqual(sp.floating_layout.clients.count(win), 1)
        self.assertEqual(list(sp.tiled_windows), [])
        self.assertEqual(list(group_i.tiled_windows), [])
        self.assertEqual(list(group_i.layouts[0].clients), [])

    def test_reconcile_deduplicates_layout_clients_and_unmanage_cleans_up_on_error(self):
        from libqtile.core.manager import Qtile

        group_i = self._make_real_tiling_group("i5")
        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        remote = self._make_tiled_window(group_i, 851, "remote")
        # Duplicate client entry in MonadTall would split a single window in half.
        group_i.layouts[0].add_client(remote)
        self.assertEqual(len(group_i.layouts[0].clients), 2)
        group_i.layout_all()
        self.assertEqual(list(group_i.layouts[0].clients), [remote])

        # If native unmanage raises midway (before del windows_map[wid]), new_unmanage
        # must still evict wid from windows_map and all group/layout structures.
        dying = self._make_tiled_window(group_i, 852, "dying")
        patches = self.fixture.module("patches")
        with mock.patch.object(
            Qtile, "_amos_unmanage", side_effect=RuntimeError("mid-remove boom"), create=True
        ):
            with self.assertRaises(RuntimeError):
                patches.new_unmanage(self.manager, dying.wid)
        self.assertNotIn(dying.wid, self.manager.windows_map)
        self.assertNotIn(dying, group_i.windows)
        self.assertNotIn(dying, group_i.tiled_windows)
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.layouts[1].clients), [remote])

    def test_group_remove_transfers_focus_when_index_zero_had_direct_float_mutation(self):
        from libqtile.backend.base.window import FloatStates

        group_i = self._make_real_tiling_group("i6")
        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        first = self._make_tiled_window(group_i, 861, "first-ghost")
        second = self._make_tiled_window(group_i, 862, "remote")
        group_i.focus(first)
        # Simulate direct _float_state mutation while first is index 0 in MonadTall and focused.
        first._float_state = FloatStates.TOP
        group_i.remove(first)
        self.assertIs(group_i.current_window, second)
        self.assertEqual(list(group_i.layouts[0].clients), [second])
        self.assertEqual(list(group_i.tiled_windows), [second])

    def test_hiding_focused_adopted_tiled_window_preserves_dropdown_geometry(self):
        group_i = self._make_real_tiling_group("i7")
        screen = self.manager.screens[0]
        screen.set_group(group_i)
        self.manager.current_screen = screen

        remote = self._make_tiled_window(group_i, 871, "remote")
        extra_chat = self._make_tiled_window(
            group_i, 872, "WhatsApp - Google Chrome", wm_class=("google-chrome", "webchat")
        )
        group_i.focus(extra_chat)

        sp = self.manager.groups_map["scratchpad"]
        expected_geom = (
            sp._dropdownconfig["webchat"].x,
            sp._dropdownconfig["webchat"].y,
            sp._dropdownconfig["webchat"].width,
            sp._dropdownconfig["webchat"].height,
        )
        self.module.toggle_scratchpad("webchat").args[0](self.manager)
        dd = sp.dropdowns["webchat"]
        self.assertIs(extra_chat.group, sp)
        self.assertTrue(extra_chat.floating)
        self.assertEqual(dd.geometry, expected_geom)
        self.assertEqual(list(sp.tiled_windows), [])
        self.assertEqual(list(group_i.layouts[0].clients), [remote])
        self.assertEqual(list(group_i.tiled_windows), [remote])

    def test_new_floating_patch_in_group_add_does_not_double_add_to_floating_layout(self):
        from libqtile.backend.base.window import FloatStates
        from libqtile.backend.x11.window import Window as X11Window
        from libqtile.config import Match

        group_vis = self._make_real_tiling_group("vis_float_add")
        group_hid = self._make_real_tiling_group("hid_float_add")
        screen = self.manager.screens[0]
        screen.set_group(group_vis)
        self.manager.current_screen = screen

        patches = self.fixture.module("patches")
        fl = group_vis.floating_layout
        fl.float_rules.append(Match(title="FloatRulePopup"))

        def fake_orig_fset(win, do_float):
            cur = getattr(win, "_float_state", FloatStates.NOT_FLOATING)
            if do_float and cur == FloatStates.NOT_FLOATING:
                win._float_state = FloatStates.FLOATING

        fake_prop = property(
            lambda win: (
                getattr(win, "_float_state", FloatStates.NOT_FLOATING)
                != FloatStates.NOT_FLOATING
            ),
            fake_orig_fset,
        )

        class _PatchedFloatWindow(FakeWindow):
            floating = patches.new_floating

        with mock.patch.object(X11Window, "_amos_floating", fake_prop, create=True):
            for idx, target in enumerate((group_vis, group_hid), start=1):
                win = _PatchedFloatWindow(
                    self.manager, wid=880 + idx, group="h", name="FloatRulePopup"
                )
                win.group.windows.remove(win)
                win._group = None
                win._float_state = FloatStates.NOT_FLOATING
                win._can_steal_focus = True
                win.float_x = None
                win.float_y = None
                target.add(win)
                self.assertTrue(win.floating)
                self.assertEqual(fl.clients.count(win), 1)
                self.assertNotIn(win, target.tiled_windows)
                target.remove(win)
                self.assertEqual(fl.clients.count(win), 0)

    def test_reconcile_preserves_shared_floating_focus_and_scrubs_floating_duplicates(self):
        from libqtile.backend.base.window import FloatStates

        group_fg = self._make_real_tiling_group("fg_fl_focus")
        group_bg = self._make_real_tiling_group("bg_fl_focus")
        screen = self.manager.screens[0]
        screen.set_group(group_fg)
        self.manager.current_screen = screen

        fl = group_fg.floating_layout
        active_float = self._make_tiled_window(group_fg, 891, "active-float")
        active_float._float_state = FloatStates.FLOATING
        group_fg.layout_all()
        fl.focused = active_float

        bg_float = self._make_tiled_window(group_bg, 892, "bg-float")
        bg_float._float_state = FloatStates.FLOATING
        fl.focused = active_float
        # Reconciling background group adds bg_float to shared fl without clobbering fl.focused.
        patches = self.fixture.module("patches")
        patches._reconcile_group_tiled(group_bg)
        self.assertEqual(fl.clients.count(bg_float), 1)
        self.assertIs(fl.focused, active_float)

        # Duplicate entry in fl.clients and stale non-floating entry are both scrubbed.
        stale_tiled = self._make_tiled_window(group_fg, 893, "stale-tiled")
        fl.clients.append(active_float)
        fl.clients.append(stale_tiled)
        fl.focused = active_float
        patches._reconcile_group_tiled(group_fg)
        self.assertEqual(fl.clients.count(active_float), 1)
        self.assertNotIn(stale_tiled, fl.clients)
        self.assertIs(fl.focused, active_float)

    def test_floating_window_fullscreen_roundtrip_stays_in_floating_layout(self):
        from libqtile.backend.base.window import FloatStates

        group_fg = self._make_real_tiling_group("fg_fl_fs")
        screen = self.manager.screens[0]
        screen.set_group(group_fg)
        self.manager.current_screen = screen

        fl = group_fg.floating_layout
        win = FakeWindow(self.manager, wid=895, group="h", name="floating-video")
        win.group.windows.remove(win)
        win._group = None
        win._float_state = FloatStates.FLOATING
        win._can_steal_focus = True
        group_fg.add(win)
        self.assertIn(win, fl.clients)
        self.assertNotIn(win, group_fg.tiled_windows)

        # Enter fullscreen on a floating window: must stay in floating_layout across layout_all().
        win._float_state = FloatStates.FULLSCREEN
        group_fg.mark_floating(win, True)
        self.assertIn(win, fl.clients)
        self.assertEqual(fl.clients.count(win), 1)

        # Exit fullscreen back to FLOATING: mark_floating(win, True) must NOT KeyError.
        win._float_state = FloatStates.FLOATING
        group_fg.mark_floating(win, True)
        self.assertIn(win, fl.clients)
        self.assertEqual(fl.clients.count(win), 1)
        self.assertNotIn(win, group_fg.tiled_windows)


if __name__ == "__main__":
    unittest.main()
