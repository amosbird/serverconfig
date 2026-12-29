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


if __name__ == "__main__":
    unittest.main()
