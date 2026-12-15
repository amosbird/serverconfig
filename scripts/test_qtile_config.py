#!/usr/bin/env python3

import importlib
import importlib.util
import pathlib
import sys
import tempfile
from types import SimpleNamespace
import unittest
from unittest import mock

from libqtile.config import DropDown, Match, MatchAny

from qtile_test_support import FakeWindow, OfflineQtile, hook_counts, window_effects

ROOT = pathlib.Path(__file__).resolve().parents[1]
CONFIG = ROOT / ".config/qtile/config.py"
TEMP_ROOT = ROOT / ".tmp"


class QtileConfigTest(unittest.TestCase):
    def test_chatgpt_shortcut_uses_recoverable_scratchpad(self):
        with OfflineQtile() as fixture:
            config = fixture.load()
            fixture.manager.rebuild()
            module = fixture.module("scratchpads")
            window = FakeWindow(fixture.manager)
            window.get_wm_class = lambda: ("chatgpt",)
            module.recover_windows(fixture.manager)
            dropdown = fixture.manager.groups_map["scratchpad"].dropdowns["chatgpt"]
            self.assertIs(dropdown.window, window)
            call = next(key for key in config.keys if key.key == "8"
                        and key.modifiers == ["control", "mod1"]).commands[0]
            call.args[0](fixture.manager)
            self.assertTrue(window.has_focus)

    def test_ctrl_alt_9_scratchpad_scan_skips_internal_qtile_windows(self):
        with OfflineQtile() as fixture:
            fixture.load()
            fixture.manager.rebuild()
            internal = type("Internal", (), {"name": "webchat", "wid": 101})()
            fixture.manager.windows_map[101] = internal
            module = fixture.module("scratchpads")
            module.register_window(fixture.manager, internal)
            module.recover_windows(fixture.manager)
            self.assertEqual(fixture.manager.groups_map["scratchpad"].dropdowns, {})

    def test_split_sources_import_without_installing_or_touching_windows(self):
        with OfflineQtile() as fixture:
            from libqtile.core.manager import Qtile
            from libqtile.scratchpad import ScratchPad
            sys.path.insert(0, str(CONFIG.parent))
            before = (Qtile.reload_config, ScratchPad.restore_state, hook_counts())
            for name in ("browser", "bindings", "declarations", "desktop", "patches",
                         "runtime", "scratchpads"):
                importlib.import_module("amos_qtile." + name)
            self.assertEqual((Qtile.reload_config, ScratchPad.restore_state, hook_counts()), before)
            self.assertEqual(window_effects(fixture.manager), [])
            self.assertFalse(any(event[0] == "spawn" for event in fixture.manager.trace))
            import libqtile
            with mock.patch.object(libqtile, "qtile", object()):
                spec = importlib.util.spec_from_file_location("offline_source_config", CONFIG)
                module = importlib.util.module_from_spec(spec)
                spec.loader.exec_module(module)
            self.assertTrue(module.keys)
            self.assertEqual((Qtile.reload_config, ScratchPad.restore_state, hook_counts()), before)

    def test_loaded_desktop_defaults_and_dropdowns(self):
        with OfflineQtile() as fixture:
            config = fixture.load()
            expected = dict(follow_mouse_focus=False, bring_front_click="floating_only",
                            floats_kept_above=True, cursor_warp=False, auto_fullscreen=False,
                            focus_on_window_activation="urgent", reconfigure_screens=True,
                            auto_minimize=False, wmname="LG3D")
            for name, value in expected.items():
                self.assertEqual(getattr(config, name), value, name)
            self.assertEqual([group.name for group in config.groups],
                             ["scratchpad", "h", "2", "w", "e", "d", "f", "v", "n", "i", "o", "c"])
            self.assertIsNone(config.screens[0].top)
            super_zero = [key for key in config.keys if key.key == "0" and "mod4" in key.modifiers]
            self.assertEqual([tuple(sorted(key.modifiers)) for key in super_zero], [("mod4",)])
            self.assertEqual(super_zero[0].commands[0].name, "reload_config")
            dropdowns = config.groups[0].dropdowns
            self.assertEqual([dd.name for dd in dropdowns], [
                "ioa", "tdesktop", "webchat", "chatgpt", "bookmarks", "stardict", "stalonetray",
            ])
            self.assertEqual([(dd.x, dd.y, dd.width, dd.height, dd.opacity)
                              for dd in dropdowns], [
                (0.26, 0.224, 0.8, 0.35, 1.0), (0.1, 0.1, 0.8, 0.85, 1.0),
                (0.1, 0.1, 0.8, 0.85, 1.0), (0.1, 0.1, 0.8, 0.85, 1.0),
                (0.1, 0.05, 0.8, 0.9, 1.0), (0.25, 0.1, 0.5, 0.8, 0.75),
                (0.1, 0.0, 0.8, 0.35, 0.9)])
            self.assertEqual([(dd.command, dd.on_focus_lost_hide, dd.warp_pointer)
                              for dd in dropdowns], [
                ("systemctl --user start ioagui.service", True, True),
                ("env DESKTOPINTEGRATION=1 /opt/telegram/Telegram", False, True),
                ("runchat", False, True),
                ("runai", False, True), ("bookmark-manager", False, True),
                ("kitty -T stardict -e dict.sh", True, True), ("tray", True, True)])

    def test_ordinary_offline_fixture_runs_exact_ipc_without_managed_gate(self):
        fixture_path = CONFIG.parents[2] / "scripts/browser_lifecycle_native_fixture.py"
        spec = importlib.util.spec_from_file_location("ordinary_native_fixture", fixture_path)
        fixture = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(fixture)
        model = fixture.Model()
        nonce = "a" * 32
        model.sync({"windows": [{"id": 1, "tabs": [
            {"active": True, "title": f"__ABUSH_ORDINARY__:{nonce}"}]}]})
        with mock.patch.object(fixture.binding, "XcffibAdapter", return_value=model.adapter), \
                mock.patch.object(fixture.binding, "browser_process", return_value=True), \
                mock.patch.object(fixture.binding, "browser_incarnation",
                                  return_value=["offline-boot", 4242, "1234"]), \
                mock.patch.object(fixture.binding, "qtile_ipc_call", side_effect=model.ipc), \
                mock.patch.object(fixture.binding.socket, "socket",
                                  side_effect=AssertionError("live socket")), \
                mock.patch.object(fixture.binding.subprocess, "run",
                                  side_effect=AssertionError("live process")):
            prepared = model.request({"operation": "ordinary_prepare", "payload": {"nonce": nonce}})
            self.assertEqual(prepared, {"xid": 101, "nonce": nonce})
            self.assertEqual(model.current_screen.group.name, "e")
            self.assertEqual(model.current_window.wid, 900)
            self.assertFalse(model.windows_map[101].can_steal_focus)
            model.windows_map[101].name = "User page"
            activated = model.request({"operation": "ordinary_activate", "payload": prepared})
            self.assertEqual(activated, prepared)
            self.assertEqual(model.current_screen.group.name, "f")
            self.assertEqual(model.current_window.wid, 101)
            self.assertTrue(model.windows_map[101].can_steal_focus)
        with self.assertRaisesRegex(ValueError, "retired"):
            model.request({"operation": "x11_bind", "payload": {}})
        self.assertEqual(set(model.command_root._commands), {
            "prepare_ordinary_window", "activate_ordinary_window"})
        self.assertFalse(hasattr(model, "core"))

    def test_hidden_state_sync_targets_throttled_classes_only(self):
        with OfflineQtile() as fixture:
            fixture.load()
            patches = fixture.module("patches")
            from libqtile.backend.x11.window import IconicState, NormalState, _Window

            atoms = {"_NET_WM_STATE_HIDDEN": 99, "_NET_WM_STATE_FULLSCREEN": 42}
            x11_manager = type("Mgr", (), {"core": type("Core", (), {
                "name": "x11",
                "conn": type("Conn", (), {"atoms": atoms})(),
            })()})()
            patches.install(x11_manager)
            first_hide, first_unhide = _Window.hide, _Window.unhide
            patches.install(x11_manager)
            self.assertIs(_Window.hide, first_hide)
            self.assertIs(_Window.unhide, first_unhide)

            def make_win(classes, initial_atoms):
                events = []

                class FakeXWin:
                    def __init__(self):
                        self.atoms = list(initial_atoms)

                    def get_property(self, name, prop_type, unpack=int):
                        return list(self.atoms) if name == "_NET_WM_STATE" else []

                    def set_property(self, name, value):
                        events.append(("set_property", name, list(value)))
                        if name == "_NET_WM_STATE":
                            self.atoms = list(value)

                class DummyWin:
                    def __init__(self):
                        self.qtile = x11_manager
                        self.window = FakeXWin()
                        self.state = NormalState

                    def get_wm_class(self):
                        return classes

                    def _amos_hide(self):
                        events.append(("hide", self.state, list(self.window.atoms)))

                    def _amos_unhide(self):
                        events.append(("unhide", self.state, list(self.window.atoms)))

                return DummyWin(), events

            for wm_class in ("chatgpt", "webchat", "xfreerdp"):
                win, events = make_win(("google-chrome", wm_class), [42])
                patches.new_hide(win)
                self.assertEqual(win.state, IconicState)
                self.assertEqual(win.window.atoms, [42, 99])
                self.assertEqual(events[-1], ("hide", IconicState, [42, 99]))
                patches.new_unhide(win)
                self.assertEqual(win.state, NormalState)
                self.assertEqual(win.window.atoms, [42])
                self.assertEqual(events[-1], ("unhide", NormalState, [42]))

            # Main browser profile and ordinary windows must not get _NET_WM_STATE_HIDDEN.
            ordinary, events = make_win(("google-chrome", "Google-chrome"), [42])
            patches.new_hide(ordinary)
            self.assertEqual(ordinary.state, NormalState)
            self.assertEqual(ordinary.window.atoms, [42])
            self.assertEqual(events, [("hide", NormalState, [42])])
            patches.new_unhide(ordinary)
            self.assertEqual(events[-1], ("unhide", NormalState, [42]))

    def test_scratchpad_declarations_matchers_and_schema_validation(self):
        with OfflineQtile() as fixture:
            fixture.load()
            declarations = fixture.module("declarations")
            source_path = CONFIG.parent / "scratchpads.toml"
            source = source_path.read_text()

            dropdowns = declarations.build_dropdowns(declarations.load())
            self.assertTrue(all(isinstance(dd, DropDown) for dd in dropdowns))

            matches = declarations.build_matches(declarations.load())
            self.assertIsInstance(matches["ioa"], Match)
            self.assertIsInstance(matches["bookmarks"], MatchAny)
            for name, field, value in [
                ("ioa", "title", "iOA"),
                ("tdesktop", "wm_class", "TelegramDesktop"),
                ("webchat", "wm_class", "webchat"),
                ("chatgpt", "wm_class", "chatgpt"),
                ("stardict", "title", "stardict"),
                ("stalonetray", "title", "stalonetray"),
                ("bookmarks", "wm_class", "bookmark-manager"),
                ("bookmarks", "wm_instance_class",
                 "aocepclkpgckjeikiphffdlileoaceec__bookmarks.html"),
                ("bookmarks", "wm_instance_class",
                 "jpgfhlaplofoaempbhliigmjbpofeghk__bookmarks.html"),
            ]:
                with self.subTest(name=name, value=value):
                    def window(text):
                        return SimpleNamespace(
                            name=text if field == "title" else "other",
                            get_wm_class=lambda: (text, "other")
                            if field == "wm_instance_class"
                            else ("other", text) if field == "wm_class" else ("other", "other"),
                        )
                    self.assertTrue(matches[name].compare(window(value)))
                    self.assertFalse(matches[name].compare(window(value + "-extra")))

            TEMP_ROOT.mkdir(parents=True, exist_ok=True)
            with tempfile.TemporaryDirectory(prefix="qtile-decl-test-", dir=TEMP_ROOT) as tmp:
                path = pathlib.Path(tmp) / "scratchpads.toml"
                invalid_variants = [
                    source + "#" * (64 * 1024),
                    source.replace('command = "tray"', 'command = "' + "x" * 4097 + '"'),
                    source.replace('match = [{title = "iOA"}]',
                                   'match = [' + ','.join('{title = "iOA"}' for _ in range(17))
                                   + ']'),
                    source + "\n[broken",
                    source.replace("x = 0.26", "x = true"),
                    source.replace("x = 0.26", "x = nan"),
                    source.replace("x = 0.26", "x = inf"),
                    source.replace("x = 0.26", "x = -0.1"),
                    source.replace("height = 0.35", "height = 0.0"),
                    source.replace("opacity = 1.0", "opacity = 1.1"),
                    source.replace("warp_pointer = true", 'warp_pointer = "true"'),
                    source.replace('name = "tdesktop"', 'name = "ioa"'),
                    source.replace('name = "ioa"', 'name = ""'),
                    source.replace('command = "tray"', 'command = ["tray"]'),
                    source.replace('match = [{title = "iOA"}]', "match = []"),
                    source.replace('title = "iOA"', 'func = "arbitrary"'),
                    source.replace('title = "iOA"', 'title = 12'),
                    source.replace("x = 0.26", "unknown = 3"),
                ]
                for index, variant in enumerate(invalid_variants):
                    with self.subTest(invalid_index=index):
                        path.write_text(variant)
                        with self.assertRaises(ValueError):
                            declarations.load(path)

    def test_reconcile_current_screen_recovers_removed_screen_and_hides_ghost_group(self):
        with OfflineQtile() as fixture:
            fixture.load()
            runtime = fixture.module("runtime")
            win_h = SimpleNamespace(name="kitty")
            group_h = SimpleNamespace(
                name="h", screen=None, current_window=win_h,
                hide=mock.Mock(), focus=mock.Mock(),
            )
            group_2 = SimpleNamespace(
                name="2", screen=None, current_window=SimpleNamespace(name="wemeet"),
                hide=mock.Mock(), focus=mock.Mock(),
            )
            def hide_group_2():
                group_2.screen = None
            group_2.hide.side_effect = hide_group_2

            class AliasingScreen:
                """Mimics Qtile 0.37 Screen.__eq__ matching by Output identity."""

                def __init__(self, index, group, output):
                    self.index = index
                    self.group = group
                    self.output = output

                def __eq__(self, other):
                    return isinstance(other, AliasingScreen) and self.output == other.output

            s0 = AliasingScreen(0, group_h, "DP-0")
            s1 = AliasingScreen(1, group_2, "DP-0")
            self.assertEqual(s1, s0)
            self.assertIn(s1, [s0])  # Why Qtile's own ``group.screen in self.screens`` fails.
            group_h.screen = s0
            group_2.screen = s1

            # Simulate Qtile 0.37 dropping s1 from manager.screens while reusing s0 for DP-0.
            manager = SimpleNamespace(
                screens=[s0],
                groups=[group_h, group_2],
                current_screen=s1,
            )
            runtime.reconcile_current_screen(manager)

            self.assertIs(manager.current_screen, s0)
            group_2.hide.assert_called_once_with()
            self.assertIsNone(group_2.screen)
            group_h.hide.assert_not_called()
            group_h.focus.assert_called_once_with(win_h, warp=False)


if __name__ == "__main__":
    unittest.main()
