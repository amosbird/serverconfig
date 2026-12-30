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
            self.assertEqual(
                [group.name for group in config.groups],
                ["scratchpad", "h", "2", "3", "4", "w", "e", "d", "f", "v", "i", "o"],
            )
            self.assertIsNone(config.screens[0].top)
            super_zero = [key for key in config.keys if key.key == "0" and "mod4" in key.modifiers]
            self.assertEqual([tuple(sorted(key.modifiers)) for key in super_zero], [("mod4",)])
            self.assertEqual(super_zero[0].commands[0].name, "reload_config")
            media_keys = {
                key.key: key.commands[0].args[0]
                for key in config.keys
                if tuple(sorted(key.modifiers)) == ("control", "mod1")
                and key.key in ("z", "x", "c")
            }
            self.assertEqual(
                media_keys,
                {
                    "z": "phone-media prev",
                    "x": "phone-media toggle",
                    "c": "phone-media next",
                },
            )
            dropdowns = config.groups[0].dropdowns
            self.assertEqual([dd.name for dd in dropdowns], [
                "ioa", "tdesktop", "webchat", "chatgpt", "bookmarks", "stardict", "phone",
            ])
            self.assertEqual([(dd.x, dd.y, dd.width, dd.height, dd.opacity)
                              for dd in dropdowns], [
                (0.26, 0.224, 0.8, 0.35, 1.0), (0.1, 0.1, 0.8, 0.85, 1.0),
                (0.1, 0.1, 0.8, 0.85, 1.0), (0.1, 0.1, 0.8, 0.85, 1.0),
                (0.1, 0.05, 0.8, 0.9, 1.0), (0.25, 0.1, 0.5, 0.8, 0.75),
                (0.3806, 0.01, 0.2388, 0.98, 1.0)])
            self.assertEqual([(dd.command, dd.on_focus_lost_hide, dd.warp_pointer)
                              for dd in dropdowns], [
                ("systemctl --user start ioagui.service", True, True),
                ("env DESKTOPINTEGRATION=1 /opt/telegram/Telegram", False, True),
                ("runchat", False, True),
                ("runai", False, True), ("bookmark-manager", False, True),
                ("kitty -T stardict -e dict.sh", True, True),
                ("phone-mirror", False, True)])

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

            for wm_class in ("chatgpt", "webchat", "xfreerdp", "iOALinux"):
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
            self.assertIsInstance(matches["ioa"], MatchAny)
            self.assertIsInstance(matches["bookmarks"], MatchAny)
            for name, field, value in [
                ("ioa", "title", "iOA"),
                ("ioa", "wm_class", "iOALinux"),
                ("tdesktop", "wm_class", "TelegramDesktop"),
                ("webchat", "wm_class", "webchat"),
                ("chatgpt", "wm_class", "chatgpt"),
                ("stardict", "title", "stardict"),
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
                    source.replace('command = "runchat"', 'command = "' + "x" * 4097 + '"'),
                    source.replace('match = [{title = "iOA"}, {wm_class = "iOALinux"}]',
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
                    source.replace('command = "runchat"', 'command = ["runchat"]'),
                    source.replace('match = [{title = "iOA"}, {wm_class = "iOALinux"}]', "match = []"),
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

    def test_focus_hygiene_dedups_focused_atom_and_clear_focus_uses_input_only_sink(self):
        with OfflineQtile() as fixture:
            fixture.load()
            patches = fixture.module("patches")
            import xcffib.xproto
            from libqtile.backend.x11 import core as x11_core
            from libqtile.backend.x11.window import _Window

            atoms = {"_NET_WM_STATE_FOCUSED": 77, "_NET_WM_STATE_ABOVE": 55}
            x11_ops = []

            class FakeRawCore:
                def CreateWindow(self, *args):
                    x11_ops.append(("CreateWindow", args))

                def MapWindow(self, wid):
                    x11_ops.append(("MapWindow", wid))

                def SetInputFocus(self, revert_to, focus, timestamp):
                    x11_ops.append(("SetInputFocus", revert_to, focus, timestamp))

            class FakeRawConn:
                def __init__(self):
                    self.core = FakeRawCore()
                    self._next_id = 0x9900001

                def generate_id(self):
                    wid = self._next_id
                    self._next_id += 1
                    return wid

            class FakeRoot:
                def __init__(self):
                    self.wid = 0x100
                    self.active = 0

                def get_property(self, name, prop_type, unpack=int):
                    if name == "_NET_ACTIVE_WINDOW" and self.active:
                        return [self.active]
                    return []

                def set_property(self, name, value):
                    if name == "_NET_ACTIVE_WINDOW":
                        self.active = value

            class FakeXWin:
                def __init__(self, wid, state):
                    self.wid = wid
                    self.state = list(state)

                def get_property(self, name, prop_type, unpack=int):
                    return list(self.state) if name == "_NET_WM_STATE" else []

                def set_property(self, name, value):
                    if name == "_NET_WM_STATE":
                        self.state = list(value)

            root = FakeRoot()
            raw = FakeRawConn()
            core = SimpleNamespace(
                name="x11",
                _root=root,
                conn=SimpleNamespace(atoms=atoms, conn=raw),
                qtile=None,
            )
            manager = SimpleNamespace(core=core, windows_map={})
            core.qtile = manager
            patches.install(manager)
            first_focus = _Window.focus
            first_clear = x11_core.Core.clear_focus
            patches.install(manager)
            self.assertIs(_Window.focus, first_focus)
            self.assertIs(x11_core.Core.clear_focus, first_clear)
            self.assertTrue(getattr(_Window.focus, "_cmd", False))

            class DummyWin:
                def __init__(self, wid, state, can_focus=True):
                    self.wid = wid
                    self.qtile = manager
                    self.window = FakeXWin(wid, state)
                    self.can_focus = can_focus
                    self.grab_clicks = 0

                def _grab_click(self):
                    self.grab_clicks += 1

                def _amos_focus(self, warp=True):
                    if not self.can_focus:
                        return
                    # Mimic Qtile 0.37 appending without dedup and removing only one copy.
                    self.window.state.append(77)
                    old = manager.windows_map.get(root.active)
                    if old is not None and 77 in old.window.state:
                        old.window.state.remove(77)
                    root.active = self.wid

            win_a = DummyWin(0x2200004, [55, 77, 77, 77])
            win_b = DummyWin(0x4e0000b, [77, 77])
            win_c = DummyWin(0x520000b, [], can_focus=False)
            manager.windows_map = {win_a.wid: win_a, win_b.wid: win_b, win_c.wid: win_c}
            root.active = win_a.wid

            # Non-focusable window must not strip old active window's focused atom.
            patches.new_focus(win_c, warp=False)
            self.assertEqual(root.active, win_a.wid)
            self.assertEqual(win_a.window.state, [55, 77, 77, 77])

            # Focusing win_b deduplicates win_b and strips all duplicate copies from win_a.
            patches.new_focus(win_b, warp=False)
            self.assertEqual(root.active, win_b.wid)
            self.assertEqual(win_b.window.state, [77])
            self.assertEqual(win_a.window.state, [55])

            # Switching to an empty group clears focused state, re-grabs click, and focuses sink.
            win_b.window.state = [55, 77, 77]
            with mock.patch.object(
                x11_core.Core, "_amos_clear_focus",
                side_effect=lambda c: c._root.set_property("_NET_ACTIVE_WINDOW", 0),
            ):
                patches.clear_focus(core)
                patches.clear_focus(core)

            self.assertEqual(root.active, 0)
            self.assertEqual(win_b.window.state, [55])
            self.assertEqual(win_b.grab_clicks, 1)
            # Focus sink is created and mapped once, then reused across subsequent clear_focus.
            creates = [op for op in x11_ops if op[0] == "CreateWindow"]
            maps = [op for op in x11_ops if op[0] == "MapWindow"]
            focuses = [op for op in x11_ops if op[0] == "SetInputFocus"]
            self.assertEqual(len(creates), 1)
            self.assertEqual(creates[0][1][8], xcffib.xproto.WindowClass.InputOnly)
            self.assertEqual(creates[0][1][10], xcffib.xproto.CW.OverrideRedirect)
            self.assertEqual(maps, [("MapWindow", 0x9900001)])
            self.assertEqual(len(focuses), 2)
            self.assertEqual(focuses[0][2], 0x9900001)
            self.assertEqual(focuses[1][2], 0x9900001)

    def test_unmanaged_tooltip_lifecycle_sweeps_hidden_and_blocks_late_maps(self):
        with OfflineQtile() as fixture:
            fixture.load()
            patches = fixture.module("patches")
            runtime = fixture.module("runtime")
            import xcffib.xproto
            from libqtile.backend.x11 import core as x11_core

            atoms = {
                "_NET_WM_WINDOW_TYPE": 10,
                "_NET_WM_WINDOW_TYPE_TOOLTIP": 11,
                "_NET_WM_WINDOW_TYPE_NOTIFICATION": 12,
                "_NET_WM_WINDOW_TYPE_MENU": 13,
                "WM_TRANSIENT_FOR": 14,
                "WM_CLIENT_LEADER": 15,
                "_NET_WM_PID": 16,
                "WM_CLIENT_MACHINE": 17,
                "_NET_WM_STATE": 18,
                "_NET_WM_STATE_FOCUSED": 19,
            }
            unmapped = []
            xwin_props = {}
            xwin_attrs = {}

            class FakeRawCore:
                def QueryTree(self, root_wid):
                    return SimpleNamespace(
                        reply=lambda: SimpleNamespace(children=list(xwin_attrs.keys()))
                    )

                def UnmapWindowUnchecked(self, wid):
                    unmapped.append(wid)

            class FakeRawConn:
                def __init__(self):
                    self.core = FakeRawCore()

                def get_setup(self):
                    return SimpleNamespace(resource_id_mask=0x1FFFFF)

            class FakeXWindow:
                def __init__(self, conn, wid):
                    self.conn = conn
                    self.wid = wid

                def get_property(self, prop, prop_type=None, unpack=None):
                    value = xwin_props.get(self.wid, {}).get(prop)
                    if value is None:
                        return [] if unpack is int else None
                    return value

                def get_attributes(self):
                    return xwin_attrs.get(self.wid)

                def unmap(self):
                    self.conn.conn.core.UnmapWindowUnchecked(self.wid)

            class ManagedWin(FakeWindow):
                def __init__(self, wid, manager, group, hidden=False):
                    self._wid = wid
                    self.qtile = manager
                    self._group = group
                    self.hidden = hidden
                    self.window = FakeXWindow(manager.core.conn, wid)

                def get_wm_class(self):
                    return ("google-chrome", "Google-chrome")

                def _amos_hide(self):
                    self.hidden = True

            screen = SimpleNamespace(group=None)
            screen2 = SimpleNamespace(group=None)
            group_f = SimpleNamespace(name="f", screen=screen)
            group_2 = SimpleNamespace(name="2", screen=screen2)
            group_e = SimpleNamespace(name="e", screen=None)
            screen.group = group_f
            screen2.group = group_2

            raw = FakeRawConn()
            conn = SimpleNamespace(atoms=atoms, conn=raw)
            core = SimpleNamespace(
                name="x11", _root=SimpleNamespace(wid=0x100), conn=conn, qtile=None
            )
            manager = SimpleNamespace(core=core, screens=[screen, screen2], windows_map={})
            core.qtile = manager
            patches.install(manager)
            self.assertNotIn(xcffib.xproto.MapNotifyEvent, x11_core._IGNORED_EVENTS)
            self.assertEqual(
                x11_core.EVENT_TO_HANDLER[xcffib.xproto.MapNotifyEvent],
                "handle_MapNotify",
            )
            state = runtime.get_state(manager)

            chrome = ManagedWin(0x2200004, manager, group_f, hidden=False)
            bwrap_a = ManagedWin(0x6200017, manager, group_2, hidden=False)
            bwrap_b = ManagedWin(0x6400017, manager, group_e, hidden=True)
            manager.windows_map = {
                chrome.wid: chrome,
                bwrap_a.wid: bwrap_a,
                bwrap_b.wid: bwrap_b,
            }
            xwin_props[chrome.wid] = {"_NET_WM_PID": [21438], "WM_CLIENT_MACHINE": "host"}
            xwin_props[bwrap_a.wid] = {"_NET_WM_PID": [2], "WM_CLIENT_LEADER": [0x620000F]}
            xwin_props[bwrap_b.wid] = {"_NET_WM_PID": [2], "WM_CLIENT_LEADER": [0x640000F]}

            # Pre-existing viewable tooltip before startup is passively seeded (never unmapped).
            xwin_props[0x2200090] = {
                "_NET_WM_WINDOW_TYPE": [11],
                "_NET_WM_PID": [21438],
            }
            xwin_attrs[0x2200090] = SimpleNamespace(
                override_redirect=True, map_state=xcffib.xproto.MapState.Viewable
            )
            # Non-tooltip override-redirect (dunst notification) must never be tracked.
            xwin_props[0x7000001] = {"_NET_WM_WINDOW_TYPE": [12], "_NET_WM_PID": [21438]}
            xwin_attrs[0x7000001] = SimpleNamespace(
                override_redirect=True, map_state=xcffib.xproto.MapState.Viewable
            )
            # Standalone unmanaged tooltip (no managed window owns it) must never be unmapped.
            xwin_props[0x8000001] = {"_NET_WM_WINDOW_TYPE": [11], "_NET_WM_PID": [99999]}
            # Hidden bwrap_b tooltip (PID=2, distinct client_leader/client_base).
            xwin_props[0x6400099] = {
                "_NET_WM_WINDOW_TYPE": [11],
                "_NET_WM_PID": [2],
                "WM_CLIENT_LEADER": [0x640000F],
            }
            # Visible bwrap_a tooltip (PID=2, distinct client_leader/client_base).
            xwin_props[0x6200099] = {
                "_NET_WM_WINDOW_TYPE": [11],
                "_NET_WM_PID": [2],
                "WM_CLIENT_LEADER": [0x620000F],
            }
            # Late-mapped Chrome tooltip (500ms hover timer race after workspace switch).
            xwin_props[0x22000AA] = {
                "_NET_WM_WINDOW_TYPE": [11],
                "_NET_WM_PID": [21438],
            }

            with mock.patch.object(patches, "XWindow", FakeXWindow):
                patches.seed_unmanaged_tooltips(manager)
                self.assertEqual(set(state["unmanaged_tooltips"]), {0x2200090})
                self.assertEqual(unmapped, [])

                # Notification and standalone tooltips are ignored/kept.
                patches.handle_map_notify(
                    core, SimpleNamespace(window=0x7000001, override_redirect=True)
                )
                self.assertNotIn(0x7000001, state["unmanaged_tooltips"])
                patches.handle_map_notify(
                    core, SimpleNamespace(window=0x8000001, override_redirect=True)
                )
                self.assertIn(0x8000001, state["unmanaged_tooltips"])

                # bwrap_b (hidden) tooltip is unmapped immediately without touching visible bwrap_a.
                patches.handle_map_notify(
                    core, SimpleNamespace(window=0x6400099, override_redirect=True)
                )
                patches.handle_map_notify(
                    core, SimpleNamespace(window=0x6200099, override_redirect=True)
                )
                self.assertEqual(unmapped, [0x6400099])
                self.assertIn(0x6200099, state["unmanaged_tooltips"])
                self.assertNotIn(0x6400099, state["unmanaged_tooltips"])

                # During active config reload, hiding does not unmap unmanaged tooltips.
                state["reload_active"] = True
                patches.sweep_orphaned_tooltips(manager)
                self.assertEqual(unmapped, [0x6400099])
                state["reload_active"] = False

                # Switching away from group_f hides Chrome -> Chrome tooltip 0x2200090 is swept,
                # standalone tooltip 0x8000001 stays untouched.
                group_f.screen = None
                patches.new_hide(chrome)
                self.assertEqual(unmapped, [0x6400099, 0x2200090])
                self.assertNotIn(0x2200090, state["unmanaged_tooltips"])
                self.assertIn(0x8000001, state["unmanaged_tooltips"])

                # Late-mapped Chrome tooltip (hover timer after switch) is unmapped on arrival.
                patches.handle_map_notify(
                    core, SimpleNamespace(window=0x22000AA, override_redirect=True)
                )
                self.assertEqual(unmapped, [0x6400099, 0x2200090, 0x22000AA])
                self.assertNotIn(0x22000AA, state["unmanaged_tooltips"])

                # UnmapNotify evicts tracked tooltips (X11 also emits UnmapNotify before Destroy)
                # and delegates cleanly to native handler.
                with mock.patch.object(
                    x11_core.Core, "_amos_handle_unmap_notify", mock.Mock()
                ) as orig_unmap:
                    patches.handle_unmap_notify(core, SimpleNamespace(window=0x6200099))
                    patches.handle_unmap_notify(core, SimpleNamespace(window=0x8000001))
                    self.assertEqual(orig_unmap.call_count, 2)
                self.assertEqual(state["unmanaged_tooltips"], {})

    def test_multi_window_tooltip_respects_transient_for_and_visible_sibling(self):
        with OfflineQtile() as fixture:
            fixture.load()
            patches = fixture.module("patches")

            atoms = {"_NET_WM_WINDOW_TYPE_TOOLTIP": 11}
            raw = SimpleNamespace(get_setup=lambda: SimpleNamespace(resource_id_mask=0x1FFFFF))
            conn = SimpleNamespace(atoms=atoms, conn=raw)
            core = SimpleNamespace(name="x11", conn=conn)
            screen1 = SimpleNamespace(group=None)
            visible_group = SimpleNamespace(name="f", screen=screen1)
            hidden_group = SimpleNamespace(name="d", screen=None)
            screen1.group = visible_group
            manager = SimpleNamespace(core=core, screens=[screen1], windows_map={})

            class ManagedWin(FakeWindow):
                def __init__(self, wid, group, hidden):
                    self._wid = wid
                    self._group = group
                    self.hidden = hidden
                    self.window = SimpleNamespace(get_property=lambda *a, **kw: [])

            win_visible = ManagedWin(0x2200004, visible_group, hidden=False)
            win_hidden = ManagedWin(0x2200008, hidden_group, hidden=True)
            manager.windows_map = {win_visible.wid: win_visible, win_hidden.wid: win_hidden}

            # Same client_base without transient_for: NOT orphaned while one window is visible.
            self.assertFalse(patches.is_tooltip_orphaned(manager, {
                "transient_for": None, "client_leader": None,
                "client_base": 0x2200000, "pid": 21438, "machine": None,
            }))
            # Exact transient_for pointing at hidden window: orphaned.
            self.assertTrue(patches.is_tooltip_orphaned(manager, {
                "transient_for": win_hidden.wid, "client_leader": None,
                "client_base": 0x2200000, "pid": 21438, "machine": None,
            }))
            # Exact transient_for pointing at visible window: kept.
            self.assertFalse(patches.is_tooltip_orphaned(manager, {
                "transient_for": win_visible.wid, "client_leader": None,
                "client_base": 0x2200000, "pid": 21438, "machine": None,
            }))
            # Once both windows are hidden, client_base tooltip becomes orphaned.
            win_visible.hidden = True
            self.assertTrue(patches.is_tooltip_orphaned(manager, {
                "transient_for": None, "client_leader": None,
                "client_base": 0x2200000, "pid": 21438, "machine": None,
            }))


    def test_wecom_ctrl_alt_2_workspace_rules_and_focus_or_spawn(self):
        with OfflineQtile() as fixture:
            config = fixture.load()
            fixture.manager.rebuild()
            bindings = fixture.module("bindings")
            desktop = fixture.module("desktop")

            # Group "2" uses per-workspace DesktopLayout for WeCom + Meeting suite.
            group_2_def = next(group for group in config.groups if group.name == "2")
            self.assertEqual(group_2_def.layout, "desktop")
            self.assertEqual([ly.name for ly in group_2_def.layouts], ["desktop"])

            # Wemeet hotkeys are removed; Ctrl+Alt+2 activates WeCom; Ctrl+Alt+Shift+2 moves to "2".
            self.assertFalse(any(
                key.key == "2" and set(key.modifiers) == {"mod3"}
                for key in config.keys
            ))
            ctrl_alt_2 = [
                key for key in config.keys
                if key.key == "2" and set(key.modifiers) == {"control", "mod1"}
            ]
            self.assertEqual(len(ctrl_alt_2), 1)
            self.assertEqual(ctrl_alt_2[0].commands[0].name, "function")
            self.assertTrue(any(
                key.key == "2" and set(key.modifiers) == {"control", "mod1", "shift"}
                for key in config.keys
            ))

            # dgroups_app_rules routes WeCom and its WeChatAppEx/libwemeet engines to group "2".
            wecom_rule = next(rule for rule in config.dgroups_app_rules if rule.group == "2")

            def make_probe(classes, pid=0):
                probe = SimpleNamespace(
                    name="x", get_wm_class=lambda: classes, get_pid=lambda: pid,
                )
                probe.match = lambda m: m.compare(probe)
                return probe

            for classes in (("WeCom", "wecom"), ("libwemeet.so", "libwemeet.so")):
                self.assertTrue(wecom_rule.matches(make_probe(classes)), classes)
            self.assertFalse(wecom_rule.matches(make_probe(("wemeetapp", "wemeetapp"))))
            self.assertFalse(wecom_rule.matches(make_probe(("wechat", "wechat"))))
            with mock.patch.object(
                desktop, "_read_proc_exe",
                side_effect=lambda pid: {
                    101: "/opt/UniWecom/RadiumWMPF/runtime/WeChatAppEx",
                    102: "/opt/wechat/RadiumWMPF/runtime/WeChatAppEx",
                }.get(pid),
            ):
                self.assertTrue(wecom_rule.matches(make_probe(("WeChatAppEx", "WeChatAppEx"), 101)))
                self.assertFalse(
                    wecom_rule.matches(make_probe(("WeChatAppEx", "WeChatAppEx"), 102))
                )
                self.assertFalse(
                    wecom_rule.matches(make_probe(("WeChatAppEx", "WeChatAppEx"), 103))
                )

            activate = ctrl_alt_2[0].commands[0].args[0]
            group_2 = fixture.manager.groups_map["2"]
            toscreen_calls = []
            group_2.toscreen = lambda: toscreen_calls.append("2")

            # Internal Qtile windows and non-focusable WeCom notification overlays are ignored.
            fixture.manager.windows_map[999] = type("Internal", (), {"name": "bar", "wid": 999})()
            toast = FakeWindow(fixture.manager, wid=200, group="2", name="企业微信")
            toast.get_wm_class = lambda: ("WeCom", "wecom")
            toast.hints = {"input": 0}
            toast.window.get_net_wm_state = lambda: [
                "_NET_WM_STATE_ABOVE", "_NET_WM_STATE_STAYS_ON_TOP",
            ]

            # 1. Cold start: shows group "2" first, spawns uniwecom once, debounces double-tap.
            with mock.patch.object(bindings.time, "monotonic", side_effect=[10.0, 10.5, 13.0]):
                activate(fixture.manager)
                activate(fixture.manager)
                self.assertEqual(toscreen_calls, ["2", "2"])
                self.assertEqual(
                    [event for event in fixture.manager.trace if event[0] == "spawn"],
                    [("spawn", "uniwecom")],
                )
                # After cooldown elapses with still no managed window (e.g. tray), spawns again.
                activate(fixture.manager)
                self.assertEqual(
                    [event for event in fixture.manager.trace if event[0] == "spawn"],
                    [("spawn", "uniwecom"), ("spawn", "uniwecom")],
                )

            # 2. Existing WeCom windows on another group migrate to group "2" and focus main window.
            fixture.manager.trace.clear()
            doc = FakeWindow(fixture.manager, wid=201, group="h", name="WeDriveMainWindow")
            doc.get_wm_class = lambda: ("WeCom", "wecom")
            main = FakeWindow(fixture.manager, wid=202, group="h", name="企业微信")
            main.get_wm_class = lambda: ("WeCom", "wecom")
            activate(fixture.manager)
            self.assertEqual(doc.group.name, "2")
            self.assertEqual(main.group.name, "2")
            self.assertIs(group_2.current_window, main)
            self.assertFalse(any(event[0] == "spawn" for event in fixture.manager.trace))

            # 3. Switching from another group ("h") to group "2" preserves active sub-window.
            fixture.manager.trace.clear()
            doc.focus()
            sent_events = []
            main.window.wid = main.wid
            main.window.send_event = lambda ev, mask=0: sent_events.append((ev, mask))
            fixture.manager.core.conn = SimpleNamespace(
                atoms={bindings._WECOM_NEXT_UNREAD_ATOM: 777},
                flush=mock.Mock(),
            )
            activate(fixture.manager)
            self.assertIs(group_2.current_window, doc)
            self.assertEqual(sent_events, [])
            self.assertFalse(any(event[0] == "spawn" for event in fixture.manager.trace))

            # 4. Already on group "2" with sub-window focused: returns focus to main window
            #    without jumping unread yet.
            fixture.manager.current_screen.set_group(group_2)
            doc.focus()
            activate(fixture.manager)
            self.assertIs(group_2.current_window, main)
            self.assertEqual(sent_events, [])

            # 5. Already on group "2" with main window focused: sends _AMOS_WECOM_NEXT_UNREAD
            #    ClientMessage directly to main window (no synthetic key events).
            activate(fixture.manager)
            self.assertEqual(len(sent_events), 1)
            msg_ev, msg_mask = sent_events[0]
            self.assertEqual(msg_ev.format, 32)
            self.assertEqual(msg_ev.window, main.window.wid)
            self.assertEqual(msg_ev.type, 777)
            self.assertEqual(
                list(msg_ev.data.data32), [bindings._WECOM_NEXT_UNREAD_MAGIC, 0, 0, 0, 0]
            )
            self.assertEqual(msg_mask, 0)
            fixture.manager.core.conn.flush.assert_called_once_with()
            self.assertEqual(desktop.WECOM_GROUP, "2")

    def test_wechat_ctrl_alt_3_workspace_rules_and_focus_or_spawn(self):
        with OfflineQtile() as fixture:
            config = fixture.load()
            fixture.manager.rebuild()
            bindings = fixture.module("bindings")
            desktop = fixture.module("desktop")

            # Group "3" uses per-workspace DesktopLayout for WeChat + mini-program windows.
            group_3_def = next(group for group in config.groups if group.name == "3")
            self.assertEqual(group_3_def.layout, "desktop")
            self.assertEqual([ly.name for ly in group_3_def.layouts], ["desktop"])

            # Ctrl+Alt+3 activates WeChat; Ctrl+Alt+Shift+3 moves windows to group "3".
            ctrl_alt_3 = [
                key for key in config.keys
                if key.key == "3" and set(key.modifiers) == {"control", "mod1"}
            ]
            self.assertEqual(len(ctrl_alt_3), 1)
            self.assertEqual(ctrl_alt_3[0].commands[0].name, "function")
            self.assertTrue(any(
                key.key == "3" and set(key.modifiers) == {"control", "mod1", "shift"}
                for key in config.keys
            ))

            # dgroups_app_rules routes WeChat and its WeChatAppEx (not WeCom's) to group "3".
            wechat_rule = next(rule for rule in config.dgroups_app_rules if rule.group == "3")

            def make_probe(classes, pid=0):
                probe = SimpleNamespace(
                    name="x", get_wm_class=lambda: classes, get_pid=lambda: pid,
                )
                probe.match = lambda m: m.compare(probe)
                return probe

            for classes in (("wechat", "wechat"), ("WeChat", "WeChat")):
                self.assertTrue(wechat_rule.matches(make_probe(classes)), classes)
            self.assertFalse(wechat_rule.matches(make_probe(("WeCom", "wecom"))))
            with mock.patch.object(
                desktop, "_read_proc_exe",
                side_effect=lambda pid: {
                    201: "/opt/wechat/RadiumWMPF/runtime/WeChatAppEx",
                    202: "/opt/UniWecom/RadiumWMPF/runtime/WeChatAppEx",
                }.get(pid),
            ):
                self.assertTrue(
                    wechat_rule.matches(make_probe(("WeChatAppEx", "WeChatAppEx"), 201))
                )
                self.assertFalse(
                    wechat_rule.matches(make_probe(("WeChatAppEx", "WeChatAppEx"), 202))
                )
                self.assertFalse(
                    wechat_rule.matches(make_probe(("WeChatAppEx", "WeChatAppEx"), 203))
                )

            activate = ctrl_alt_3[0].commands[0].args[0]
            group_3 = fixture.manager.groups_map["3"]
            toscreen_calls = []
            group_3.toscreen = lambda: toscreen_calls.append("3")

            # 1. Cold start: shows group "3", spawns wechat once, debounces double-tap.
            with mock.patch.object(bindings.time, "monotonic", side_effect=[20.0, 20.5, 23.0]):
                activate(fixture.manager)
                activate(fixture.manager)
                self.assertEqual(toscreen_calls, ["3", "3"])
                self.assertEqual(
                    [event for event in fixture.manager.trace if event[0] == "spawn"],
                    [("spawn", "wechat")],
                )
                activate(fixture.manager)
                self.assertEqual(
                    [event for event in fixture.manager.trace if event[0] == "spawn"],
                    [("spawn", "wechat"), ("spawn", "wechat")],
                )

            # 2. Existing WeChat windows migrate to group "3" and focus main window without
            #    touching WeCom windows.
            fixture.manager.trace.clear()
            wecom_win = FakeWindow(fixture.manager, wid=300, group="2", name="企业微信")
            wecom_win.get_wm_class = lambda: ("WeCom", "wecom")
            mp = FakeWindow(fixture.manager, wid=301, group="h", name="小程序")
            mp.get_wm_class = lambda: ("WeChatAppEx", "WeChatAppEx")
            mp.get_pid = lambda: 201
            main = FakeWindow(fixture.manager, wid=302, group="h", name="微信")
            main.get_wm_class = lambda: ("wechat", "wechat")
            with mock.patch.object(
                desktop, "_read_proc_exe",
                side_effect=lambda pid: (
                    "/opt/wechat/RadiumWMPF/runtime/WeChatAppEx" if pid == 201 else None
                ),
            ):
                activate(fixture.manager)
                self.assertEqual(wecom_win.group.name, "2")
                self.assertEqual(mp.group.name, "3")
                self.assertEqual(main.group.name, "3")
                self.assertIs(group_3.current_window, main)
                self.assertFalse(any(event[0] == "spawn" for event in fixture.manager.trace))

                # 3. Switching from another group ("h") to group "3" preserves active sub-window.
                fixture.manager.trace.clear()
                mp.focus()
                sent_events = []
                main.window.wid = main.wid
                main.window.send_event = lambda ev, mask=0: sent_events.append((ev, mask))
                fixture.manager.core.conn = SimpleNamespace(
                    atoms={bindings._WECHAT_NEXT_UNREAD_ATOM: 888},
                    flush=mock.Mock(),
                )
                activate(fixture.manager)
                self.assertIs(group_3.current_window, mp)
                self.assertEqual(sent_events, [])
                self.assertFalse(any(event[0] == "spawn" for event in fixture.manager.trace))

                # 4. Already on group "3" with mini-program focused: returns focus to main window
                #    without jumping unread yet.
                fixture.manager.current_screen.set_group(group_3)
                mp.focus()
                activate(fixture.manager)
                self.assertIs(group_3.current_window, main)
                self.assertEqual(sent_events, [])

                # 5. Already on group "3" with main window focused: sends _AMOS_WECHAT_NEXT_UNREAD
                #    ClientMessage directly to main window (no synthetic key events).
                activate(fixture.manager)
                self.assertEqual(len(sent_events), 1)
                msg_ev, msg_mask = sent_events[0]
                self.assertEqual(msg_ev.format, 32)
                self.assertEqual(msg_ev.window, main.window.wid)
                self.assertEqual(msg_ev.type, 888)
                self.assertEqual(
                    list(msg_ev.data.data32), [bindings._WECHAT_NEXT_UNREAD_MAGIC, 0, 0, 0, 0]
                )
                self.assertEqual(msg_mask, 0)
                fixture.manager.core.conn.flush.assert_called_once_with()
            self.assertEqual(desktop.WECHAT_GROUP, "3")

    def test_feishu_ctrl_alt_4_workspace_rules_and_focus_or_spawn(self):
        with OfflineQtile() as fixture:
            config = fixture.load()
            fixture.manager.rebuild()
            bindings = fixture.module("bindings")
            desktop = fixture.module("desktop")

            # Group "4" uses per-workspace DesktopLayout for Feishu suite.
            group_4_def = next(group for group in config.groups if group.name == "4")
            self.assertEqual(group_4_def.layout, "desktop")
            self.assertEqual([ly.name for ly in group_4_def.layouts], ["desktop"])
            self.assertEqual(desktop.workspace_meta_for("4")["name"], "飞书")

            # Ctrl+Alt+4 activates Feishu; Ctrl+Alt+Shift+4 moves windows to group "4".
            ctrl_alt_4 = [
                key for key in config.keys
                if key.key == "4" and set(key.modifiers) == {"control", "mod1"}
            ]
            self.assertEqual(len(ctrl_alt_4), 1)
            self.assertEqual(ctrl_alt_4[0].commands[0].name, "function")
            self.assertTrue(any(
                key.key == "4" and set(key.modifiers) == {"control", "mod1", "shift"}
                for key in config.keys
            ))

            # dgroups_app_rules routes Feishu classes and /opt/bytedance/feishu/ helpers to "4".
            feishu_rule = next(rule for rule in config.dgroups_app_rules if rule.group == "4")

            def make_probe(classes, pid=0):
                probe = SimpleNamespace(
                    name="x", get_wm_class=lambda: classes, get_pid=lambda: pid,
                )
                probe.match = lambda m: m.compare(probe)
                return probe

            for classes in (
                ("feishu", "Feishu"),
                ("bytedance-feishu", "Bytedance-feishu"),
                ("lark", "Lark"),
            ):
                self.assertTrue(feishu_rule.matches(make_probe(classes)), classes)
            self.assertFalse(feishu_rule.matches(make_probe(("WeCom", "wecom"))))
            self.assertFalse(feishu_rule.matches(make_probe(("wechat", "wechat"))))
            with mock.patch.object(
                desktop, "_read_proc_exe",
                side_effect=lambda pid: {
                    301: "/opt/bytedance/feishu/feishu",
                    302: "/opt/UniWecom/WeCom",
                }.get(pid),
            ):
                self.assertTrue(feishu_rule.matches(make_probe(("Helper", "Helper"), 301)))
                self.assertFalse(feishu_rule.matches(make_probe(("Helper", "Helper"), 302)))

            activate = ctrl_alt_4[0].commands[0].args[0]
            group_4 = fixture.manager.groups_map["4"]
            toscreen_calls = []
            group_4.toscreen = lambda: toscreen_calls.append("4")

            # 1. Cold start: shows group "4", spawns feishu once, debounces double-tap.
            with mock.patch.object(bindings.time, "monotonic", side_effect=[30.0, 30.5, 33.0]):
                activate(fixture.manager)
                activate(fixture.manager)
                self.assertEqual(toscreen_calls, ["4", "4"])
                self.assertEqual(
                    [event for event in fixture.manager.trace if event[0] == "spawn"],
                    [("spawn", "feishu")],
                )
                activate(fixture.manager)
                self.assertEqual(
                    [event for event in fixture.manager.trace if event[0] == "spawn"],
                    [("spawn", "feishu"), ("spawn", "feishu")],
                )

            # 2. Existing Feishu windows migrate to group "4" and focus primary main window.
            fixture.manager.trace.clear()
            main = FakeWindow(fixture.manager, wid=401, group="h", name="消息 - 飞书")
            main.get_wm_class = lambda: ("feishu", "Feishu")
            doc = FakeWindow(fixture.manager, wid=402, group="h", name="周报 - 飞书")
            doc.get_wm_class = lambda: ("feishu", "Feishu")
            activate(fixture.manager)
            self.assertEqual(main.group.name, "4")
            self.assertEqual(doc.group.name, "4")
            self.assertIs(group_4.current_window, main)
            self.assertEqual(
                desktop.resolve_dock_icon(main),
                "/usr/share/icons/hicolor/256x256/apps/feishu.png",
            )

            # 3. Switching from another group preserves active Feishu sub-window focus.
            doc.focus()
            fixture.manager.current_screen.set_group(fixture.manager.groups_map["h"])
            activate(fixture.manager)
            self.assertIs(group_4.current_window, doc)

            # 4. Already on group "4" with sub-window focused: jumps back to primary window.
            fixture.manager.current_screen.set_group(group_4)
            doc.focus()
            fixture.manager.trace.clear()
            activate(fixture.manager)
            self.assertIs(group_4.current_window, main)
            self.assertEqual(
                [event for event in fixture.manager.trace if event[0] == "spawn"],
                [],
            )

            # 5. Already on group "4" with primary window focused: spawns feishu-ctl next-unread.
            activate(fixture.manager)
            self.assertEqual(
                [event for event in fixture.manager.trace if event[0] == "spawn"],
                [("spawn", "feishu-ctl next-unread --wid 401")],
            )
            self.assertEqual(desktop.FEISHU_GROUP, "4")

    def test_feishu_primary_window_close_quits_app_while_secondary_only_closes_self(self):
        with OfflineQtile() as fixture:
            fixture.load()
            fixture.manager.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")
            from libqtile.backend.base import FloatStates
            from libqtile.core.manager import Qtile

            main = FakeWindow(fixture.manager, wid=501, group="4", name="飞书")
            main.get_wm_class = lambda: ("feishu", "Feishu")
            main.get_pid = lambda: 424242
            main._float_state = FloatStates.FLOATING
            main.width = 1600
            main.height = 900

            doc = FakeWindow(fixture.manager, wid=502, group="4", name="项目周报 - 飞书")
            doc.get_wm_class = lambda: ("feishu", "Feishu")
            doc.get_pid = lambda: 424242
            doc._float_state = FloatStates.MAXIMIZED
            doc.width = 3840
            doc.height = 2112

            other = FakeWindow(fixture.manager, wid=503, group="h", name="kitty")
            other.get_wm_class = lambda: ("kitty", "kitty")
            other.get_pid = lambda: 515151

            # Exact "飞书" title beats maximized secondary "项目周报 - 飞书".
            self.assertTrue(desktop.is_feishu_primary_window(main))
            self.assertFalse(desktop.is_feishu_primary_window(doc))
            self.assertFalse(desktop.is_feishu_primary_window(other))

            # 1. Secondary Feishu window kill() uses normal _amos_kill() and does NOT quit app.
            doc._amos_kill = mock.Mock()
            fixture.manager.trace.clear()
            patches.new_kill(doc)
            doc._amos_kill.assert_called_once()
            self.assertEqual(
                [ev for ev in fixture.manager.trace if ev[0] == "spawn"],
                [],
            )

            # 2. Non-Feishu window kill() uses normal _amos_kill().
            other._amos_kill = mock.Mock()
            patches.new_kill(other)
            other._amos_kill.assert_called_once()

            # 3. Primary Feishu window kill() triggers feishu-ctl quit --pid and deduplicates
            # against the subsequent unmanage() during shutdown.
            main._amos_kill = mock.Mock()
            fixture.manager.trace.clear()
            with (
                mock.patch.object(desktop.time, "monotonic", side_effect=[100.0, 100.2, 105.0]),
                mock.patch.object(
                    Qtile,
                    "_amos_unmanage",
                    side_effect=lambda mgr, wid: mgr.windows_map.pop(wid, None),
                    create=True,
                ),
            ):
                patches.new_kill(main)
                main._amos_kill.assert_not_called()
                self.assertEqual(
                    [ev for ev in fixture.manager.trace if ev[0] == "spawn"],
                    [("spawn", "feishu-ctl quit --pid 424242")],
                )
                # Subsequent unmanage within cooldown does NOT double-spawn quit.
                patches.new_unmanage(fixture.manager, main.wid)
                self.assertEqual(
                    [ev for ev in fixture.manager.trace if ev[0] == "spawn"],
                    [("spawn", "feishu-ctl quit --pid 424242")],
                )

                # 4. Direct CSD 'X' button (unmanage without kill) after cooldown quits Feishu.
                fixture.manager.windows_map[main.wid] = main
                fixture.manager.trace.clear()
                patches.new_unmanage(fixture.manager, main.wid)
                self.assertEqual(
                    [ev for ev in fixture.manager.trace if ev[0] == "spawn"],
                    [("spawn", "feishu-ctl quit --pid 424242")],
                )

            # 5. Unmanage during Qtile reload (reload_active=True) NEVER quits Feishu.
            fixture.manager.windows_map[main.wid] = main
            fixture.manager._amos_runtime["reload_active"] = True
            fixture.manager.trace.clear()
            with (
                mock.patch.object(desktop.time, "monotonic", return_value=200.0),
                mock.patch.object(
                    Qtile,
                    "_amos_unmanage",
                    side_effect=lambda mgr, wid: mgr.windows_map.pop(wid, None),
                    create=True,
                ),
            ):
                patches.new_unmanage(fixture.manager, main.wid)
                self.assertEqual(
                    [ev for ev in fixture.manager.trace if ev[0] == "spawn"],
                    [],
                )
            fixture.manager._amos_runtime["reload_active"] = False

    def test_esc_closes_focused_wecom_wechat_floating_popups_without_global_grab(self):
        with OfflineQtile() as fixture:
            config = fixture.load()
            fixture.manager.rebuild()
            desktop = fixture.module("desktop")
            runtime = fixture.module("runtime")
            mgr = fixture.manager

            # Bare Escape must never be statically grabbed in config.keys.
            self.assertFalse(any(
                key.key == "Escape" and not key.modifiers for key in config.keys
            ))

            # Wire minimal grab_key/ungrab_key/keys_map onto FakeQtile.
            mgr.keys_map = {}
            grab_log = []

            def fake_grab_key(key):
                grab_log.append(("grab", key.key, tuple(key.modifiers)))
                mgr.keys_map[(key.key, tuple(key.modifiers))] = key

            def fake_ungrab_key(key):
                grab_log.append(("ungrab", key.key, tuple(key.modifiers)))
                mgr.keys_map.pop((key.key, tuple(key.modifiers)))

            mgr.grab_key = fake_grab_key
            mgr.ungrab_key = fake_ungrab_key
            mgr.chord_stack = []

            def make_win(wid, name, classes, *, floating=False, hints=None, wm_type="normal",
                         fixed=False, transient=None, net_wm_state=()):
                win = FakeWindow(mgr, wid=wid, group="2", name=name)
                win.floating = floating
                win.get_wm_class = lambda: classes
                win.hints = dict(hints or {"input": 1})
                win.get_wm_type = lambda: wm_type
                win.has_fixed_size = lambda: fixed
                win.is_transient_for = lambda: transient
                win.window.get_net_wm_state = lambda: list(net_wm_state)
                win.kill = mock.Mock()
                return win

            main_wecom = make_win(401, "企业微信", ("WeCom", "wecom"), floating=False)
            second_wecom_standalone = make_win(402, "企业微信", ("WeCom", "wecom"), floating=True)
            wecom_transient = make_win(
                411, "转发", ("WeCom", "wecom"), floating=True, transient=401,
            )
            wecom_fixed_popup = make_win(
                412, "确认", ("WeCom", "wecom"), floating=True, fixed=True,
            )
            meeting_floated = make_win(
                403, "会议", ("libwemeet.so", "libwemeet.so"), floating=True, fixed=True,
            )
            copyq_floated = make_win(404, "copyq", ("copyq", "copyq"), floating=True, fixed=True)
            announcement = make_win(
                405, "群公告", ("WeCom", "wecom"), floating=True,
                # Qtile's floats_kept_above=True adds _NET_WM_STATE_ABOVE once floated;
                # Escape close must still recognize bounded dialogs after that.
                net_wm_state=["_NET_WM_STATE_ABOVE"],
                hints={
                    "input": 1, "flags": {"PMinSize", "PMaxSize"},
                    "min_width": 804, "min_height": 1204,
                    "max_width": 1120, "max_height": 1760,
                },
            )
            miniprogram = make_win(
                406, "小程序", ("com.tencent.wechatappex", "WeChatAppEx"), floating=True,
            )
            wechat_transient_dlg = make_win(
                407, "转发", ("wechat", "wechat"), floating=True, transient=408,
            )
            feishu_dlg = make_win(
                413, "飞书", ("feishu", "Feishu"), floating=True, fixed=True,
            )

            # Negative cases never grab Escape: main/standalone WeCom, meeting, copyq,
            # Feishu, WeChatAppEx, and all WeChat windows (handled natively by WeChat).
            mgr.current_screen.set_group(mgr.groups_map["2"])
            for win in (
                main_wecom, second_wecom_standalone, meeting_floated, copyq_floated,
                miniprogram, wechat_transient_dlg, feishu_dlg,
            ):
                self.assertFalse(desktop.is_esc_closable_popup(win), win.name)
                win.focus()
                runtime.client_focused(win)
                self.assertEqual(mgr.keys_map, {})
            main_wecom.floating = True
            self.assertFalse(desktop.is_esc_closable_popup(main_wecom))
            main_wecom.floating = False

            # Explicit small WeCom dialogs (transient & fixed-size) are Esc-closable,
            # while large standalone (>= 72% screen) or maximized dialogs are NOT.
            wecom_transient.width, wecom_transient.height = 960, 720
            wecom_fixed_popup.width, wecom_fixed_popup.height = 640, 480
            for subwin in (wecom_transient, wecom_fixed_popup):
                self.assertTrue(desktop.is_esc_closable_popup(subwin), subwin.name)
                subwin.focus()
                runtime.client_focused(subwin)
                self.assertIn(("Escape", ()), mgr.keys_map)
                mgr.keys_map[("Escape", ())].commands[0].args[0](mgr)
                subwin.kill.assert_called_once_with()
                runtime.window_killed(subwin)
                self.assertEqual(mgr.keys_map, {})
            grab_log.clear()

            # Focusing a bounded WeCom popup grabs Escape; firing it calls kill() cleanly.
            announcement.width, announcement.height = 960, 1280
            announcement.focus()
            runtime.client_focused(announcement)
            self.assertEqual(grab_log, [("grab", "Escape", ())])
            esc_key = mgr.keys_map[("Escape", ())]
            esc_key.commands[0].args[0](mgr)
            announcement.kill.assert_called_once_with()

            # Maximizing a bounded WeCom popup immediately makes it non-Esc-closable.
            announcement._float_state = desktop.FloatStates.MAXIMIZED
            runtime.sync_esc_close(mgr, window=announcement)
            self.assertEqual(mgr.keys_map, {})
            announcement._float_state = desktop.FloatStates.FLOATING
            runtime.sync_esc_close(mgr, window=announcement)
            self.assertIn(("Escape", ()), mgr.keys_map)

            # Killing the focused popup ungrabs Escape immediately even while current_window
            # still points to it (matching Qtile.unmanage hook order).
            runtime.window_killed(announcement)
            self.assertEqual(mgr.keys_map, {})
            self.assertEqual(grab_log[-1], ("ungrab", "Escape", ()))

            # Tiling (float_change) or switching to an empty group (setgroup) ungrabs immediately.
            wecom_dlg = make_win(414, "设置", ("WeCom", "wecom"), floating=True, wm_type="dialog")
            wecom_dlg.width, wecom_dlg.height = 800, 600
            wecom_dlg.focus()
            runtime.client_focused(wecom_dlg)
            self.assertIn(("Escape", ()), mgr.keys_map)
            wecom_dlg.floating = False
            runtime.sync_esc_close(mgr)
            self.assertEqual(mgr.keys_map, {})
            wecom_dlg.floating = True
            runtime.sync_esc_close(mgr)
            self.assertIn(("Escape", ()), mgr.keys_map)
            mgr.current_screen.set_group(mgr.groups_map["h"])
            runtime.sync_esc_close(mgr)
            self.assertEqual(mgr.keys_map, {})

            # Reload clears stale grab state and finish_reload re-grabs if popup stays focused.
            mgr.current_screen.set_group(mgr.groups_map["2"])
            announcement.focus()
            runtime.client_focused(announcement)
            runtime.capture_reload(mgr)
            mgr.keys_map.clear()
            runtime.finish_reload(mgr)
            self.assertIn(("Escape", ()), mgr.keys_map)

            # WeChat handles bare Escape natively across ALL windows (MainWindow layered Back
            # in libwechat_next_unread.so even when floating/maximized or title becomes "服务号",
            # plus native Qt sub-dialogs/preview); focusing WeChat releases any prior popup grab.
            wechat_login = make_win(390, "微信", ("wechat", "wechat"), floating=True)
            wechat_login.width, wechat_login.height = 560, 760
            wechat_main = make_win(408, "微信", ("wechat", "wechat"), floating=True)
            wechat_main.width, wechat_main.height = 3840, 2080
            wechat_main._float_state = desktop.FloatStates.MAXIMIZED
            # Maximized larger MainWindow beats an earlier lower-wid "微信" helper window.
            self.assertTrue(desktop.is_app_primary_window(wechat_main))
            self.assertFalse(desktop.is_app_primary_window(wechat_login))

            wechat_service_title = make_win(415, "服务号", ("wechat", "wechat"), floating=True)
            wechat_service_title.width, wechat_service_title.height = 3840, 2080
            wechat_preview = make_win(409, "图片和视频", ("wechat", "wechat"), floating=True)
            wechat_toast = make_win(
                410, "微信", ("wechat", "wechat"), floating=True,
                hints={"input": 0},
                net_wm_state=["_NET_WM_STATE_ABOVE", "_NET_WM_STATE_STAYS_ON_TOP"],
            )
            for w in (wechat_main, wechat_login, wechat_service_title, wechat_preview, wechat_toast):
                self.assertIsNone(desktop.esc_action_for_window(w), w.name)

            wechat_main.focus()
            runtime.client_focused(wechat_main)
            self.assertEqual(mgr.keys_map, {})
            wechat_main.kill.assert_not_called()

            # Switching between WeChat main, WeChat 服务号/preview, and WeCom main never grabs Escape.
            wechat_service_title.focus()
            runtime.client_focused(wechat_service_title)
            self.assertEqual(mgr.keys_map, {})
            wechat_preview.focus()
            runtime.client_focused(wechat_preview)
            self.assertEqual(mgr.keys_map, {})
            main_wecom.focus()
            runtime.client_focused(main_wecom)
            self.assertEqual(mgr.keys_map, {})

    def test_oversized_wmpf_popup_is_clamped_and_centered_while_portrait_applet_kept(self):
        with OfflineQtile() as fixture:
            fixture.load()
            fixture.manager.rebuild()
            desktop = fixture.module("desktop")
            runtime = fixture.module("runtime")
            mgr = fixture.manager
            screen = SimpleNamespace(x=0, y=0, width=3840, height=2160)

            # 1. Oversized flue_browser popup (3840x2160, min 880x1120) shrinks to 70%x85% centered.
            self.assertEqual(
                desktop.clamp_app_popup_geometry(
                    3840, 2160, screen, {"min_width": 880, "min_height": 1120},
                ),
                (576, 162, 2688, 1836),
            )
            # 2. Natural portrait mini-program (1436x1638) is untouched.
            self.assertIsNone(
                desktop.clamp_app_popup_geometry(
                    1436, 1638, screen, {"min_width": 1436, "min_height": 1638},
                )
            )
            # 3. Oversized WeCom blank-titled popup (persisted 3840x2160) also gets clamped.
            mgr.screens[0].width = 3840
            mgr.screens[0].height = 2160
            mgr.current_screen.set_group(mgr.groups_map["2"])
            wecom_oversized = FakeWindow(mgr, wid=500, group="2", name=" ")
            wecom_oversized.floating = True
            wecom_oversized.width = 3840
            wecom_oversized.height = 2160
            wecom_oversized.hints = {"min_width": 600, "min_height": 340}
            wecom_oversized.get_wm_class = lambda: ("WeCom", "wecom")
            wecom_oversized.set_position_floating = mock.Mock()
            wecom_oversized.set_size_floating = mock.Mock()
            runtime.after_window_created(wecom_oversized)
            wecom_oversized.set_position_floating.assert_called_once_with(576, 162)
            wecom_oversized.set_size_floating.assert_called_once_with(2688, 1836)

            # 3. On-screen after_window_created uses public floating geometry API.
            mgr.screens[0].width = 3840
            mgr.screens[0].height = 2160
            mgr.current_screen.set_group(mgr.groups_map["3"])
            flue = FakeWindow(mgr, wid=501, group="3", name="微信")
            flue.floating = True
            flue.width = 3840
            flue.height = 2160
            flue.hints = {"min_width": 880, "min_height": 1120}
            flue.get_wm_class = lambda: ("com.tencent.wechatappex", "WeChatAppEx")
            flue.set_position_floating = mock.Mock()
            flue.set_size_floating = mock.Mock()
            runtime.after_window_created(flue)
            flue.set_position_floating.assert_called_once_with(576, 162)
            flue.set_size_floating.assert_called_once_with(2688, 1836)

            # 4. Off-screen background group updates float geometry without calling tweak_float.
            mgr.current_screen.set_group(mgr.groups_map["h"])
            bg_flue = FakeWindow(mgr, wid=502, group="3", name="微信")
            bg_flue.floating = True
            bg_flue.width = 3840
            bg_flue.height = 2160
            bg_flue.hints = {"min_width": 880, "min_height": 1120}
            bg_flue.get_wm_class = lambda: ("com.tencent.wechatappex", "WeChatAppEx")
            bg_flue.set_position_floating = mock.Mock()
            bg_flue.set_size_floating = mock.Mock()
            runtime.after_window_created(bg_flue)
            bg_flue.set_position_floating.assert_not_called()
            bg_flue.set_size_floating.assert_not_called()
            self.assertEqual((bg_flue.float_x, bg_flue.float_y), (576, 162))
            self.assertEqual((bg_flue.width, bg_flue.height), (2688, 1836))
            self.assertEqual(bg_flue.group.name, "3")

    def test_app_overlays_cannot_steal_or_hold_focus(self):
        with OfflineQtile() as fixture:
            from libqtile.backend.x11.window import Window as X11Window, _Window
            from libqtile.group import _Group

            fixture.load()
            fixture.manager.rebuild()
            patches = fixture.module("patches")
            bindings = fixture.module("bindings")
            mgr = fixture.manager

            main = FakeWindow(mgr, wid=601, group="2", name="企业微信")
            main.get_wm_class = lambda: ("WeCom", "wecom")
            main.hints = {"input": 1}
            main.window.get_net_wm_state = lambda: []
            main.window.get_wm_type = lambda: "normal"
            main._can_steal_focus = True

            toast = FakeWindow(mgr, wid=602, group="2", name="企业微信")
            toast.floating = True
            toast.get_wm_class = lambda: ("WeCom", "wecom")
            toast.hints = {"input": 0}
            toast.window.get_net_wm_state = lambda: ["_NET_WM_STATE_STAYS_ON_TOP"]
            toast.window.get_wm_type = lambda: "utility"
            toast._can_steal_focus = True

            # 1. new_can_steal_focus rejects overlays but preserves normal windows & setter.
            _Window._amos_can_steal_focus = _Window.can_steal_focus
            x11_main = X11Window.__new__(X11Window)
            x11_main._can_steal_focus = True
            x11_main.hints = {"input": 1}
            x11_main.get_wm_class = lambda: ("WeCom", "wecom")
            x11_main.window = SimpleNamespace(
                get_net_wm_state=lambda: [],
                get_wm_type=lambda: "normal",
            )
            x11_toast = X11Window.__new__(X11Window)
            x11_toast._can_steal_focus = True
            x11_toast.hints = {"input": 0}
            x11_toast.get_wm_class = lambda: ("WeCom", "wecom")
            x11_toast.window = SimpleNamespace(
                get_net_wm_state=lambda: ["_NET_WM_STATE_STAYS_ON_TOP"],
                get_wm_type=lambda: "utility",
            )
            self.assertFalse(patches.new_can_steal_focus_get(x11_toast))
            self.assertTrue(patches.new_can_steal_focus_get(x11_main))
            patches.new_can_steal_focus_set(x11_main, False)
            self.assertFalse(patches.new_can_steal_focus_get(x11_main))
            patches.new_can_steal_focus_set(x11_main, True)
            self.assertTrue(patches.new_can_steal_focus_get(x11_main))

            # 2. new_focus never sends focus/WM_TAKE_FOCUS to an overlay.
            toast._amos_focus = mock.Mock()
            patches.new_focus(toast)
            toast._amos_focus.assert_not_called()

            # 3. group_focus keeps current non-overlay window when overlay requests focus,
            #    and falls back to primary window if current_window was removed.
            group_2 = mgr.groups_map["2"]
            group_2.current_window = main
            called = []
            _Group._amos_focus = lambda self, win=None, *a, **kw: called.append(win)
            group_2.qtile = mgr
            patches.group_focus(group_2, toast)
            self.assertEqual(called, [])

            group_2.current_window = toast
            patches.group_focus(group_2, toast)
            self.assertEqual(called, [main])

            # 4. Ctrl+Alt+2 repairs stale overlay current_window BEFORE group.toscreen().
            group_2.current_window = toast
            seen_before_toscreen = []
            group_2.toscreen = lambda: seen_before_toscreen.append(group_2.current_window)
            activate = bindings.focus_or_spawn_wecom().args[0]
            activate(mgr)
            self.assertEqual(seen_before_toscreen, [main])

    def test_per_workspace_desktop_layout_work_area_maximize_cycling_and_auto_float(self):
        import json
        import tempfile
        from libqtile.backend.base.window import FloatStates
        from libqtile.config import ScreenRect

        with OfflineQtile() as fixture:
            config = fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")
            runtime = fixture.module("runtime")

            # Screens use idempotent ResponsiveBottomGap (0 X11 bar windows; 80px on 4K, 40px on 1080p).
            self.assertIsNone(config.screens[0].top)
            self.assertIsInstance(config.screens[0].bottom, desktop.ResponsiveBottomGap)
            gap_4k = desktop.ResponsiveBottomGap(desktop.DESKTOP_DOCK_LOGICAL_HEIGHT)
            fake_4k = SimpleNamespace(x=0, y=0, dx=0, dy=0, width=3840, height=2160, dwidth=3840, dheight=2160, top=None, bottom=gap_4k, left=None, right=None)
            gap_4k._configure(mgr, fake_4k)
            self.assertEqual(gap_4k.size, desktop.DESKTOP_DOCK_RESERVE)
            self.assertEqual(gap_4k.fullsize, 80)
            gap_1080 = desktop.ResponsiveBottomGap(desktop.DESKTOP_DOCK_LOGICAL_HEIGHT)
            fake_1080 = SimpleNamespace(x=0, y=0, dx=0, dy=0, width=1920, height=1080, dwidth=1920, dheight=1080, top=None, bottom=gap_1080, left=None, right=None)
            gap_1080._configure(mgr, fake_1080)
            self.assertEqual(gap_1080.size, desktop.DESKTOP_DOCK_LOGICAL_HEIGHT)
            self.assertEqual(gap_1080.fullsize, 40)

            # Declarative per-workspace modes build distinct layout stacks.
            self.assertEqual([ly.name for ly in desktop.build_workspace_layouts("tiling")],
                             ["monadtall", "max"])
            self.assertEqual([ly.name for ly in desktop.build_workspace_layouts("max")],
                             ["max", "monadtall"])
            dl_stack = desktop.build_workspace_layouts("desktop")
            self.assertEqual([ly.name for ly in dl_stack], ["desktop"])
            self.assertEqual(dl_stack[0].bottom_reserve, 0)
            explicit_dl = desktop.DesktopLayout(bottom_reserve=desktop.DESKTOP_DOCK_RESERVE)
            self.assertEqual(
                explicit_dl.work_area(ScreenRect(0, 0, 3840, 2160)),
                ScreenRect(0, 0, 3840, 2160 - desktop.DESKTOP_DOCK_RESERVE),
            )
            # 1x (1080p) screen automatically scales reserve down to 40px logical taskbar height.
            self.assertEqual(
                explicit_dl.work_area(ScreenRect(0, 0, 1920, 1080)),
                ScreenRect(0, 0, 1920, 1080 - desktop.DESKTOP_DOCK_LOGICAL_HEIGHT),
            )

            # Attach DesktopLayout to group "2" and MonadTall-like layout to group "h".
            g2 = mgr.groups_map["2"]
            g2.layout = desktop.DesktopLayout(bottom_reserve=desktop.DESKTOP_DOCK_RESERVE).clone(g2)
            g2.floating_layout = config.floating_layout
            gh = mgr.groups_map["h"]
            gh.floating_layout = config.floating_layout
            mgr.screens[1].set_group(gh)
            mgr.screens[0].set_group(g2)

            # 1. Maximizing on a DesktopLayout group clamps height above effective reserve (40 on 1080p).
            class _DeskFakeWindow(FakeWindow):
                @property
                def minimized(self):
                    return self._float_state == FloatStates.MINIMIZED

                @minimized.setter
                def minimized(self, do_minimize):
                    if do_minimize:
                        if self._float_state != FloatStates.MINIMIZED:
                            self._reconfigure_floating(new_float_state=FloatStates.MINIMIZED)
                    elif self._float_state == FloatStates.MINIMIZED:
                        self.floating = False

            def bind_reconf(win):
                def _raw_reconf(x=None, y=None, w=None, h=None, new_float_state=FloatStates.FLOATING):
                    if new_float_state != FloatStates.MINIMIZED:
                        if x is not None:
                            win.x = x
                        if y is not None:
                            win.y = y
                        if w is not None:
                            win.width = w
                        if h is not None:
                            win.height = h
                    win._float_state = new_float_state
                    if new_float_state == FloatStates.MINIMIZED:
                        win.hidden = True
                win._float_state = FloatStates.FLOATING
                win._amos_reconfigure_floating = _raw_reconf
                win._reconfigure_floating = lambda *a, **kw: patches.new_reconfigure_floating(
                    win, *a, **kw
                )
                win._amos_restore_float_state = lambda: _raw_reconf(
                    win.base_x, win.base_y, win.base_width, win.base_height, FloatStates.FLOATING
                )
                win.restore_float_state = lambda: patches.new_restore_float_state(win)
                win.tweak_float = lambda x=None, y=None, w=None, h=None: _raw_reconf(
                    x=x, y=y, w=w, h=h, new_float_state=FloatStates.FLOATING
                )
                win.enable_floating = mock.Mock(
                    side_effect=lambda: _raw_reconf(new_float_state=FloatStates.FLOATING)
                )
                win.bring_to_front = mock.Mock()
                return win

            expected_max_h = 1080 - desktop.DESKTOP_DOCK_LOGICAL_HEIGHT
            wecom = bind_reconf(_DeskFakeWindow(mgr, wid=701, group="2", name="企业微信"))
            wecom.floating = True
            wecom.get_wm_class = lambda: ("WeCom", "wecom")
            wecom.get_wm_type = lambda: "normal"
            wecom.hints = {"input": 1, "min_width": 600, "min_height": 400}
            wecom._amos_update_state = mock.Mock()
            net_states = ["_NET_WM_STATE_MAXIMIZED_HORZ", "_NET_WM_STATE_MAXIMIZED_VERT"]
            wecom.window.get_net_wm_state = lambda: list(net_states)

            patches.new_update_state(wecom)
            self.assertTrue(wecom.maximized)
            self.assertEqual((wecom.width, wecom.height), (1920, expected_max_h))

            net_states.clear()
            patches.new_update_state(wecom)
            self.assertFalse(wecom.maximized)
            self.assertEqual((wecom.width, wecom.height), (777, 555))

            # Unmaximizing a window that started full-screen shrinks to a clean centered window
            # and never drops back to NOT_FLOATING.
            wecom.base_x, wecom.base_y, wecom.base_width, wecom.base_height = 0, 0, 1920, 1080
            wecom.saved_float_state = FloatStates.NOT_FLOATING
            wecom._float_state = FloatStates.MAXIMIZED
            wecom.maximized = False
            self.assertTrue(wecom.floating)
            self.assertLess(wecom.width, 1920)
            self.assertLess(wecom.height, expected_max_h)
            self.assertGreaterEqual(wecom.width, 600)
            self.assertGreaterEqual(wecom.height, 400)

            # 2. Focus raises floating windows on DesktopLayout groups.
            meeting = bind_reconf(_DeskFakeWindow(mgr, wid=702, group="2", name="企业微信会议"))
            meeting.floating = True
            meeting.get_wm_class = lambda: ("libwemeet.so", "libwemeet.so")
            meeting.get_wm_type = lambda: "normal"
            meeting.hints = {"input": 1, "min_width": 500, "min_height": 360}
            meeting._amos_focus = mock.Mock()
            patches.new_focus(meeting, warp=False)
            meeting.bring_to_front.assert_called_once_with()

            # 3. DesktopLayout.next() / previous() skips non-interactive toasts, includes pinned windows.
            toast = _DeskFakeWindow(mgr, wid=703, group="2", name="企业微信")
            toast.get_wm_class = lambda: ("WeCom", "wecom")
            toast.get_wm_type = lambda: "normal"
            toast.hints = {"input": 0}
            pinned_pip = _DeskFakeWindow(mgr, wid=705, group="2", name="会议画中画")
            pinned_pip.get_wm_class = lambda: ("libwemeet.so", "libwemeet.so")
            pinned_pip.get_wm_type = lambda: "normal"
            pinned_pip.hints = {"input": 1}
            pinned_pip.window.get_net_wm_state = lambda: ["_NET_WM_STATE_STAYS_ON_TOP"]
            g2.current_window = wecom
            g2.focus = mock.Mock(side_effect=lambda w, warp=True: setattr(g2, "current_window", w))
            g2.layout.next()
            self.assertIs(g2.current_window, meeting)
            g2.layout.previous()
            self.assertIs(g2.current_window, wecom)

            # 4. Cross-workspace auto-float / auto-unfloat on group_window_add.
            term = FakeWindow(mgr, wid=704, group="h", name="local")
            term.floating = False
            term.fullscreen = False
            term.get_wm_class = lambda: ("kitty", "kitty")
            term.get_wm_type = lambda: "normal"
            runtime.on_group_window_add(g2, term)
            self.assertTrue(getattr(term, "_amos_desktop_auto_float", False))
            term.floating = True
            runtime.on_group_window_add(gh, term)
            self.assertFalse(getattr(term, "_amos_desktop_auto_float", False))
            self.assertFalse(term.floating)

            # 5. Dock state builder includes pinned interactive windows, filters toasts, sets group_label,
            #    and resolves icons for WeChatAppEx / unknown-class windows without NameError.
            wmpf_win = _DeskFakeWindow(mgr, wid=706, group="2", name="小程序")
            wmpf_win.get_wm_class = lambda: ("com.tencent.wechatappex", "WeChatAppEx")
            wmpf_win.get_wm_type = lambda: "normal"
            wmpf_win.get_pid = lambda: 4242
            wmpf_win.hints = {"input": 1}
            misc_win = _DeskFakeWindow(mgr, wid=707, group="2", name="Terminal")
            misc_win.get_wm_class = lambda: ("kitty", "kitty")
            misc_win.get_wm_type = lambda: "normal"
            misc_win.get_pid = lambda: 4243
            misc_win.hints = {"input": 1}

            with mock.patch.object(
                desktop,
                "_read_proc_exe",
                side_effect=lambda pid: (
                    "/opt/wechat/RadiumWMPF/runtime/WeChatAppEx"
                    if pid == 4242 else "/usr/bin/kitty"
                ),
            ):
                dock_state = desktop.build_desktop_dock_state(mgr)
                self.assertEqual(len(dock_state["screens"]), 2)
                s0 = dock_state["screens"][0]
                self.assertTrue(s0["visible"])
                self.assertEqual(s0["group"], "2")
                self.assertEqual(s0["group_name"], "企业微信")
                self.assertEqual(s0["group_label"], "企业微信")
                self.assertEqual(s0["mode"], "desktop")
                self.assertEqual(s0["bottom_reserve"], desktop.DESKTOP_DOCK_LOGICAL_HEIGHT)
                self.assertEqual([w["wid"] for w in s0["windows"]], [701, 702, 705, 706, 707])
                self.assertTrue(s0["windows"][0]["focused"])
                # Global V1 bar is also visible on tiling workspaces with semantic name & icon.
                s1 = dock_state["screens"][1]
                self.assertTrue(s1["visible"])
                self.assertEqual(s1["group"], "h")
                self.assertEqual(s1["group_name"], "Home")
                self.assertEqual(s1["group_icon_kind"], "home")
                self.assertEqual(s1["mode"], "tiling")

                with tempfile.TemporaryDirectory() as tmp:
                    import socket as _socket
                    from libqtile.backend.base import Static as QtileStatic

                    dock_file = pathlib.Path(tmp) / "dock.json"
                    sock_file = pathlib.Path(tmp) / "dock.sock"
                    recv_sock = _socket.socket(_socket.AF_UNIX, _socket.SOCK_DGRAM)
                    recv_sock.bind(str(sock_file))
                    recv_sock.settimeout(1.0)
                    try:
                        # Synchronous Static dock hide/unhide prevents lingering remnants on fullscreen.
                        class _FakeStatic(QtileStatic):
                            wid = 9999
                            def bring_to_front(self): pass
                            def hide(self): self.hidden = True
                            def unhide(self): self.hidden = False
                            def kill(self): pass
                            def place(self, *a, **kw): pass

                        static_dock = object.__new__(_FakeStatic)
                        static_dock.name = "quickshell"
                        static_dock.screen = mgr.screens[0]
                        static_dock.hidden = False
                        static_dock.hide = mock.Mock(
                            side_effect=lambda: setattr(static_dock, "hidden", True)
                        )
                        static_dock.unhide = mock.Mock(
                            side_effect=lambda: setattr(static_dock, "hidden", False)
                        )
                        mgr.windows_map[9999] = static_dock

                        desktop.publish_desktop_dock(mgr, path=dock_file, socket_path=sock_file)
                        self.assertTrue(dock_file.exists())
                        loaded = json.loads(dock_file.read_text(encoding="utf-8"))
                        self.assertEqual(loaded, dock_state)
                        dgram = json.loads(recv_sock.recv(65536).decode("utf-8"))
                        self.assertEqual(dgram, dock_state)
                        static_dock.hide.assert_not_called()

                        # Fullscreen window on screen 0 hides Static bar synchronously.
                        wecom.fullscreen = True
                        desktop.publish_desktop_dock(mgr, path=dock_file, socket_path=sock_file)
                        static_dock.hide.assert_called_once_with()
                        self.assertTrue(static_dock.hidden)
                        dgram2 = json.loads(recv_sock.recv(65536).decode("utf-8"))
                        self.assertFalse(dgram2["screens"][0]["visible"])

                        # Exiting fullscreen unhides Static bar synchronously.
                        wecom.fullscreen = False
                        desktop.publish_desktop_dock(mgr, path=dock_file, socket_path=sock_file)
                        static_dock.unhide.assert_called_once_with()
                        self.assertFalse(static_dock.hidden)
                    finally:
                        mgr.windows_map.pop(9999, None)
                        recv_sock.close()

            # 6. _NET_WM_MOVERESIZE move + bottom-right resize respect min_size & work_area.
            mgr.core.grab_pointer = mock.Mock()
            mgr.core.ungrab_pointer = mock.Mock()
            meeting.x, meeting.y, meeting.width, meeting.height = 200, 100, 700, 500
            self.assertTrue(patches._start_desktop_moveresize(meeting, 900, 600, patches._MOVERESIZE_SIZE_BOTTOMRIGHT))
            mgr.core.grab_pointer.assert_called_once_with()
            patches._apply_desktop_moveresize_motion(mgr, 600, 300)
            self.assertEqual((meeting.width, meeting.height), (500, 360))  # clamped to min_width/min_height
            patches._apply_desktop_moveresize_motion(mgr, 1100, 2000)
            self.assertEqual(meeting.width, 900)
            self.assertEqual(meeting.height, expected_max_h - 100)  # clamped above bottom taskbar
            self.assertTrue(patches._cancel_desktop_moveresize(mgr))
            mgr.core.ungrab_pointer.assert_called_once_with()
            self.assertEqual((meeting.base_width, meeting.base_height), (900, expected_max_h - 100))

            # Dragging titlebar of a maximized window unmaximizes and starts move smoothly.
            meeting.maximized = True
            self.assertTrue(patches._start_desktop_moveresize(meeting, 960, 20, patches._MOVERESIZE_MOVE))
            self.assertFalse(meeting.maximized)
            patches._apply_desktop_moveresize_motion(mgr, 1060, 120)
            self.assertTrue(patches._cancel_desktop_moveresize(mgr))

            # 7. WM_CHANGE_STATE minimizes on DesktopLayout (despite auto_minimize=False) and restores floating.
            fake_atoms = {"_NET_WM_MOVERESIZE": 10, "WM_CHANGE_STATE": 11, "_NET_WM_STATE": 12}
            mgr.core.conn = SimpleNamespace(atoms=fake_atoms)
            meeting._amos_handle_ClientMessage = mock.Mock()
            ev_min = SimpleNamespace(type=11, data=SimpleNamespace(data32=[patches.IconicState, 0, 0, 0, 0]))
            patches.new_handle_ClientMessage(meeting, ev_min)
            self.assertTrue(meeting.minimized)
            ev_norm = SimpleNamespace(type=11, data=SimpleNamespace(data32=[patches.NormalState, 0, 0, 0, 0]))
            patches.new_handle_ClientMessage(meeting, ev_norm)
            self.assertFalse(meeting.minimized)
            self.assertTrue(meeting.floating)

            # 8. desktop_dock_action: activate (focus/minimize/restore-maximized), toggle_maximize, close.
            #    Also verify non-maximized minimize->restore transitions MINIMIZED->FLOATING even when
            #    enable_floating() is a no-op (exact Qtile 0.37 behavior), hands focus to next visible
            #    window, ignores EWMH maximized PropertyNotify while minimized, clamps drifted y=2072/92
            #    back into work_area, and keeps Static taskbar raised above desktop windows.
            self.assertEqual(
                desktop.clamp_desktop_window_geometry(0, 2072, 3840, 2068, ScreenRect(0, 0, 3840, 2068)),
                (0, 0, 3840, 2068),
            )
            self.assertEqual(
                desktop.clamp_desktop_window_geometry(0, 92, 3840, 2068, ScreenRect(0, 0, 3840, 2068)),
                (0, 0, 3840, 2068),
            )

            # Simulate real Qtile 0.37 enable_floating() being a no-op when _float_state == MINIMIZED.
            meeting.enable_floating = mock.Mock(
                side_effect=lambda: (
                    meeting._reconfigure_floating(new_float_state=FloatStates.FLOATING)
                    if meeting._float_state == FloatStates.NOT_FLOATING
                    else None
                )
            )
            meeting.x, meeting.y, meeting.width, meeting.height = 120, 80, 777, 555
            meeting.base_x, meeting.base_y, meeting.base_width, meeting.base_height = 120, 80, 777, 555
            meeting._float_state = FloatStates.FLOATING
            g2.current_window = wecom
            desktop.desktop_dock_action(mgr, "activate", 702)
            self.assertIs(g2.current_window, meeting)

            # Clicking focused non-maximized window minimizes it and hands focus to another visible window.
            desktop.desktop_dock_action(mgr, "activate", 702)
            self.assertTrue(meeting.minimized)
            self.assertIsNot(g2.current_window, meeting)

            # Clicking minimized non-maximized window restores _float_state == FLOATING cleanly!
            desktop.desktop_dock_action(mgr, "activate", 702)
            self.assertFalse(meeting.minimized)
            self.assertEqual(meeting._float_state, FloatStates.FLOATING)
            self.assertIs(g2.current_window, meeting)
            self.assertEqual((meeting.x, meeting.y, meeting.width, meeting.height), (120, 80, 777, 555))

            desktop.desktop_dock_action(mgr, "toggle_maximize", 702)
            self.assertTrue(meeting.maximized)
            self.assertEqual(meeting.height, expected_max_h)
            self.assertEqual((meeting.base_width, meeting.base_height), (777, 555))

            # Clicking focused maximized window minimizes it; PropertyNotify with MAXIMIZED atoms
            # must NOT un-minimize it; clicking again restores maximized & base_*.
            desktop.desktop_dock_action(mgr, "activate", 702)
            self.assertTrue(meeting.minimized)
            meeting._amos_update_state = mock.Mock()
            meeting.window.get_net_wm_state = lambda: [
                "_NET_WM_STATE_MAXIMIZED_HORZ", "_NET_WM_STATE_MAXIMIZED_VERT",
            ]
            patches.new_update_state(meeting)
            self.assertTrue(meeting.minimized)

            desktop.desktop_dock_action(mgr, "activate", 702)
            self.assertFalse(meeting.minimized)
            self.assertTrue(meeting.maximized)
            self.assertEqual((meeting.base_width, meeting.base_height), (777, 555))

            meeting.kill = mock.Mock()
            desktop.desktop_dock_action(mgr, "close", 702)
            meeting.kill.assert_called_once_with()

    def test_scratchpad_and_transient_floating_windows_are_completely_unaffected_in_desktop_groups(self):
        from libqtile.backend.base import Static as QtileStatic
        from libqtile.config import ScreenRect
        from libqtile.layout.floating import Floating

        with OfflineQtile() as fixture:
            config = fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")
            runtime = fixture.module("runtime")

            g2 = mgr.groups_map["2"]
            g2.layout = desktop.DesktopLayout(bottom_reserve=desktop.DESKTOP_DOCK_RESERVE).clone(g2)
            g2.floating_layout = config.floating_layout
            gh = mgr.groups_map["h"]
            mgr.screens[0].set_group(g2)

            # Bind scratchpad config (matches scratchpads.toml: tdesktop, chatgpt, bookmarks, etc.)
            scratchpad_group = SimpleNamespace(
                name="scratchpad",
                dropdowns={},
                _dropdownconfig={
                    dd.name: dd for dd in config.groups[0].dropdowns
                },
            )
            mgr.groups_map["scratchpad"] = scratchpad_group

            wecom = FakeWindow(mgr, wid=801, group="2", name="企业微信")
            wecom.floating = True
            wecom.get_wm_class = lambda: ("WeCom", "wecom")
            wecom.get_wm_type = lambda: "normal"
            wecom.hints = {"input": 1}

            shell_win = FakeWindow(mgr, wid=802, group="2", name="urxvt_scratchpad")
            shell_win.floating = True
            shell_win.x, shell_win.y, shell_win.width, shell_win.height = 0, 0, 1920, 2160
            shell_win.float_x, shell_win.float_y = 0, 0
            shell_win.get_wm_class = lambda: ("kitty", "kitty")
            shell_win.get_wm_type = lambda: "normal"
            shell_win.hints = {"input": 1}

            tg_win = FakeWindow(mgr, wid=803, group="2", name="Telegram")
            tg_win.floating = True
            tg_win.x, tg_win.y, tg_win.width, tg_win.height = 384, 216, 3072, 1836
            tg_win.float_x, tg_win.float_y = 384, 216
            tg_win.get_wm_class = lambda: ("TelegramDesktop", "TelegramDesktop")
            tg_win.get_wm_type = lambda: "normal"
            tg_win.hints = {"input": 1}
            scratchpad_group.dropdowns["tdesktop"] = SimpleNamespace(window=tg_win)

            copyq_win = FakeWindow(mgr, wid=804, group="2", name="CopyQ")
            copyq_win.floating = True
            copyq_win.get_wm_class = lambda: ("copyq", "copyq")
            copyq_win.get_wm_type = lambda: "normal"
            copyq_win.hints = {"input": 1}

            # 1. Exemption detection: scratchpad shell, dropdowns, and copyq are exempt; WeCom is not.
            self.assertFalse(desktop.is_exempt_floating_window(wecom))
            self.assertIsNotNone(desktop.get_desktop_layout(wecom))
            self.assertIsNotNone(desktop.get_desktop_layout(g2))
            for exempt in (shell_win, tg_win, copyq_win):
                self.assertTrue(desktop.is_exempt_floating_window(exempt), exempt.name)
                self.assertIsNone(desktop.get_desktop_layout(exempt), exempt.name)
                self.assertFalse(desktop.is_dock_visible_window(exempt), exempt.name)

            # 2. Dock state excludes scratchpads & copyq, keeping only workspace windows.
            dock_state = desktop.build_desktop_dock_state(mgr)
            self.assertEqual([w["wid"] for w in dock_state["screens"][0]["windows"]], [801])

            # 3. floating_configure preserves full 3840x2160 screen_rect & exact geometry for scratchpad shell.
            seen_rects = []
            with mock.patch.object(
                Floating,
                "_amos_configure",
                side_effect=lambda _self, win, rect: seen_rects.append((win.wid, rect)),
                create=True,
            ):
                full_rect = ScreenRect(0, 0, 3840, 2160)
                patches.floating_configure(config.floating_layout, shell_win, full_rect)
                patches.floating_configure(config.floating_layout, wecom, full_rect)
            self.assertEqual(seen_rects[0], (802, full_rect))
            self.assertEqual((shell_win.x, shell_win.y, shell_win.width, shell_win.height),
                             (0, 0, 1920, 2160))
            self.assertEqual(seen_rects[1], (801, ScreenRect(0, 0, 3840, 2160 - desktop.DESKTOP_DOCK_RESERVE)))

            # 4. on_group_window_add never marks scratchpad as auto-float or un-floats it on hide.
            shell_win.floating = False
            runtime.on_group_window_add(g2, shell_win)
            self.assertFalse(getattr(shell_win, "_amos_desktop_auto_float", False))
            shell_win.floating = True
            runtime.on_group_window_add(gh, shell_win)
            self.assertTrue(shell_win.floating)

            # 5. Focusing a scratchpad does NOT raise the bottom taskbar over it; and unhiding the
            #    taskbar while a scratchpad is focused keeps the scratchpad stacked ABOVE the taskbar.
            order = []

            class _FakeStatic(QtileStatic):
                wid = 9998
                def bring_to_front(self): order.append("dock")
                def hide(self): self.hidden = True
                def unhide(self): self.hidden = False
                def kill(self): pass
                def place(self, *a, **kw): pass

            static_dock = object.__new__(_FakeStatic)
            static_dock.name = "quickshell"
            static_dock.screen = mgr.screens[0]
            static_dock.hidden = False
            mgr.windows_map[9998] = static_dock
            try:
                shell_win._amos_focus = mock.Mock()
                shell_win.bring_to_front = mock.Mock(side_effect=lambda: order.append("shell"))
                patches.new_focus(shell_win, warp=False)
                self.assertEqual(order, [])  # taskbar was NOT raised over scratchpad

                # When switching back to g2 with shell_win focused, dock unhides then shell re-raises above it.
                static_dock.hidden = True
                g2.current_window = shell_win
                desktop._sync_static_dock_windows(mgr, dock_state)
                self.assertEqual(order, ["dock", "shell"])
            finally:
                mgr.windows_map.pop(9998, None)

    def test_desktop_layout_keeps_wecom_overlay_popups_above_main_and_dock(self):
        from libqtile.backend.base import Static as QtileStatic
        from libqtile.backend.base.window import FloatStates

        with OfflineQtile() as fixture:
            config = fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")

            g2 = mgr.groups_map["2"]
            g2.layout = desktop.DesktopLayout(bottom_reserve=0).clone(g2)
            g2.floating_layout = config.floating_layout
            mgr.screens[1].set_group(mgr.groups_map["h"])
            mgr.screens[0].set_group(g2)

            order = []

            class _FakeStatic(QtileStatic):
                wid = 9997

                def bring_to_front(self):
                    order.append("dock")

                def hide(self):
                    self.hidden = True

                def unhide(self):
                    self.hidden = False

                def kill(self):
                    pass

                def place(self, *a, **kw):
                    pass

            static_dock = object.__new__(_FakeStatic)
            static_dock.name = "quickshell"
            static_dock.screen = mgr.screens[0]
            static_dock.hidden = False
            mgr.windows_map[9997] = static_dock

            wecom = FakeWindow(mgr, wid=851, group="2", name="企业微信")
            wecom.floating = True
            wecom.get_wm_class = lambda: ("WeCom", "wecom")
            wecom.get_wm_type = lambda: "normal"
            wecom.hints = {"input": 1}
            wecom._amos_focus = mock.Mock()
            wecom.bring_to_front = mock.Mock(side_effect=lambda: order.append("wecom"))

            toast = FakeWindow(mgr, wid=852, group="2", name="企业微信")
            toast.floating = True
            toast.get_wm_class = lambda: ("WeCom", "wecom")
            toast.get_wm_type = lambda: "normal"
            toast.hints = {"input": 0}
            toast.window.get_net_wm_state = lambda: [
                "_NET_WM_STATE_ABOVE",
                "_NET_WM_STATE_STAYS_ON_TOP",
            ]
            toast.bring_to_front = mock.Mock(side_effect=lambda: order.append("toast"))

            shell_win = FakeWindow(mgr, wid=853, group="2", name="urxvt_scratchpad")
            shell_win.floating = True
            shell_win.kept_above = True
            shell_win.get_wm_class = lambda: ("kitty", "kitty")
            shell_win.get_wm_type = lambda: "normal"
            shell_win.hints = {"input": 1}
            shell_win.bring_to_front = mock.Mock(side_effect=lambda: order.append("shell"))

            try:
                # 1. Focusing WeCom main raises main, then dock, then toast, then exempt.
                g2.current_window = wecom
                patches.new_focus(wecom, warp=False)
                self.assertEqual(order, ["wecom", "dock", "toast", "shell"])

                # 2. Cycling windows on DesktopLayout also keeps toast above main and dock.
                order.clear()
                g2.focus = mock.Mock(
                    side_effect=lambda w, warp=True: setattr(g2, "current_window", w)
                )
                desktop.cycle_desktop_group(g2, "next")
                self.assertEqual(order, ["wecom", "dock", "toast", "shell"])

                # 3. Unhiding the Static dock keeps toast above dock and exempt above toast.
                order.clear()
                static_dock.hidden = True
                dock_state = desktop.build_desktop_dock_state(mgr)
                desktop._sync_static_dock_windows(mgr, dock_state)
                self.assertEqual(order, ["dock", "toast", "shell"])

                # 4. Hidden overlays and screens with a fullscreen window skip overlay raising.
                order.clear()
                toast.hidden = True
                patches.new_focus(wecom, warp=False)
                self.assertEqual(order, ["wecom", "dock", "shell"])

                order.clear()
                toast.hidden = False
                wecom._float_state = FloatStates.FULLSCREEN
                desktop.raise_static_docks(mgr)
                self.assertEqual(order, ["dock", "shell"])

                # 5. Even without a Static dock, overlays still re-raise above normal windows.
                order.clear()
                wecom._float_state = FloatStates.FLOATING
                mgr.windows_map.pop(9997, None)
                patches.new_focus(wecom, warp=False)
                self.assertEqual(order, ["wecom", "toast", "shell"])

                # 6. On a real Qtile manager, raise_window_below_dock stacks directly below the
                #    visible dock via ConfigureWindow(sibling, Below) without restacking the dock.
                order.clear()
                import xcffib.xproto as xproto

                mgr.windows_map[9997] = static_dock
                cfg_calls = []
                wecom.window.configure = mock.Mock(
                    side_effect=lambda **kw: cfg_calls.append(kw)
                )
                with mock.patch.object(desktop, "Qtile", type(mgr)):
                    desktop.raise_window_below_dock(mgr, wecom)
                self.assertEqual(
                    cfg_calls, [{"sibling": 9997, "stackmode": xproto.StackMode.Below}]
                )
                self.assertNotIn("dock", order)
                self.assertEqual(order, ["toast", "shell"])
            finally:
                mgr.windows_map.pop(9997, None)

    def test_dock_visibility_follows_ewmh_taskbar_rules(self):
        with OfflineQtile() as fixture:
            fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")

            g2 = mgr.groups_map["2"]
            mgr.screens[1].set_group(mgr.groups_map["h"])
            mgr.screens[0].set_group(g2)

            def make_win(wid, name, wm_class, wm_type="normal", states=(), hints=None, parent=None):
                win = FakeWindow(mgr, wid=wid, group="2", name=name)
                win.get_wm_class = lambda: wm_class
                win.get_wm_type = lambda: wm_type
                win.window.get_net_wm_state = lambda: list(states)
                win.hints = {} if hints is None else dict(hints)
                win.is_transient_for = lambda: parent
                return win

            # Shown: normal apps, omitted input hint (Chrome), standalone dialog, interactive PiP.
            meeting = make_win(861, "项目复盘", ("libwemeet.so", "libwemeet.so"), hints={"input": 1})
            chrome = make_win(862, "Docs", ("google-chrome", "Google-chrome"), hints={})
            standalone_dlg = make_win(863, "首选项", ("WeCom", "wecom"), wm_type="dialog")
            pinned_pip = make_win(
                864,
                "会议画中画",
                ("libwemeet.so", "libwemeet.so"),
                states=("_NET_WM_STATE_STAYS_ON_TOP",),
                hints={"input": 1},
            )

            # Hidden: utility (EmojiFloatWnd), toolbar/splash/notification, SKIP_TASKBAR,
            # non-focusable passive overlay (any app), and transient child dialog.
            emoji = make_win(
                865, "EmojiFloatWnd", ("libwemeet.so", "libwemeet.so"),
                wm_type="utility", hints={"input": 1},
            )
            toolbar = make_win(
                866, "Tools", ("gimp", "Gimp"), wm_type="toolbar", hints={"input": 1},
            )
            splash = make_win(867, "Loading", ("app", "App"), wm_type="splash", hints={"input": 1})
            skip_tb = make_win(
                868, "Mini", ("app", "App"),
                states=("_NET_WM_STATE_SKIP_TASKBAR",), hints={"input": 1},
            )
            passive_osd = make_win(869, "OSD", ("osd", "OSD"), hints={"input": 0})
            child_dlg = make_win(
                870, "保存文件", ("google-chrome", "Google-chrome"),
                wm_type="dialog", hints={"input": 1}, parent=chrome,
            )

            for shown in (meeting, chrome, standalone_dlg, pinned_pip):
                self.assertTrue(desktop.is_dock_visible_window(shown), shown.name)
            for hidden in (emoji, toolbar, splash, skip_tb, passive_osd, child_dlg):
                self.assertFalse(desktop.is_dock_visible_window(hidden), hidden.name)

            # EmojiFloatWnd stays matched as part of the WeCom/meeting suite (not map-blocked).
            self.assertTrue(desktop.WECOM_MATCH.compare(emoji))

            # Focusing a transient child dialog keeps its parent taskbar button focused.
            g2.current_window = child_dlg
            dock_state = desktop.build_desktop_dock_state(mgr)
            entries = dock_state["screens"][0]["windows"]
            self.assertEqual([w["wid"] for w in entries], [861, 862, 863, 864])
            focused_wids = [w["wid"] for w in entries if w["focused"]]
            self.assertEqual(focused_wids, [862])

    def test_ewmh_win11_alttab_integration_no_key_conflict_skip_taskbar_and_restore(self):
        from libqtile.backend.base.window import FloatStates

        with OfflineQtile() as fixture:
            config = fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")

            # 1. Qtile leaves Alt+Tab / Alt+Shift+Tab unbound for native win11-alttab daemon.
            alt_tabs = [
                (tuple(sorted(k.modifiers)), k.key)
                for k in config.keys
                if k.key == "Tab" and "mod1" in k.modifiers
            ]
            self.assertEqual(alt_tabs, [])

            # 2. sync_skip_taskbar_hint tags non-standard windows with _NET_WM_STATE_SKIP_TASKBAR.
            skip_atom = 4242
            active_atom = 9001
            mgr.core.conn = SimpleNamespace(
                atoms={
                    "_NET_WM_STATE_SKIP_TASKBAR": skip_atom,
                    "_NET_ACTIVE_WINDOW": active_atom,
                },
                flush=mock.Mock(),
            )

            def make_win(wid, name, wm_class, wm_type="normal", hints=None, parent=None):
                win = FakeWindow(mgr, wid=wid, group="2", name=name)
                win.get_wm_class = lambda: wm_class
                win.get_wm_type = lambda: wm_type
                win.hints = {"input": 1} if hints is None else dict(hints)
                win.is_transient_for = lambda: parent
                win._props = {"_NET_WM_STATE": []}
                win.window.get_property = lambda prop, *_a, **_kw: list(win._props.get(prop, []))
                win.window.set_property = (
                    lambda prop, vals: win._props.__setitem__(prop, list(vals))
                )
                win.bring_to_front = mock.Mock()
                win.enable_floating = mock.Mock()
                win._reconfigure_floating = mock.Mock(
                    side_effect=lambda *a, new_float_state=FloatStates.FLOATING, **kw: (
                        setattr(win, "_float_state", new_float_state),
                        setattr(win, "minimized", new_float_state == FloatStates.MINIMIZED),
                        setattr(win, "hidden", new_float_state == FloatStates.MINIMIZED),
                    )
                )
                return win

            g2 = mgr.groups_map["2"]
            g2.focus = mock.Mock(side_effect=lambda w, warp=True: setattr(g2, "current_window", w))
            mgr.screens[1].set_group(mgr.groups_map["h"])
            mgr.screens[0].set_group(g2)

            wecom = make_win(901, "企业微信", ("WeCom", "wecom"))
            meeting = make_win(902, "项目复盘", ("libwemeet.so", "libwemeet.so"))
            meeting._float_state = FloatStates.MINIMIZED
            meeting.minimized = True
            meeting.hidden = True
            emoji = make_win(
                903, "EmojiFloatWnd", ("libwemeet.so", "libwemeet.so"), wm_type="utility"
            )
            toast = make_win(904, "Toast", ("WeCom", "wecom"), hints={"input": 0})
            child_dlg = make_win(905, "保存", ("WeCom", "wecom"), wm_type="dialog", parent=wecom)

            self.assertFalse(desktop.sync_skip_taskbar_hint(wecom))
            self.assertNotIn(skip_atom, wecom._props["_NET_WM_STATE"])
            for aux in (emoji, toast, child_dlg):
                self.assertTrue(desktop.sync_skip_taskbar_hint(aux), aux.name)
                self.assertIn(skip_atom, aux._props["_NET_WM_STATE"], aux.name)
                # Idempotent on repeated calls.
                self.assertFalse(desktop.sync_skip_taskbar_hint(aux), aux.name)

            # 3. EWMH _NET_ACTIVE_WINDOW with source=2 (from alttab) restores minimized window.
            ev = SimpleNamespace(
                type=active_atom,
                data=SimpleNamespace(data32=[2, 0, 0, 0, 0]),
            )
            meeting._amos_handle_ClientMessage = mock.Mock()
            patches.new_handle_ClientMessage(meeting, ev)
            self.assertFalse(meeting.minimized)
            self.assertFalse(meeting.hidden)
            self.assertIs(g2.current_window, meeting)
            meeting._amos_handle_ClientMessage.assert_not_called()

    def test_urgent_state_sync_and_dock_clearing(self):
        from libqtile import hook
        from libqtile.backend.x11.window import _Window

        with OfflineQtile() as fixture:
            fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")

            orig_urgent = getattr(_Window, "_amos_urgent", _Window.urgent)

            class _FakeConn:
                atoms = {"_NET_WM_STATE_DEMANDS_ATTENTION": 77, "_NET_WM_STATE_ABOVE": 55}

            class _FakeXWin:
                def __init__(self, state):
                    self.state = list(state)
                    self.set_calls = 0

                def get_property(self, prop, _ptype, unpack=int):
                    return list(self.state) if prop == "_NET_WM_STATE" else []

                def set_property(self, prop, value):
                    if prop == "_NET_WM_STATE":
                        self.state = list(value)
                        self.set_calls += 1

            class _FakeX11Win:
                def __init__(self, qtile_mgr, state=()):
                    self.qtile = qtile_mgr
                    self.window = _FakeXWin(state)
                    self.hints = {"urgent": False}
                    self._demands_attention = False
                    self.minimized = False
                    self.hidden = False

                urgent = patches.new_urgent

            fake_mgr = SimpleNamespace(
                current_window=None,
                core=SimpleNamespace(conn=_FakeConn()),
            )
            win = _FakeX11Win(fake_mgr, state=[55, 77])

            fired = []
            with mock.patch.object(_Window, "_amos_urgent", orig_urgent, create=True), \
                 mock.patch.object(hook, "fire", side_effect=lambda name, *a: fired.append((name, a))):
                # 1. Unfocused window: False -> True and True -> False both fire client_urgent_hint_changed;
                #    redundant writes do not spam hooks.
                win.urgent = True
                win.urgent = True
                self.assertTrue(win.urgent)
                self.assertEqual(fired, [("client_urgent_hint_changed", (win,))])

                win.urgent = False
                win.urgent = False
                self.assertFalse(win.urgent)
                self.assertEqual(len(fired), 2)

                # 2. Actively focused window refuses urgent=True and strips DEMANDS_ATTENTION atom.
                fired.clear()
                fake_mgr.current_window = win
                win.window.state = [55, 77]
                win.urgent = True
                self.assertFalse(win.urgent)
                self.assertEqual(win.window.state, [55])
                self.assertEqual(fired, [])

                # 3. Minimized current_window is still allowed to become urgent.
                win.minimized = True
                win.urgent = True
                self.assertTrue(win.urgent)
                self.assertEqual(fired, [("client_urgent_hint_changed", (win,))])
                win.minimized = False
                win.urgent = False
                fired.clear()

                # 4. new_update_hints clears _demands_attention when WM_HINTS UrgencyHint transitions
                #    True -> False, but preserves _demands_attention on unrelated WM_NORMAL_HINTS updates.
                fake_mgr.current_window = None
                win.window.state = [55, 77]
                win._demands_attention = True
                win.hints["urgent"] = False
                win._amos_update_hints = lambda: None
                patches.new_update_hints(win)
                self.assertTrue(win.urgent)
                self.assertEqual(win.window.state, [55, 77])

                win.hints["urgent"] = True

                def clear_hint():
                    win.hints["urgent"] = False

                win._amos_update_hints = clear_hint
                patches.new_update_hints(win)
                self.assertFalse(win.urgent)
                self.assertEqual(win.window.state, [55])
                self.assertEqual(fired, [("client_urgent_hint_changed", (win,))])

            # 5. build_desktop_dock_state suppresses urgent on the actively focused window (no 1-frame flash)
            #    while preserving urgent on unfocused windows.
            class _UrgentFakeWindow(FakeWindow):
                urgent = False

            g2 = mgr.groups_map["2"]
            mgr.screens[0].group = g2
            focused_wecom = _UrgentFakeWindow(mgr, wid=901, group="2", name="企业微信")
            focused_wecom.get_wm_class = lambda: ("WeCom", "wecom")
            focused_wecom.urgent = True
            focused_wecom.minimized = False
            unfocused_wechat = _UrgentFakeWindow(mgr, wid=902, group="2", name="微信")
            unfocused_wechat.get_wm_class = lambda: ("wechat", "wechat")
            unfocused_wechat.urgent = True
            unfocused_wechat.minimized = False
            g2.windows = [focused_wecom, unfocused_wechat]
            g2.current_window = focused_wecom
            mgr.windows_map[901] = focused_wecom
            mgr.windows_map[902] = unfocused_wechat
            try:
                dock_state = desktop.build_desktop_dock_state(mgr)
                by_wid = {w["wid"]: w for w in dock_state["screens"][0]["windows"]}
                self.assertTrue(by_wid[901]["focused"])
                self.assertFalse(by_wid[901]["urgent"])
                self.assertFalse(by_wid[902]["focused"])
                self.assertTrue(by_wid[902]["urgent"])
            finally:
                mgr.windows_map.pop(901, None)
                mgr.windows_map.pop(902, None)

    def test_tray_activation_token_honors_sni_click_and_blocks_background_theft(self):
        with OfflineQtile() as fixture:
            fixture.load()
            fixture.manager.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")
            mgr = fixture.manager

            gh = mgr.groups_map["h"]
            g2 = mgr.groups_map["2"]
            g2.focus = mock.Mock(side_effect=lambda w, warp=True: setattr(g2, "current_window", w))
            mgr.screens[0].set_group(gh)
            if len(mgr.screens) > 1:
                mgr.screens[1].set_group(mgr.groups_map["f"])
            mgr.current_screen = mgr.screens[0]

            wecom = FakeWindow(mgr, wid=951, group="2", name="企业微信")
            wecom.floating = True
            wecom.get_wm_class = lambda: ("WeCom", "wecom")
            wecom._amos_handle_ClientMessage = mock.Mock()
            mgr.windows_map[951] = wecom

            mgr.core.conn = SimpleNamespace(
                atoms={"_NET_ACTIVE_WINDOW": 99, "_NET_WM_MOVERESIZE": 10, "WM_CHANGE_STATE": 11, "_NET_WM_STATE": 12},
                flush=mock.Mock(),
            )
            ev_active = SimpleNamespace(type=99, data=SimpleNamespace(data32=[1, 0, 0, 0, 0]))

            # 1. Unprompted background _NET_ACTIVE_WINDOW (source=1) does NOT switch groups;
            #    it delegates to native Qtile urgent handling and records blocked activation.
            patches.new_handle_ClientMessage(wecom, ev_active)
            self.assertIs(mgr.screens[0].group, gh)
            wecom._amos_handle_ClientMessage.assert_called_once_with(ev_active)

            # 2. If arm_activation arrives right after (within 150ms race window), it activates immediately.
            res = desktop.desktop_dock_action(mgr, "arm_activation", 0)
            self.assertTrue(res["ok"])
            self.assertEqual(res.get("activated"), 951)
            self.assertIs(mgr.screens[0].group, g2)
            self.assertIs(g2.current_window, wecom)

            # 3. Normal order: arm_activation -> _NET_ACTIVE_WINDOW switches group and consumes token (single-use).
            mgr.screens[0].set_group(gh)
            wecom._amos_handle_ClientMessage.reset_mock()
            desktop.desktop_dock_action(mgr, "arm_activation", 0)
            patches.new_handle_ClientMessage(wecom, ev_active)
            self.assertIs(mgr.screens[0].group, g2)
            self.assertIs(g2.current_window, wecom)
            wecom._amos_handle_ClientMessage.assert_not_called()

            # 4. Token was consumed — a subsequent unprompted request is blocked again.
            mgr.screens[0].set_group(gh)
            patches.new_handle_ClientMessage(wecom, ev_active)
            self.assertIs(mgr.screens[0].group, gh)
            wecom._amos_handle_ClientMessage.assert_called_once_with(ev_active)

            # 5. activate_sni_pid bridges Qt5 QXcbWindow::requestActivateWindow() skipping
            #    _NET_ACTIVE_WINDOW on unmapped (off-screen) windows via generic PID matching.
            wecom.get_pid = lambda: 762237
            mgr.screens[0].set_group(gh)
            res = desktop.desktop_dock_action(mgr, "activate_sni_pid", 762237)
            self.assertTrue(res["ok"])
            self.assertEqual(res.get("activated"), 951)
            self.assertIs(mgr.screens[0].group, g2)
            self.assertIs(g2.current_window, wecom)

            # 6. Unknown PID (e.g. closed-to-tray app with 0 windows) falls back to arming token,
            #    which is then consumed by ConfigureRequest(StackMode=Above).
            import xcffib.xproto as xp
            mgr.screens[0].set_group(gh)
            res_unknown = desktop.desktop_dock_action(mgr, "activate_sni_pid", 999999)
            self.assertEqual(res_unknown, {"ok": True, "action": "arm_activation"})
            ev_raise = SimpleNamespace(
                value_mask=xp.ConfigWindow.StackMode,
                stack_mode=xp.StackMode.Above,
                x=0, y=0, width=100, height=100,
            )
            patches.new_handle_ConfigureRequest(wecom, ev_raise)
            self.assertIs(mgr.screens[0].group, g2)
            self.assertIs(g2.current_window, wecom)

            # 7. Unscoped or different-PID tray token must NOT wake a hidden ScratchPad window (e.g. iOA),
            #    while a matching-PID SNI click may still wake it.
            sp = mgr.groups_map["scratchpad"]
            ioa = FakeWindow(mgr, wid=952, group="scratchpad", name="iOA")
            ioa.floating = True
            ioa.get_wm_class = lambda: ("iOALinux", "iOALinux")
            ioa.get_pid = lambda: 424242
            ioa.activate = mock.Mock(return_value=True)
            ioa._amos_handle_ConfigureRequest = mock.Mock()
            mgr.windows_map[952] = ioa

            mgr.screens[0].set_group(gh)
            # Another app's tray click arms token with PID 999999.
            desktop.desktop_dock_action(mgr, "activate_sni_pid", 999999)
            patches.new_handle_ConfigureRequest(ioa, ev_raise)
            ioa.activate.assert_not_called()
            # Generic arm_activation (no PID) also does not wake a hidden ScratchPad window.
            desktop.desktop_dock_action(mgr, "arm_activation", 0)
            patches.new_handle_ConfigureRequest(ioa, ev_raise)
            ioa.activate.assert_not_called()
            # Clicking iOA's own SNI icon (matching PID) does allow it to consume the token.
            desktop.desktop_dock_action(mgr, "activate_sni_pid", 424242)
            patches.new_handle_ConfigureRequest(ioa, ev_raise)
            ioa.activate.assert_called_once()

    def test_wecom_offscreen_restore_and_override_redirect_popups_do_not_leak_workspaces(self):
        with OfflineQtile() as fixture:
            fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")
            runtime = fixture.module("runtime")
            from libqtile.backend.x11.window import NormalState

            g2 = mgr.groups_map["2"]
            gf = mgr.groups_map["f"]
            mgr.screens[0].set_group(g2)
            if len(mgr.screens) > 1:
                mgr.screens[1].set_group(mgr.groups_map["h"])
            mgr.current_screen = mgr.screens[0]

            # 1. WM_CHANGE_STATE(NormalState) on an off-screen DesktopLayout window must NOT unhide or raise it.
            g2.layout = desktop.DesktopLayout(bottom_reserve=0).clone(g2)
            popup = FakeWindow(mgr, wid=961, group="2", name="群公告")
            popup.floating = True
            from libqtile.backend.base.window import FloatStates
            popup._float_state = FloatStates.MINIMIZED
            popup.hidden = True
            popup.get_wm_class = lambda: ("WeCom", "wecom")
            popup.unhide = mock.Mock(side_effect=lambda: setattr(popup, "hidden", False))
            popup.bring_to_front = mock.Mock()
            popup._amos_handle_ClientMessage = mock.Mock()
            g2.focus = mock.Mock()
            mgr.windows_map[961] = popup

            # Switch away from group "2" to group "f".
            mgr.screens[0].set_group(gf)
            self.assertIsNone(g2.screen)

            mgr.core.conn = SimpleNamespace(
                atoms={
                    "_NET_ACTIVE_WINDOW": 99,
                    "_NET_WM_MOVERESIZE": 10,
                    "WM_CHANGE_STATE": 11,
                    "_NET_WM_STATE": 12,
                },
                flush=mock.Mock(),
            )
            ev_normal = SimpleNamespace(type=11, data=SimpleNamespace(data32=[NormalState, 0, 0, 0, 0]))
            patches.new_handle_ClientMessage(popup, ev_normal)
            self.assertFalse(popup.minimized)
            self.assertTrue(popup.hidden)
            popup.unhide.assert_not_called()
            popup.bring_to_front.assert_not_called()
            g2.focus.assert_not_called()

            # 2. Non-tooltip override-redirect WeCom popup (e.g. Qt::Popup / utility) is swept on hide/setgroup,
            #    while dunst/system notifications remain untouched.
            import xcffib.xproto as xp
            unmapped = []
            raised_huds = []
            xwin_props = {
                0x4801749: {
                    "_NET_WM_WINDOW_TYPE": [20],  # _NET_WM_WINDOW_TYPE_UTILITY
                    "WM_CLASS": "WeCom\0wecom",
                    "_NET_WM_PID": [6646],
                },
                0x7000002: {
                    "_NET_WM_WINDOW_TYPE": [21],  # _NET_WM_WINDOW_TYPE_NOTIFICATION
                    "WM_CLASS": "WeCom\0wecom",
                    "_NET_WM_PID": [6646],
                },
                0x8C02F5D: {
                    "_NET_WM_WINDOW_TYPE": [20],  # _NET_WM_WINDOW_TYPE_UTILITY (screen-share bar)
                    "WM_CLASS": "libwemeet.so\0libwemeet.so",
                    "_NET_WM_PID": [2022907],
                },
                0x8C02F5F: {
                    "_NET_WM_WINDOW_TYPE": [24],  # _NET_WM_WINDOW_TYPE_NORMAL (screen-share border)
                    "WM_CLASS": "libwemeet.so\0libwemeet.so",
                    "_NET_WM_PID": [2022907],
                },
                0x8C02F61: {
                    "_NET_WM_WINDOW_TYPE": [11],  # _NET_WM_WINDOW_TYPE_TOOLTIP (real hover tooltip)
                    "WM_CLASS": "libwemeet.so\0libwemeet.so",
                    "_NET_WM_PID": [2022907],
                },
                0x8C02F63: {
                    "_NET_WM_WINDOW_TYPE": [25],  # _NET_WM_WINDOW_TYPE_POPUP_MENU (ephemeral menu)
                    "WM_CLASS": "libwemeet.so\0libwemeet.so",
                    "_NET_WM_PID": [2022907],
                },
                popup.wid: {"_NET_WM_PID": [6646]},
            }
            xwin_attrs = {
                0x4801749: SimpleNamespace(override_redirect=True, map_state=xp.MapState.Viewable),
                0x7000002: SimpleNamespace(override_redirect=True, map_state=xp.MapState.Viewable),
                0x8C02F5D: SimpleNamespace(override_redirect=True, map_state=xp.MapState.Viewable),
                0x8C02F5F: SimpleNamespace(override_redirect=True, map_state=xp.MapState.Viewable),
                0x8C02F61: SimpleNamespace(override_redirect=True, map_state=xp.MapState.Viewable),
                0x8C02F63: SimpleNamespace(override_redirect=True, map_state=xp.MapState.Viewable),
            }

            class FakeXWin:
                def __init__(self, conn, wid):
                    self.conn = conn
                    self.wid = wid

                def get_property(self, prop, prop_type=None, unpack=None):
                    val = xwin_props.get(self.wid, {}).get(prop)
                    if val is None:
                        return [] if unpack is int else None
                    return val

                def get_attributes(self):
                    return xwin_attrs.get(self.wid)

                def unmap(self):
                    unmapped.append(self.wid)

                def configure(self, **kwargs):
                    raised_huds.append((self.wid, kwargs.get("stackmode")))

            raw = SimpleNamespace(
                core=SimpleNamespace(
                    QueryTree=lambda _r: SimpleNamespace(
                        reply=lambda: SimpleNamespace(children=list(xwin_attrs.keys()))
                    ),
                    UnmapWindowUnchecked=lambda wid: unmapped.append(wid),
                ),
                get_setup=lambda: SimpleNamespace(resource_id_mask=0x1FFFFF),
            )
            conn = SimpleNamespace(
                atoms={
                    "_NET_WM_WINDOW_TYPE": 10,
                    "_NET_WM_WINDOW_TYPE_TOOLTIP": 11,
                    "_NET_WM_WINDOW_TYPE_UTILITY": 20,
                    "_NET_WM_WINDOW_TYPE_NOTIFICATION": 21,
                    "_NET_WM_WINDOW_TYPE_DOCK": 22,
                    "_NET_WM_WINDOW_TYPE_DESKTOP": 23,
                    "_NET_WM_WINDOW_TYPE_NORMAL": 24,
                    "_NET_WM_WINDOW_TYPE_POPUP_MENU": 25,
                    "WM_TRANSIENT_FOR": 14,
                    "WM_CLIENT_LEADER": 15,
                    "_NET_WM_PID": 16,
                    "WM_CLIENT_MACHINE": 17,
                    "WM_CLASS": 18,
                },
                conn=raw,
            )
            popup.window = FakeXWin(conn, popup.wid)
            meeting_win = FakeWindow(mgr, wid=0x8C010BB, group="2", name="快速会议")
            meeting_win.hidden = True
            meeting_win.window = FakeXWin(conn, meeting_win.wid)
            xwin_props[meeting_win.wid] = {"_NET_WM_PID": [2022907]}
            mgr.windows_map[meeting_win.wid] = meeting_win
            mgr.core = SimpleNamespace(name="x11", _root=SimpleNamespace(wid=0x100), conn=conn, qtile=mgr)
            with mock.patch.object(patches, "XWindow", FakeXWin):
                owner_popup = patches.read_tooltip_owner(conn, 0x4801749)
                owner_notif = patches.read_tooltip_owner(conn, 0x7000002)
                owner_share_bar = patches.read_tooltip_owner(conn, 0x8C02F5D)
                owner_share_border = patches.read_tooltip_owner(conn, 0x8C02F5F)
                owner_meeting_tip = patches.read_tooltip_owner(conn, 0x8C02F61)
                self.assertIsNotNone(owner_popup)
                self.assertEqual(owner_popup["pid"], 6646)
                self.assertIsNone(owner_notif)
                # Tencent Meeting screen-sharing HUDs (override-redirect UTILITY/NORMAL) must
                # never be tracked or swept when switching away from group "2", whereas genuine
                # _NET_WM_WINDOW_TYPE_TOOLTIP windows from libwemeet.so are still swept.
                self.assertIsNone(owner_share_bar)
                self.assertIsNone(owner_share_border)
                self.assertIsNotNone(owner_meeting_tip)
                self.assertEqual(owner_meeting_tip["pid"], 2022907)
                runtime.get_state(mgr)["unmanaged_tooltips"] = {}
                runtime.get_state(mgr)["unmanaged_meeting_huds"] = []
                patches.handle_map_notify(
                    mgr.core, SimpleNamespace(window=0x8C02F5F, override_redirect=True)
                )
                patches.handle_map_notify(
                    mgr.core, SimpleNamespace(window=0x8C02F5D, override_redirect=True)
                )
                self.assertEqual(unmapped, [])
                self.assertEqual(runtime.get_state(mgr)["unmanaged_tooltips"], {})
                self.assertEqual(
                    runtime.get_state(mgr)["unmanaged_meeting_huds"], [0x8C02F5F, 0x8C02F5D]
                )
                # raise_static_docks keeps active meeting HUDs above taskbar & maximized windows.
                desktop.raise_static_docks(mgr)
                self.assertEqual(
                    raised_huds,
                    [(0x8C02F5F, xp.StackMode.Above), (0x8C02F5D, xp.StackMode.Above)],
                )
                # Raising a window or switching to any other workspace (e.g. tiling group "f")
                # keeps active meeting HUDs on top across workspaces.
                raised_huds.clear()
                other_win = FakeWindow(mgr, wid=0x6600010, group="f", name="Chrome")
                other_win._amos_bring_to_front = mock.Mock()
                other_win._amos_change_layer = mock.Mock()
                patches.new_bring_to_front(other_win)
                self.assertEqual(
                    raised_huds,
                    [(0x8C02F5F, xp.StackMode.Above), (0x8C02F5D, xp.StackMode.Above)],
                )
                raised_huds.clear()
                patches.new_change_layer(other_win, up=False)
                self.assertEqual(raised_huds, [])
                patches.new_change_layer(other_win, up=True)
                self.assertEqual(
                    raised_huds,
                    [(0x8C02F5F, xp.StackMode.Above), (0x8C02F5D, xp.StackMode.Above)],
                )
                raised_huds.clear()
                scr0 = mgr.screens[0]
                scr0.qtile = mgr
                g_from = mgr.groups_map["2"]
                g_to = mgr.groups_map["f"]
                scr0.group = g_from
                g_from.screen = scr0
                g_to.screen = None
                g_from.hide = mock.Mock(side_effect=lambda: setattr(g_from, "screen", None))
                from libqtile.config import Screen as QtileScreen
                with mock.patch.object(
                    QtileScreen,
                    "_amos_set_group",
                    side_effect=lambda s, g, save_prev=True, warp=True: (
                        setattr(g_from, "screen", None),
                        setattr(s, "group", g),
                        setattr(g, "screen", s),
                    ),
                    create=True,
                ):
                    patches.screen_set_group(scr0, g_to)
                self.assertEqual(
                    raised_huds,
                    [(0x8C02F5F, xp.StackMode.Above), (0x8C02F5D, xp.StackMode.Above)],
                )
                # Reload seeding discovers viewable meeting HUDs in QueryTree order
                # and excludes ephemeral popup menus; finish_reload re-seeds and raises them.
                self.assertFalse(patches.is_unmanaged_meeting_hud(conn, 0x8C02F63))
                runtime.get_state(mgr)["unmanaged_meeting_huds"].clear()
                raised_huds.clear()
                runtime.finish_reload(mgr)
                self.assertEqual(
                    runtime.get_state(mgr)["unmanaged_meeting_huds"], [0x8C02F5D, 0x8C02F5F]
                )
                self.assertEqual(
                    raised_huds,
                    [(0x8C02F5D, xp.StackMode.Above), (0x8C02F5F, xp.StackMode.Above)],
                )
                # UnmapNotify removes meeting HUDs cleanly (X11 also emits UnmapNotify before Destroy).
                from libqtile.backend.x11 import core as x11_core
                with mock.patch.object(
                    x11_core.Core, "_amos_handle_unmap_notify", mock.Mock(), create=True
                ):
                    patches.handle_unmap_notify(mgr.core, SimpleNamespace(window=0x8C02F5D))
                    self.assertEqual(runtime.get_state(mgr)["unmanaged_meeting_huds"], [0x8C02F5F])
                    patches.handle_unmap_notify(mgr.core, SimpleNamespace(window=0x8C02F5F))
                    self.assertEqual(runtime.get_state(mgr)["unmanaged_meeting_huds"], [])
                runtime.get_state(mgr)["unmanaged_tooltips"] = {
                    0x4801749: owner_popup,
                    0x8C02F61: owner_meeting_tip,
                }
                patches.sweep_orphaned_tooltips(mgr)
                self.assertEqual(unmapped, [0x4801749, 0x8C02F61])
            mgr.windows_map.pop(meeting_win.wid, None)

            # 3. matches_app_suite routes any /opt/UniWecom/ helper window to group "2" by exe prefix.
            wecom_helper = SimpleNamespace(
                name="helper", get_wm_class=lambda: ("wwmpapp", "wwmpapp"), get_pid=lambda: 7777
            )
            with mock.patch.object(desktop, "_window_exe", return_value="/opt/UniWecom/bin/wwmpapp"):
                self.assertTrue(
                    desktop.matches_app_suite(wecom_helper, desktop.WECOM_CLASSES, desktop.WECOM_EXE_PREFIX)
                )

            # 4. reconcile_current_screen tolerates screens without a `group` attribute.
            ghost_screen = SimpleNamespace(index=99)
            real_screen = mgr.screens[0]
            mgr.screens = [real_screen, ghost_screen]
            mgr.current_screen = ghost_screen
            for grp in mgr.groups:
                if not hasattr(grp, "hide"):
                    grp.hide = mock.Mock(side_effect=lambda g=grp: setattr(g, "screen", None))
                if not hasattr(grp, "focus"):
                    grp.focus = mock.Mock()
            runtime.reconcile_current_screen(mgr)
            self.assertIs(mgr.current_screen, real_screen)

            # 5. Screen.set_group still hides old_group even if native set_group raises midway.
            old_g = mgr.groups_map["2"]
            new_g = mgr.groups_map["f"]
            real_screen.group = old_g
            old_g.screen = real_screen
            new_g.screen = None
            old_g.hide = mock.Mock(side_effect=lambda: setattr(old_g, "screen", None))
            def broken_set_group(scr, grp, save_prev=True, warp=True):
                scr.group = grp
                grp.screen = scr
                raise ValueError("simulated raise_children failure")
            from libqtile.config import Screen
            with mock.patch.object(Screen, "_amos_set_group", broken_set_group):
                with self.assertRaises(ValueError):
                    patches.screen_set_group(real_screen, new_g)
            old_g.hide.assert_called_once()
            self.assertIsNone(old_g.screen)

            # 6. new_raise_children skips root.query_tree() for 0 or 1 transient child and only
            #    inspects windows in the same group.
            query_tree = mock.Mock(return_value=[971, 972, 973])
            mgr.core = SimpleNamespace(name="x11", _root=SimpleNamespace(query_tree=query_tree))
            parent = FakeWindow(mgr, wid=971, group="2", name="parent")
            parent.window = SimpleNamespace(wid=971, get_wm_transient_for=lambda: None)
            other_group_win = FakeWindow(mgr, wid=974, group="f", name="other")
            other_group_transient = mock.Mock(return_value=971)
            other_group_win.window = SimpleNamespace(wid=974, get_wm_transient_for=other_group_transient)
            mgr.windows_map = {971: parent, 974: other_group_win}

            patches.new_raise_children(parent)
            query_tree.assert_not_called()
            other_group_transient.assert_not_called()

            child1_cfg = mock.Mock()
            child1 = FakeWindow(mgr, wid=972, group="2", name="child1")
            child1.window = SimpleNamespace(wid=972, get_wm_transient_for=lambda: 971, configure=child1_cfg)
            mgr.windows_map[972] = child1
            patches.new_raise_children(parent)
            query_tree.assert_not_called()
            child1_cfg.assert_called_once()

            # 7. screen_set_group batches sweep/sync/publish to run once after native set_group.
            old_g2 = mgr.groups_map["2"]
            new_g2 = mgr.groups_map["f"]
            real_screen.group = old_g2
            old_g2.screen = real_screen
            new_g2.screen = None
            real_screen.qtile = mgr
            mid_depth = []

            def fake_native_set_group(scr, grp, save_prev=True, warp=True):
                mid_depth.append(getattr(mgr, "_amos_switching_group_depth", 0))
                scr.group = grp
                grp.screen = scr
                old_g2.screen = None
                desktop.publish_desktop_dock(mgr)
                runtime.sync_esc_close(mgr)

            with mock.patch.object(Screen, "_amos_set_group", fake_native_set_group), \
                    mock.patch.object(desktop, "publish_desktop_dock", wraps=desktop.publish_desktop_dock) as pub_mock, \
                    mock.patch.object(patches, "sweep_orphaned_tooltips") as sweep_mock:
                patches.screen_set_group(real_screen, new_g2)
            self.assertEqual(mid_depth, [1])
            self.assertEqual(getattr(mgr, "_amos_switching_group_depth", 0), 0)
            self.assertEqual(sweep_mock.call_count, 1)
            # Called once mid-switch (short-circuited) and once at depth==0 after switch.
            self.assertEqual(pub_mock.call_count, 2)

    def test_maximized_and_fullscreen_windows_refit_on_screen_switch_and_configure_request(self):
        import xcffib.xproto as xproto
        from libqtile.backend.base.window import FloatStates
        from libqtile.config import ScreenRect
        from libqtile.layout.floating import Floating

        with OfflineQtile() as fixture:
            config = fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")

            g4 = mgr.groups_map["4"]
            g4.layout = desktop.DesktopLayout(bottom_reserve=0).clone(g4)
            g4.floating_layout = config.floating_layout
            scr = mgr.screens[0]
            scr.x, scr.y, scr.width, scr.height = 0, 0, 3840, 2160
            scr.dx, scr.dy, scr.dwidth, scr.dheight = 0, 0, 3840, 2080
            scr.set_group(g4)

            feishu = FakeWindow(mgr, wid=9901, group="4", name="飞书")
            feishu.get_wm_class = lambda: ("feishu", "Feishu")
            feishu.get_wm_type = lambda: "normal"
            feishu.hints = {"input": 1, "min_width": 1001, "min_height": 801}
            feishu.floating = True
            feishu._float_state = FloatStates.MAXIMIZED
            feishu.base_x, feishu.base_y, feishu.base_width, feishu.base_height = 602, 330, 1440, 960
            feishu.saved_float_state = FloatStates.FLOATING
            feishu.borderwidth = 0
            feishu.bordercolor = "#000000"
            feishu.update_state = mock.Mock()
            placed = []
            feishu.place = mock.Mock(
                side_effect=lambda x, y, w, h, bw, bc, *a, **kw: (
                    setattr(feishu, "x", x),
                    setattr(feishu, "y", y),
                    setattr(feishu, "width", w),
                    setattr(feishu, "height", h),
                    placed.append((x, y, w, h, bw)),
                )
            )

            # 1. Maximized on a smaller monitor (1920x1040) -> switched to 4K (3840x2080):
            #    floating_configure must re-fit to 3840x2080 while preserving saved base geometry.
            feishu.x, feishu.y, feishu.width, feishu.height = 0, 0, 1920, 1040
            feishu.float_x, feishu.float_y = None, None
            with mock.patch.object(
                Floating,
                "_amos_configure",
                side_effect=lambda _self, win, rect: placed.append((win.x, win.y, win.width, win.height, rect)),
                create=True,
            ):
                patches.floating_configure(config.floating_layout, feishu, ScreenRect(0, 0, 3840, 2080))
            self.assertEqual((feishu.x, feishu.y, feishu.width, feishu.height), (0, 0, 3840, 2080))
            self.assertEqual((feishu.float_x, feishu.float_y), (0, 0))
            self.assertEqual(
                (feishu.base_x, feishu.base_y, feishu.base_width, feishu.base_height),
                (602, 330, 1440, 960),
            )

            # 2. Maximized on extend bottom monitor (y=2160) -> switched to single monitor (y=0, 2560x1400):
            #    floating_configure must re-origin and shrink to 2560x1400+0+0.
            scr.x, scr.y, scr.width, scr.height = 0, 0, 2560, 1440
            scr.dx, scr.dy, scr.dwidth, scr.dheight = 0, 0, 2560, 1400
            feishu.x, feishu.y, feishu.width, feishu.height = 0, 2160, 3840, 2080
            with mock.patch.object(Floating, "_amos_configure", mock.Mock(), create=True):
                patches.floating_configure(config.floating_layout, feishu, ScreenRect(0, 0, 2560, 1400))
            self.assertEqual((feishu.x, feishu.y, feishu.width, feishu.height), (0, 0, 2560, 1400))

            # 3. Fullscreen window re-fits to full screen bounds (including bottom bar height).
            scr.x, scr.y, scr.width, scr.height = 0, 0, 3840, 2160
            scr.dx, scr.dy, scr.dwidth, scr.dheight = 0, 0, 3840, 2080
            feishu._float_state = FloatStates.FULLSCREEN
            feishu.x, feishu.y, feishu.width, feishu.height = 0, 0, 1920, 1080
            with mock.patch.object(Floating, "_amos_configure", mock.Mock(), create=True):
                patches.floating_configure(config.floating_layout, feishu, ScreenRect(0, 0, 3840, 2080))
            self.assertEqual((feishu.x, feishu.y, feishu.width, feishu.height), (0, 0, 3840, 2160))

            # 4. Client ConfigureRequest on a maximized window (e.g. Chromium/Feishu reacting to
            #    XRandR screen change with smaller cached bounds or X/Y-only update) must NOT
            #    unmaximize or clobber base_*; it enforces the exact maximized work area AND
            #    emits a real h-1 -> h X11 ConfigureWindow nudge so Chromium's GeometryCache
            #    repaints the full maximized surface.
            feishu._float_state = FloatStates.MAXIMIZED
            feishu.x, feishu.y, feishu.width, feishu.height = 0, 0, 1920, 1040
            feishu.hidden = False
            x11_cfgs = []
            feishu.window.configure = mock.Mock(side_effect=lambda **kw: x11_cfgs.append(kw))
            feishu.send_configure_notify = mock.Mock()
            pending_timers = []
            def _fake_call_later(delay, fn):
                handle = mock.Mock()
                pending_timers.append((delay, fn, handle))
                return handle
            mgr.call_later = _fake_call_later
            placed.clear()
            cw = xproto.ConfigWindow
            ev_resize = SimpleNamespace(
                value_mask=cw.X | cw.Y | cw.Width | cw.Height,
                x=602,
                y=330,
                width=1440,
                height=960,
            )
            with mock.patch.object(desktop, "sync_ewmh_maximized_state") as sync_max:
                patches.new_handle_ConfigureRequest(feishu, ev_resize)
            sync_max.assert_not_called()
            self.assertTrue(feishu.maximized)
            self.assertEqual(feishu._float_state, FloatStates.MAXIMIZED)
            self.assertEqual((feishu.x, feishu.y, feishu.width, feishu.height), (0, 0, 3840, 2080))
            self.assertEqual(
                (feishu.base_x, feishu.base_y, feishu.base_width, feishu.base_height),
                (602, 330, 1440, 960),
            )
            self.assertEqual(placed[-1], (0, 0, 3840, 2080, 0))
            self.assertEqual(x11_cfgs, [{"x": 0, "y": 0, "width": 3840, "height": 2079}])
            self.assertEqual(len(pending_timers), 1)
            pending_timers.pop(0)[1]()
            self.assertEqual(
                x11_cfgs[-1],
                {"x": 0, "y": 0, "width": 3840, "height": 2080},
            )
            feishu.send_configure_notify.assert_called_once_with(0, 0, 3840, 2080)

            # 5. reconcile_maximized_after_screen_change nudges visible maximized windows
            #    immediately and arms off-screen maximized windows until they are unhidden.
            x11_cfgs.clear()
            pending_timers.clear()
            feishu.send_configure_notify.reset_mock()
            patches.reconcile_maximized_after_screen_change(mgr)
            self.assertEqual(x11_cfgs, [{"x": 0, "y": 0, "width": 3840, "height": 2079}])
            self.assertEqual(len(pending_timers), 1)
            pending_timers.pop(0)[1]()
            self.assertEqual(x11_cfgs[-1], {"x": 0, "y": 0, "width": 3840, "height": 2080})

            x11_cfgs.clear()
            pending_timers.clear()
            feishu.send_configure_notify.reset_mock()
            g2 = mgr.groups_map["2"]
            scr.set_group(g2)
            feishu.hidden = True
            patches.reconcile_maximized_after_screen_change(mgr)
            self.assertTrue(getattr(feishu, "_amos_needs_resize_nudge", False))
            self.assertEqual(x11_cfgs, [])

            scr.set_group(g4)
            def _fake_amos_configure(_self, win, _rect):
                win.hidden = False
            with mock.patch.object(Floating, "_amos_configure", side_effect=_fake_amos_configure, create=True):
                patches.floating_configure(config.floating_layout, feishu, ScreenRect(0, 0, 3840, 2080))
            self.assertFalse(getattr(feishu, "_amos_needs_resize_nudge", False))
            self.assertEqual(x11_cfgs, [{"x": 0, "y": 0, "width": 3840, "height": 2079}])
            self.assertEqual(len(pending_timers), 1)
            # Cancelling via unmaximize prevents the pending restore callback from firing.
            _delay, restore_fn, timer_handle = pending_timers.pop(0)
            patches.cancel_window_resize_nudge(feishu)
            timer_handle.cancel.assert_called_once()
            restore_fn()
            self.assertEqual(len(x11_cfgs), 1)

            # 6. Once explicitly unmaximized (via _NET_WM_STATE ClientMessage), a follow-up
            #    ConfigureRequest resizes normally and updates base_*.
            feishu._float_state = FloatStates.FLOATING
            ev_restored = SimpleNamespace(
                value_mask=cw.X | cw.Y | cw.Width | cw.Height,
                x=400,
                y=200,
                width=1600,
                height=1000,
            )
            patches.new_handle_ConfigureRequest(feishu, ev_restored)
            self.assertEqual((feishu.x, feishu.y, feishu.width, feishu.height), (400, 200, 1600, 1000))
            self.assertEqual(
                (feishu.base_x, feishu.base_y, feishu.base_width, feishu.base_height),
                (400, 200, 1600, 1000),
            )

    def test_invalid_net_wm_state_atoms_and_orphan_group_window_cleanup(self):
        import xcffib.xproto as xproto

        with OfflineQtile() as fixture:
            fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")

            # 1. new_get_net_wm_state skips 0 and AtomError-raising atom IDs.
            class FakeAtoms(dict):
                def get_name(self, atom):
                    names = {
                        101: "_NET_WM_STATE_ABOVE",
                        102: "_NET_WM_STATE_MAXIMIZED_HORZ",
                        103: "_NET_WM_STATE_FULLSCREEN",
                    }
                    if atom not in names:
                        raise xproto.AtomError.__new__(xproto.AtomError)
                    return names[atom]

            fake_atoms = FakeAtoms({
                "_NET_WM_STATE": 99,
                "_NET_ACTIVE_WINDOW": 98,
                "_NET_WM_MOVERESIZE": 97,
                "WM_CHANGE_STATE": 96,
            })
            fake_xwin = SimpleNamespace(
                conn=SimpleNamespace(atoms=fake_atoms),
                get_property=lambda prop, typ=None, unpack=None: [101, 0, 999999, 102, 103],
            )
            states = patches.new_get_net_wm_state(fake_xwin)
            self.assertEqual(
                states,
                ["_NET_WM_STATE_ABOVE", "_NET_WM_STATE_MAXIMIZED_HORZ", "fullscreen"],
            )

            # 2. _NET_WM_STATE ClientMessage containing an invalid atom does NOT write it
            #    onto the window property and still applies any valid companion atom.
            g3 = mgr.groups_map["3"]
            g3.layout = desktop.DesktopLayout(bottom_reserve=0).clone(g3)
            scr = mgr.screens[0]
            scr.set_group(g3)
            w = FakeWindow(mgr, wid=0x58000BC, group="3", name="wechat")
            w.get_wm_class = lambda: ("wechat", "wechat")
            w.get_wm_type = lambda: "normal"
            w.hints = {"input": 1}
            stored_states = [101, 888888]
            w.window = SimpleNamespace(
                wid=0x58000BC,
                get_property=lambda prop, typ=None, unpack=None: list(stored_states),
                set_property=lambda prop, val: stored_states.__setitem__(slice(None), list(val)),
            )
            w.update_state = mock.Mock()
            w._amos_handle_ClientMessage = mock.Mock()
            mgr.core = SimpleNamespace(conn=SimpleNamespace(atoms=fake_atoms))
            ev = SimpleNamespace(
                type=99,
                data=SimpleNamespace(data32=[1, 102, 777777, 0, 0]),
            )
            patches.new_handle_ClientMessage(w, ev)
            w._amos_handle_ClientMessage.assert_not_called()
            self.assertEqual(set(stored_states), {101, 102})
            w.update_state.assert_called_once()

            # 3. Orphan window leaked into group.windows without windows_map entry is
            #    hidden from dock state AND purged cleanly by _purge_orphan_group_window.
            main_w = FakeWindow(mgr, wid=0x5800011, group="3", name="微信")
            main_w.get_wm_class = lambda: ("wechat", "wechat")
            main_w.get_wm_type = lambda: "normal"
            main_w.hints = {"input": 1}

            del mgr.windows_map[w.wid]
            self.assertIn(w, g3.windows)
            dock = desktop.build_desktop_dock_state(mgr)
            self.assertEqual([entry["wid"] for entry in dock["screens"][0]["windows"]], [main_w.wid])

            self.assertTrue(patches._purge_orphan_group_window(mgr, w.wid))
            self.assertNotIn(w, g3.windows)
            self.assertIsNone(w.group)

            # 4. build_desktop_dock_state(excluding=...) omits a dying window while hooks
            #    still see it inside group.windows / windows_map.
            dock_ex = desktop.build_desktop_dock_state(mgr, excluding=main_w)
            self.assertEqual(dock_ex["screens"][0]["windows"], [])

            # 5. new_atom_get_name guards every libqtile AtomCache.get_name() caller
            #    against atom <= 0 and AtomError without crashing, and _valid_x11_atom
            #    treats its "" fallback as invalid.
            fake_cache = SimpleNamespace(
                _amos_get_name=fake_atoms.get_name,
            )
            self.assertEqual(patches.new_atom_get_name(fake_cache, 101), "_NET_WM_STATE_ABOVE")
            self.assertEqual(patches.new_atom_get_name(fake_cache, 0), "")
            self.assertEqual(patches.new_atom_get_name(fake_cache, 999999), "")
            wrapped_atoms = SimpleNamespace(
                get_name=lambda atom: patches.new_atom_get_name(fake_cache, atom)
            )
            self.assertTrue(patches._valid_x11_atom(wrapped_atoms, 101))
            self.assertFalse(patches._valid_x11_atom(wrapped_atoms, 999999))
            self.assertFalse(patches._valid_x11_atom(wrapped_atoms, 0))

            # 6. new_window_init rolls back group membership if Window.__init__ aborts
            #    mid-construction before qtile.manage() adds the window to windows_map.
            leaked = SimpleNamespace(wid=0x58000FF, group=None)
            def _failing_init(self_win, xwin, qtile_mgr):
                self_win.wid = xwin.wid
                self_win.group = g3
                g3.windows.append(self_win)
                raise xproto.WindowError.__new__(xproto.WindowError)
            leaked._amos_window_init = lambda xwin, qtile_mgr: _failing_init(leaked, xwin, qtile_mgr)
            with self.assertRaises(xproto.WindowError):
                patches.new_window_init(leaked, SimpleNamespace(wid=0x58000FF), mgr)
            self.assertNotIn(leaked, g3.windows)
            self.assertIsNone(leaked.group)

            # 7. new_place clamps zero/negative dimensions to >= 1 to avoid X11 BadValue.
            place_calls = []
            dummy_win = SimpleNamespace(
                _place=lambda x, y, w, h, bw, bc, **kw: place_calls.append((x, y, w, h, bw)),
            )
            patches.new_place(dummy_win, 10, 20, 0, -4, 0, "#000000")
            self.assertEqual(place_calls, [(10, 20, 1, 1, 0)])

    def test_x11_stability_hardening_guards(self):
        import xcffib.xproto as xproto

        with OfflineQtile() as fixture:
            fixture.load()
            mgr = fixture.manager
            mgr.rebuild()
            desktop = fixture.module("desktop")
            patches = fixture.module("patches")

            # 1. new_current_group / new_current_window handle group-less or missing current_screen.
            self.assertIsNone(patches.new_current_group(SimpleNamespace()))
            self.assertIsNone(patches.new_current_window(SimpleNamespace()))
            groupless = SimpleNamespace(current_screen=SimpleNamespace())
            self.assertIsNone(patches.new_current_group(groupless))
            self.assertIsNone(patches.new_current_window(groupless))
            none_screen = SimpleNamespace(current_screen=None)
            self.assertIsNone(patches.new_current_group(none_screen))
            self.assertIsNone(patches.new_current_window(none_screen))
            fake_win = object()
            fake_group = SimpleNamespace(current_window=fake_win)
            healthy = SimpleNamespace(current_screen=SimpleNamespace(group=fake_group))
            self.assertIs(patches.new_current_group(healthy), fake_group)
            self.assertIs(patches.new_current_window(healthy), fake_win)

            # 2. new_change_layer falls back cleanly on upstream ValueError (stack.index).
            parent_win = FakeWindow(mgr, wid=0x610001, group="3", name="parent")
            modal_win = FakeWindow(mgr, wid=0x610002, group="3", name="modal")
            cfg_calls = []
            modal_win.window = SimpleNamespace(
                wid=0x610002,
                get_wm_transient_for=lambda: parent_win.wid,
                configure=lambda **kw: cfg_calls.append(kw),
            )
            modal_win.raise_children = mock.Mock()
            modal_win._amos_change_layer = mock.Mock(side_effect=ValueError("not in stack"))
            with mock.patch.object(patches, "raise_unmanaged_meeting_huds") as hud_mock:
                patches.new_change_layer(modal_win, up=True)
            self.assertEqual(
                cfg_calls,
                [{"stackmode": xproto.StackMode.Above, "sibling": parent_win.wid}],
            )
            modal_win.raise_children.assert_called_once()
            hud_mock.assert_called_once_with(mgr, flush=True)

            # Fallback without a live parent raises with StackMode.Above only; up=False is a no-op.
            cfg_calls.clear()
            modal_win.raise_children.reset_mock()
            modal_win.window = SimpleNamespace(
                wid=0x610002,
                get_wm_transient_for=lambda: None,
                configure=lambda **kw: cfg_calls.append(kw),
            )
            with mock.patch.object(patches, "raise_unmanaged_meeting_huds") as hud_mock:
                patches.new_change_layer(modal_win, up=True)
            self.assertEqual(cfg_calls, [{"stackmode": xproto.StackMode.Above}])
            modal_win.raise_children.assert_called_once()
            hud_mock.assert_called_once_with(mgr, flush=True)

            cfg_calls.clear()
            modal_win.raise_children.reset_mock()
            with mock.patch.object(patches, "raise_unmanaged_meeting_huds") as hud_mock:
                patches.new_change_layer(modal_win, up=False)
            self.assertEqual(cfg_calls, [])
            modal_win.raise_children.assert_not_called()
            hud_mock.assert_not_called()

            # 3. new_core_handle_configure_request clamps 0/negative width/height to >= 1.
            cw = xproto.ConfigWindow
            core_cfg_calls = []

            class FakeXWindow:
                def __init__(self, conn, wid):
                    self.conn = conn
                    self.wid = wid

                def configure(self, **kw):
                    core_cfg_calls.append((self.wid, kw))

            fake_core = SimpleNamespace(conn=object())
            zero_ev = SimpleNamespace(
                window=0x620001,
                value_mask=cw.X | cw.Y | cw.Width | cw.Height | cw.BorderWidth,
                x=-5,
                y=-2,
                width=0,
                height=0,
                border_width=-1,
            )
            normal_ev = SimpleNamespace(
                window=0x620002,
                value_mask=cw.Width | cw.Height,
                x=99,
                y=99,
                width=400,
                height=300,
                border_width=2,
            )
            with mock.patch.object(patches, "XWindow", FakeXWindow):
                patches.new_core_handle_configure_request(fake_core, zero_ev)
                patches.new_core_handle_configure_request(fake_core, normal_ev)
            self.assertEqual(
                core_cfg_calls,
                [
                    (0x620001, {"x": 0, "y": 0, "height": 1, "width": 1, "borderwidth": 0}),
                    (0x620002, {"height": 300, "width": 400}),
                ],
            )

            # 4. new_raise_children recurses through multi-level transient chains and guards cycles.
            query_tree = mock.Mock(return_value=[0x630001, 0x630002, 0x630003, 0x630004])
            mgr.core = SimpleNamespace(name="x11", _root=SimpleNamespace(query_tree=query_tree))
            chain_ops = []
            win_a = FakeWindow(mgr, wid=0x630001, group="2", name="wechat_main")
            win_b = FakeWindow(mgr, wid=0x630002, group="2", name="transfer_detail")
            win_c = FakeWindow(mgr, wid=0x630003, group="2", name="confirm_refund")
            win_a.window = SimpleNamespace(wid=0x630001, get_wm_transient_for=lambda: None)
            win_b.window = SimpleNamespace(
                wid=0x630002,
                get_wm_transient_for=lambda: 0x630001,
                configure=lambda **kw: chain_ops.append((0x630002, kw["sibling"])),
            )
            win_c.window = SimpleNamespace(
                wid=0x630003,
                get_wm_transient_for=lambda: 0x630002,
                configure=lambda **kw: chain_ops.append((0x630003, kw["sibling"])),
            )
            mgr.windows_map = {0x630001: win_a, 0x630002: win_b, 0x630003: win_c}
            patches.new_raise_children(win_a)
            query_tree.assert_not_called()
            self.assertEqual(chain_ops, [(0x630002, 0x630001), (0x630003, 0x630002)])

            # Cycle A -> B -> C -> A terminates cleanly without infinite recursion.
            chain_ops.clear()
            win_a.window = SimpleNamespace(wid=0x630001, get_wm_transient_for=lambda: 0x630003)
            patches.new_raise_children(win_a)
            query_tree.assert_not_called()
            self.assertEqual(chain_ops, [(0x630002, 0x630001), (0x630003, 0x630002)])
            win_a.window = SimpleNamespace(wid=0x630001, get_wm_transient_for=lambda: None)

            # Branching A -> [B -> C -> D, B2] uses a single query_tree and preserves subtree order.
            chain_ops.clear()
            win_d = FakeWindow(mgr, wid=0x630004, group="2", name="deep_child")
            win_d.window = SimpleNamespace(
                wid=0x630004,
                get_wm_transient_for=lambda: 0x630003,
                configure=lambda **kw: chain_ops.append((0x630004, kw["sibling"])),
            )
            win_b2 = FakeWindow(mgr, wid=0x630005, group="2", name="sibling_dialog")
            win_b2.window = SimpleNamespace(
                wid=0x630005,
                get_wm_transient_for=lambda: 0x630001,
                configure=lambda **kw: chain_ops.append((0x630005, kw["sibling"])),
            )
            query_tree.return_value = [0x630001, 0x630002, 0x630003, 0x630004, 0x630005]
            mgr.windows_map = {
                0x630001: win_a,
                0x630002: win_b,
                0x630003: win_c,
                0x630004: win_d,
                0x630005: win_b2,
            }
            patches.new_raise_children(win_a)
            self.assertEqual(query_tree.call_count, 1)
            self.assertEqual(
                chain_ops,
                [
                    (0x630002, 0x630001),
                    (0x630003, 0x630002),
                    (0x630004, 0x630003),
                    (0x630005, 0x630004),
                ],
            )

            # 5. _purge_orphan_group_window discards orphan from set-typed group.tiled_windows.
            g3 = mgr.groups_map["3"]
            orphan = FakeWindow(mgr, wid=0x640001, group="3", name="orphan_tiled")
            g3.tiled_windows = {orphan}
            g3.focus_history = [orphan]
            del mgr.windows_map[orphan.wid]
            self.assertTrue(patches._purge_orphan_group_window(mgr, orphan.wid))
            self.assertNotIn(orphan, g3.windows)
            self.assertNotIn(orphan, g3.tiled_windows)
            self.assertNotIn(orphan, g3.focus_history)

            # 6. new_handle_ClientMessage uses _atom() safely when dict omits desktop atoms.
            g3.layout = desktop.DesktopLayout(bottom_reserve=0).clone(g3)
            cm_win = FakeWindow(mgr, wid=0x650001, group="3", name="cm_test")
            cm_win._amos_handle_ClientMessage = mock.Mock(return_value="delegated")
            mgr.core = SimpleNamespace(conn=SimpleNamespace(atoms={}))
            ev = SimpleNamespace(type=555, data=SimpleNamespace(data32=[0, 0, 0, 0, 0]))
            self.assertEqual(patches.new_handle_ClientMessage(cm_win, ev), "delegated")
            cm_win._amos_handle_ClientMessage.assert_called_once_with(ev)

            # 7. Malformed hints: PAspect with <= 0 discarded; truncated WM_HINTS / WM_NORMAL_HINTS return None.
            bad_aspect_win = SimpleNamespace(
                hints={
                    "flags": {"PAspect", "PMinSize"},
                    "min_aspect": (0, 1),
                    "max_aspect": (16, 9),
                    "urgent": False,
                },
                urgent=False,
                _amos_update_hints=lambda: None,
            )
            patches.new_update_hints(bad_aspect_win)
            self.assertNotIn("PAspect", bad_aspect_win.hints["flags"])
            self.assertIn("PMinSize", bad_aspect_win.hints["flags"])

            good_aspect_win = SimpleNamespace(
                hints={
                    "flags": {"PAspect"},
                    "min_aspect": (4, 3),
                    "max_aspect": (16, 9),
                    "urgent": False,
                },
                urgent=False,
                _amos_update_hints=lambda: None,
            )
            patches.new_update_hints(good_aspect_win)
            self.assertIn("PAspect", good_aspect_win.hints["flags"])

            trunc_xwin = SimpleNamespace(
                _amos_get_wm_hints=mock.Mock(side_effect=IndexError("truncated")),
                _amos_get_wm_normal_hints=mock.Mock(side_effect=IndexError("truncated")),
            )
            self.assertIsNone(patches.new_get_wm_hints(trunc_xwin))
            self.assertIsNone(patches.new_get_wm_normal_hints(trunc_xwin))

            ok_xwin = SimpleNamespace(
                _amos_get_wm_hints=lambda: {"flags": set()},
                _amos_get_wm_normal_hints=lambda: {"flags": set(), "min_width": 100},
            )
            self.assertEqual(patches.new_get_wm_hints(ok_xwin), {"flags": set()})
            self.assertEqual(
                patches.new_get_wm_normal_hints(ok_xwin),
                {"flags": set(), "min_width": 100},
            )

            # 8. Excluding a dying fullscreen window restores dock visibility immediately,
            #    and unminimizing a tiled window via activate_window_from_tray keeps it tiled.
            from libqtile.backend.base.window import FloatStates

            scr = mgr.screens[0]
            g_tile = mgr.groups_map["f"]
            g_tile.focus = mock.Mock()
            scr.set_group(g_tile)
            fs_win = FakeWindow(mgr, wid=0x90010, group="f", name="video")
            fs_win._float_state = FloatStates.FULLSCREEN
            fs_win.hidden = False
            self.assertFalse(desktop.build_desktop_dock_state(mgr)["screens"][0]["visible"])
            self.assertTrue(
                desktop.build_desktop_dock_state(mgr, excluding=fs_win)["screens"][0]["visible"]
            )
            fs_win._float_state = FloatStates.NOT_FLOATING

            tiled_min = FakeWindow(mgr, wid=0x90011, group="f", name="editor")
            tiled_min._float_state = FloatStates.MINIMIZED
            tiled_min.saved_float_state = FloatStates.NOT_FLOATING
            tiled_min.minimized = True
            tiled_min.hidden = True
            tiled_min.floating = False
            desktop.activate_window_from_tray(mgr, tiled_min)
            self.assertFalse(tiled_min.minimized)
            self.assertFalse(tiled_min.floating)

            # 9. ConfigureRequest resize-nudge cooldown prevents 20Hz loops on stubborn clients.
            g4 = mgr.groups_map["4"]
            g4.layout = desktop.DesktopLayout(bottom_reserve=0).clone(g4)
            scr.x, scr.y, scr.width, scr.height = 0, 0, 3840, 2160
            scr.dx, scr.dy, scr.dwidth, scr.dheight = 0, 0, 3840, 2080
            scr.set_group(g4)
            stubborn = FakeWindow(mgr, wid=0x90012, group="4", name="stubborn")
            stubborn.floating = True
            stubborn._float_state = FloatStates.MAXIMIZED
            stubborn.hidden = False
            stubborn.borderwidth = 0
            stubborn.bordercolor = "#000000"
            stubborn.place = mock.Mock()
            stubborn.update_state = mock.Mock()
            ev_small = SimpleNamespace(
                value_mask=xproto.ConfigWindow.Width | xproto.ConfigWindow.Height,
                x=0, y=0, width=1920, height=1040,
            )
            with mock.patch.object(patches, "nudge_window_geometry", return_value=True) as nudge_mock:
                patches.new_handle_ConfigureRequest(stubborn, ev_small)
                patches.new_handle_ConfigureRequest(stubborn, ev_small)
            self.assertEqual(nudge_mock.call_count, 1)

            # 10. EWMH _NET_WORKAREA is advertised & published for Qt/Electron popups, and
            #     managed app overlays (e.g. WeCom meeting reminder) are shifted above the dock.
            root_props = {"_NET_SUPPORTED": []}
            root_mock = SimpleNamespace(
                get_property=lambda prop, *_a, **_kw: list(root_props.get(prop, [])),
                set_property=lambda prop, vals: root_props.__setitem__(prop, list(vals)),
            )
            mgr.core = SimpleNamespace(
                _root=root_mock,
                conn=SimpleNamespace(
                    atoms={"_NET_WM_MOVERESIZE": 501, "_NET_WORKAREA": 502},
                    flush=mock.Mock(),
                ),
            )
            patches.ensure_moveresize_supported(mgr)
            self.assertIn(501, root_props["_NET_SUPPORTED"])
            self.assertIn(502, root_props["_NET_SUPPORTED"])
            wa = patches.publish_ewmh_workarea(mgr, force=True)
            self.assertEqual(len(wa), 4 * len(mgr.groups))
            self.assertEqual(wa[:4], (0, 0, 3840, 2080))
            self.assertEqual(root_props["_NET_WORKAREA"][:4], [0, 0, 3840, 2080])

            from libqtile.config import ScreenRect
            from libqtile.layout.floating import Floating
            g2 = mgr.groups_map["2"]
            g2.layout = desktop.DesktopLayout(bottom_reserve=0).clone(g2)
            scr.set_group(g2)
            reminder = FakeWindow(mgr, wid=0x480308D, group="2", name="企业微信")
            reminder.get_wm_class = lambda: ("WeCom", "wecom")
            reminder.hints = {"input": 0}
            reminder.x, reminder.y, reminder.width, reminder.height = 3138, 1958, 632, 202
            reminder.hidden = False
            rem_cfgs = []
            reminder.window.configure = lambda **kw: rem_cfgs.append(kw)
            reminder.send_configure_notify = mock.Mock()
            fl = mgr.config.floating_layout
            with mock.patch.object(Floating, "_amos_configure", mock.Mock(), create=True):
                patches.floating_configure(
                    fl, reminder, ScreenRect(0, 0, 3840, 2080)
                )
            self.assertEqual(reminder.y, 1878)
            self.assertEqual(reminder.x, 3138)
            self.assertEqual(rem_cfgs, [{"y": 1878}])
            reminder.send_configure_notify.assert_called_once_with(3138, 1878, 632, 202)

            # 11. Tencent Meeting EmojiFloatWnd is suppressed cleanly (never mapped/focused/shown).
            emoji_wnd = FakeWindow(mgr, wid=0x8C11D2A, group="2", name="EmojiFloatWnd")
            emoji_wnd.get_wm_class = lambda: ("libwemeet.so", "libwemeet.so")
            emoji_wnd.get_wm_type = lambda: "utility"
            emoji_wnd.hints = {"input": 1}
            emoji_wnd.hidden = False
            emoji_wnd._amos_unhide = mock.Mock()
            emoji_wnd._amos_focus = mock.Mock()
            emoji_wnd.hide = mock.Mock(side_effect=lambda: setattr(emoji_wnd, "hidden", True))
            self.assertTrue(desktop.is_suppressed_meeting_popup(emoji_wnd))
            self.assertFalse(desktop.is_dock_visible_window(emoji_wnd))
            patches.new_unhide(emoji_wnd)
            emoji_wnd._amos_unhide.assert_not_called()
            self.assertTrue(emoji_wnd.hidden)
            patches.new_focus(emoji_wnd)
            emoji_wnd._amos_focus.assert_not_called()
            emoji_wnd.hidden = False
            with mock.patch.object(Floating, "_amos_configure", mock.Mock(), create=True) as fl_cfg:
                patches.floating_configure(fl, emoji_wnd, ScreenRect(0, 0, 3840, 2080))
            fl_cfg.assert_not_called()
            emoji_wnd.hide.assert_called_once()
            self.assertTrue(emoji_wnd.hidden)

            # 12. Tiny Quickshell popup warmup surface (<= 8x8) is non-focusable, while a real
            #     popup (>= 168x72) remains focusable for Escape / click-outside dismissal.
            warmup_wnd = FakeWindow(mgr, wid=0x2600099, group="2", name="quickshell-dock-popup")
            warmup_wnd.width, warmup_wnd.height = 4, 4
            warmup_wnd._amos_focus = mock.Mock()
            self.assertTrue(desktop.is_exempt_floating_window(warmup_wnd))
            self.assertTrue(desktop.is_non_focusable_exempt_window(warmup_wnd))
            self.assertFalse(desktop.is_dock_visible_window(warmup_wnd))
            self.assertFalse(patches.new_can_steal_focus_get(warmup_wnd))
            patches.new_focus(warmup_wnd)
            warmup_wnd._amos_focus.assert_not_called()

            real_popup = FakeWindow(mgr, wid=0x260009A, group="2", name="quickshell-dock-popup")
            real_popup.width, real_popup.height = 544, 192
            self.assertTrue(desktop.is_exempt_floating_window(real_popup))
            self.assertFalse(desktop.is_non_focusable_exempt_window(real_popup))

            # 13. With a visible Quickshell Static dock on screen, new_change_layer(up=True)
            #     caps normal DesktopLayout windows (e.g. libwemeet.so after closing screen
            #     share) strictly BELOW the dock, while exempt popups (quickshell-dock-popup)
            #     stack ABOVE the dock and raise on focus.
            from libqtile.backend.base import Static as QtileStatic
            from libqtile.group import _Group as QtileGroup

            class _FakeDockStatic(QtileStatic):
                wid = 0x260000B
                def bring_to_front(self): pass
                def hide(self): self.hidden = True
                def unhide(self): self.hidden = False
                def kill(self): pass
                def place(self, *a, **kw): pass

            fake_dock = object.__new__(_FakeDockStatic)
            fake_dock.name = "quickshell"
            fake_dock.hidden = False
            fake_dock.screen = mgr.screens[0]
            mgr.windows_map[fake_dock.wid] = fake_dock
            try:
                g2 = mgr.groups_map["2"]
                g2.screen = mgr.screens[0]
                meeting_main = FakeWindow(mgr, wid=0x8C23082, group="2", name="月会")
                meeting_main.get_wm_class = lambda: ("libwemeet.so", "libwemeet.so")
                meeting_cfg = []
                meeting_main.window = SimpleNamespace(
                    wid=meeting_main.wid,
                    get_wm_transient_for=lambda: None,
                    configure=lambda **kw: meeting_cfg.append(kw),
                )
                meeting_main.raise_children = mock.Mock()
                meeting_main._amos_change_layer = mock.Mock()
                patches.new_change_layer(meeting_main, up=True)
                meeting_main._amos_change_layer.assert_not_called()
                self.assertEqual(
                    meeting_cfg,
                    [{"stackmode": xproto.StackMode.Below, "sibling": fake_dock.wid}],
                )
                meeting_main.raise_children.assert_called_once()

                popup_cfg = []
                real_popup.window = SimpleNamespace(
                    wid=real_popup.wid,
                    get_wm_transient_for=lambda: None,
                    configure=lambda **kw: popup_cfg.append(kw),
                )
                real_popup._amos_change_layer = mock.Mock()
                patches.new_change_layer(real_popup, up=True)
                real_popup._amos_change_layer.assert_called_once_with(up=True, top_bottom=False)
                self.assertEqual(
                    popup_cfg,
                    [{"stackmode": xproto.StackMode.Above, "sibling": fake_dock.wid}],
                )
                real_popup._amos_focus = mock.Mock()
                real_popup.bring_to_front = mock.Mock()
                patches.new_focus(real_popup, warp=False)
                real_popup._amos_focus.assert_called_once_with(False)
                real_popup.bring_to_front.assert_called_once()

                # Stale Static.screen instance from before Super+0 reload still matches by index.
                stale_screen = SimpleNamespace(index=mgr.screens[0].index)
                fake_dock.screen = stale_screen
                self.assertIs(desktop._find_visible_static_dock(mgr, mgr.screens[0]), fake_dock)
            finally:
                mgr.windows_map.pop(fake_dock.wid, None)

            # 14. Adding/removing suppressed EmojiFloatWnd never triggers layout_all/focus theft.
            fl_add = mock.Mock()
            fl_rem = mock.Mock()
            fake_grp = SimpleNamespace(
                name="2",
                windows=[meeting_main],
                focus_history=[meeting_main],
                current_window=meeting_main,
                floating_layout=SimpleNamespace(add_client=fl_add, remove=fl_rem),
                tiled_windows=set(),
                layout_all=mock.Mock(),
            )
            emoji_wnd.hidden = False
            emoji_wnd.hide = mock.Mock(side_effect=lambda: setattr(emoji_wnd, "hidden", True))
            with (
                mock.patch.object(QtileGroup, "_amos_add", mock.Mock(), create=True) as native_add,
                mock.patch.object(QtileGroup, "_amos_remove", mock.Mock(), create=True) as native_rem,
            ):
                patches.group_add(fake_grp, emoji_wnd)
                native_add.assert_not_called()
                fake_grp.layout_all.assert_not_called()
                self.assertIn(emoji_wnd, fake_grp.windows)
                self.assertTrue(emoji_wnd.hidden)
                fl_add.assert_called_once_with(emoji_wnd)

                patches.group_remove(fake_grp, emoji_wnd)
                native_rem.assert_not_called()
                fake_grp.layout_all.assert_not_called()
                self.assertNotIn(emoji_wnd, fake_grp.windows)
                self.assertIsNone(emoji_wnd.group)
                fl_rem.assert_called_once_with(emoji_wnd)


if __name__ == "__main__":
    unittest.main()
