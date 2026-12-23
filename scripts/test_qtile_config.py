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
                ["scratchpad", "h", "2", "3", "w", "e", "d", "f", "v", "n", "i", "o", "c"],
            )
            self.assertIsNone(config.screens[0].top)
            super_zero = [key for key in config.keys if key.key == "0" and "mod4" in key.modifiers]
            self.assertEqual([tuple(sorted(key.modifiers)) for key in super_zero], [("mod4",)])
            self.assertEqual(super_zero[0].commands[0].name, "reload_config")
            dropdowns = config.groups[0].dropdowns
            self.assertEqual([dd.name for dd in dropdowns], [
                "ioa", "tdesktop", "webchat", "chatgpt", "bookmarks", "stardict",
            ])
            self.assertEqual([(dd.x, dd.y, dd.width, dd.height, dd.opacity)
                              for dd in dropdowns], [
                (0.26, 0.224, 0.8, 0.35, 1.0), (0.1, 0.1, 0.8, 0.85, 1.0),
                (0.1, 0.1, 0.8, 0.85, 1.0), (0.1, 0.1, 0.8, 0.85, 1.0),
                (0.1, 0.05, 0.8, 0.9, 1.0), (0.25, 0.1, 0.5, 0.8, 0.75)])
            self.assertEqual([(dd.command, dd.on_focus_lost_hide, dd.warp_pointer)
                              for dd in dropdowns], [
                ("systemctl --user start ioagui.service", True, True),
                ("env DESKTOPINTEGRATION=1 /opt/telegram/Telegram", False, True),
                ("runchat", False, True),
                ("runai", False, True), ("bookmark-manager", False, True),
                ("kitty -T stardict -e dict.sh", True, True)])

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
                    source.replace('command = "runchat"', 'command = ["runchat"]'),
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

            # Group "2" stays on max layout for WeCom multi-window suite.
            group_2_def = next(group for group in config.groups if group.name == "2")
            self.assertEqual(group_2_def.layout, "max")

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

            # 3. Already on group "2" with WeDrive focused: preserves active sub-window, no spawn.
            fixture.manager.trace.clear()
            doc.focus()
            activate(fixture.manager)
            self.assertIs(group_2.current_window, doc)
            self.assertFalse(any(event[0] == "spawn" for event in fixture.manager.trace))
            self.assertEqual(desktop.WECOM_GROUP, "2")

    def test_wechat_ctrl_alt_3_workspace_rules_and_focus_or_spawn(self):
        with OfflineQtile() as fixture:
            config = fixture.load()
            fixture.manager.rebuild()
            bindings = fixture.module("bindings")
            desktop = fixture.module("desktop")

            # Group "3" uses max layout for WeChat and its mini-program windows.
            group_3_def = next(group for group in config.groups if group.name == "3")
            self.assertEqual(group_3_def.layout, "max")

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

                # 3. Already on group "3" with mini-program focused: preserves focus, no spawn.
                fixture.manager.trace.clear()
                mp.focus()
                activate(fixture.manager)
                self.assertIs(group_3.current_window, mp)
                self.assertFalse(any(event[0] == "spawn" for event in fixture.manager.trace))
            self.assertEqual(desktop.WECHAT_GROUP, "3")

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
            second_wecom_popup = make_win(402, "企业微信", ("WeCom", "wecom"), floating=True)
            blank_wecom_popup = make_win(411, " ", ("WeCom", "wecom"), floating=True)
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
            transient_dlg = make_win(
                407, "转发", ("wechat", "wechat"), floating=True, transient=401,
            )

            # Negative cases never grab Escape (including sole main_wecom if floated via Super+f).
            mgr.current_screen.set_group(mgr.groups_map["2"])
            for win in (main_wecom, meeting_floated, copyq_floated):
                self.assertFalse(desktop.is_esc_closable_popup(win), win.name)
                win.focus()
                runtime.client_focused(win)
                self.assertEqual(mgr.keys_map, {})
            main_wecom.floating = True
            self.assertFalse(desktop.is_esc_closable_popup(main_wecom))
            main_wecom.floating = False

            # Unbounded WeCom sub-windows (secondary "企业微信" and blank " ") are Esc-closable.
            for subwin in (second_wecom_popup, blank_wecom_popup):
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
            announcement.focus()
            runtime.client_focused(announcement)
            self.assertEqual(grab_log, [("grab", "Escape", ())])
            esc_key = mgr.keys_map[("Escape", ())]
            esc_key.commands[0].args[0](mgr)
            announcement.kill.assert_called_once_with()

            # Killing the focused popup ungrabs Escape immediately even while current_window
            # still points to it (matching Qtile.unmanage hook order).
            runtime.window_killed(announcement)
            self.assertEqual(mgr.keys_map, {})
            self.assertEqual(grab_log[-1], ("ungrab", "Escape", ()))

            # Floating WeChatAppEx & transient WeChat dialogs also grab Escape, and tiling
            # (float_change) or switching to an empty group (setgroup) ungrabs immediately.
            miniprogram.focus()
            runtime.client_focused(miniprogram)
            self.assertIn(("Escape", ()), mgr.keys_map)
            miniprogram.floating = False
            runtime.sync_esc_close(mgr)
            self.assertEqual(mgr.keys_map, {})

            transient_dlg.focus()
            runtime.client_focused(transient_dlg)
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

            # WeChat main window grabs Escape and swallows it (never closes/hides main window),
            # while WeChat non-main sub-windows (e.g. tiled image preview) do not grab Escape.
            wechat_main = make_win(408, "微信", ("wechat", "wechat"), floating=False)
            wechat_preview = make_win(409, "图片和视频", ("wechat", "wechat"), floating=False)
            wechat_toast = make_win(
                410, "微信", ("wechat", "wechat"), floating=True,
                hints={"input": 0},
                net_wm_state=["_NET_WM_STATE_ABOVE", "_NET_WM_STATE_STAYS_ON_TOP"],
            )
            self.assertEqual(desktop.esc_action_for_window(wechat_main), "swallow")
            self.assertIsNone(desktop.esc_action_for_window(wechat_preview))
            self.assertIsNone(desktop.esc_action_for_window(wechat_toast))

            wechat_main.focus()
            runtime.client_focused(wechat_main)
            self.assertIn(("Escape", ()), mgr.keys_map)
            esc_key = mgr.keys_map[("Escape", ())]
            self.assertTrue(esc_key.swallow)
            esc_key.commands[0].args[0](mgr)
            wechat_main.kill.assert_not_called()

            # Switching from WeChat main to WeChat preview or WeCom main releases Escape.
            wechat_preview.focus()
            runtime.client_focused(wechat_preview)
            self.assertEqual(mgr.keys_map, {})
            wechat_main.focus()
            runtime.client_focused(wechat_main)
            self.assertIn(("Escape", ()), mgr.keys_map)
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


if __name__ == "__main__":
    unittest.main()
