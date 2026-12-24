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

            # Screens use idempotent ResponsiveBottomGap (0 X11 bar windows; 68px on 4K, 34px on 1080p).
            self.assertIsNone(config.screens[0].top)
            self.assertIsInstance(config.screens[0].bottom, desktop.ResponsiveBottomGap)
            gap_4k = desktop.ResponsiveBottomGap(desktop.DESKTOP_DOCK_LOGICAL_HEIGHT)
            fake_4k = SimpleNamespace(x=0, y=0, dx=0, dy=0, width=3840, height=2160, dwidth=3840, dheight=2160, top=None, bottom=gap_4k, left=None, right=None)
            gap_4k._configure(mgr, fake_4k)
            self.assertEqual(gap_4k.size, desktop.DESKTOP_DOCK_RESERVE)
            self.assertEqual(gap_4k.fullsize, 68)
            gap_1080 = desktop.ResponsiveBottomGap(desktop.DESKTOP_DOCK_LOGICAL_HEIGHT)
            fake_1080 = SimpleNamespace(x=0, y=0, dx=0, dy=0, width=1920, height=1080, dwidth=1920, dheight=1080, top=None, bottom=gap_1080, left=None, right=None)
            gap_1080._configure(mgr, fake_1080)
            self.assertEqual(gap_1080.size, desktop.DESKTOP_DOCK_LOGICAL_HEIGHT)
            self.assertEqual(gap_1080.fullsize, 34)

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
            # 1x (1080p) screen automatically scales reserve down to 34px logical taskbar height.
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

            # 1. Maximizing on a DesktopLayout group clamps height above effective reserve (46 on 1080p).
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


if __name__ == "__main__":
    unittest.main()
