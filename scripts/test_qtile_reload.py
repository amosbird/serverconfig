#!/usr/bin/env python3
"""Offline regression coverage against the installed Qtile lifecycle."""

import importlib
import sys
import unittest
from types import SimpleNamespace
from unittest import mock

from libqtile import hook
from libqtile.core.manager import Qtile
from libqtile.core.state import QtileState
from libqtile.scratchpad import DropDownToggler

from qtile_test_support import (
    FakeWindow, NATIVE_GET_STATE, NATIVE_RELOAD, NATIVE_RESTORE,
    OfflineQtile, hook_counts, window_effects,
)


class NativeFixtureTest(unittest.TestCase):
    def test_fixture_blocks_live_x11_and_socket_ipc_connections(self):
        import socket
        import xcffib
        with OfflineQtile():
            with self.assertRaisesRegex(AssertionError, "external effect forbidden"):
                xcffib.connect()
            with socket.socket(socket.AF_UNIX) as connection:
                with self.assertRaisesRegex(AssertionError, "external effect forbidden"):
                    connection.connect("not-a-live-socket")
                with self.assertRaisesRegex(AssertionError, "external effect forbidden"):
                    connection.connect_ex("not-a-live-socket")

    def test_native_restore_really_exposes_the_hidden_window_flash(self):
        with OfflineQtile() as fixture:
            fixture.load()
            manager = fixture.manager
            manager.rebuild()
            window = FakeWindow(manager, group="scratchpad")
            scratchpad = manager.groups_map["scratchpad"]
            manager.trace.clear()
            NATIVE_RESTORE(scratchpad, [("chatgpt", window.wid, False)], False)
            effects = [event[0] for event in window_effects(manager)]
            self.assertIn("window.place", effects)
            self.assertIn("window.bring_to_front", effects)
            moves = [event[2] for event in window_effects(manager)
                     if event[0] == "window.togroup"]
            self.assertEqual(moves, ["scratchpad", None, "scratchpad"])
            self.assertEqual(window.group.name, "scratchpad")

    def test_native_reload_sequences_two_config_evaluations_around_hook_clear(self):
        with OfflineQtile() as fixture:
            fixture.load()
            manager = fixture.manager
            manager.rebuild()
            sentinel = mock.Mock()
            hook.subscribe.client_new(sentinel)
            manager.trace.clear()
            with mock.patch.object(manager.config, "load", wraps=manager.config.load) as load:
                NATIVE_RELOAD(manager)
            self.assertEqual(load.call_count, 2)
            self.assertNotIn(sentinel, hook.subscriptions.get("qtile", {}).get("client_new", []))
            events = [event[0] for event in manager.trace]
            self.assertLess(events.index("native.finalize"),
                            events.index("native.load_config.adapter"))
            self.assertLess(events.index("native.load_config.adapter"),
                            events.index("fixture.rebuild_groups_and_screens"))
            self.assertIn("native.screen.set_group", events)
            self.assertIn("native.focus_screen", events)
            self.assertEqual(window_effects(manager), [])

    def test_fixture_restores_hooks_classes_modules_and_x11_dispatch(self):
        from libqtile.backend.x11 import core
        original_reload = Qtile.reload_config
        original_handlers = core.EVENT_TO_HANDLER.copy()
        original_ignored = core._IGNORED_EVENTS.copy()
        original_hooks = hook_counts()
        original_config = sys.modules.get("config")
        with OfflineQtile() as fixture:
            fixture.load()
            Qtile.fixture_only_attribute = True
            hook.clear()
        self.assertIs(Qtile.reload_config, original_reload)
        self.assertFalse(hasattr(Qtile, "fixture_only_attribute"))
        self.assertEqual(core.EVENT_TO_HANDLER, original_handlers)
        self.assertEqual(core._IGNORED_EVENTS, original_ignored)
        self.assertEqual(hook_counts(), original_hooks)
        self.assertIs(sys.modules.get("config"), original_config)


class X11ReloadLifecycleTest(unittest.TestCase):
    def test_x11_initial_and_unsnapshotted_load_delegate_but_reload_uses_adapter(self):
        from libqtile.backend.x11 import core
        native = core.Core.on_config_load
        with OfflineQtile() as fixture:
            fixture.load()
            manager = fixture.manager
            manager.core.name = "x11"
            patches = fixture.module("patches")
            patches.install(manager)
            self.assertIs(core.Core._amos_on_config_load, native)
            manager.groups = []
            manager.config.wmname = "offline-wm"
            calls = []
            fake_core = SimpleNamespace(
                qtile=manager,
                update_client_lists=lambda: calls.append("clients"),
                conn=SimpleNamespace(
                    enable_screen_change_notifications=lambda: calls.append("notifications")),
                fire_screen_change=lambda event: calls.append(("screen", event)))
            state = fixture.module("runtime").get_state(manager)
            state["window_snapshot"] = {}
            state["group_snapshot"] = {}
            with mock.patch.object(
                core.Core, "_amos_on_config_load", return_value="native"
            ) as fallback:
                manager._state = object()
                self.assertEqual(core.Core.on_config_load(fake_core, True), "native")
                fallback.assert_called_once_with(fake_core, True)
                self.assertEqual(calls, [])
                fallback.reset_mock()
                manager._state = None
                self.assertEqual(core.Core.on_config_load(fake_core, False), "native")
                fallback.assert_called_once_with(fake_core, False)
                self.assertEqual(calls, [])
                fallback.reset_mock()
                manager._state = object()
                core.Core.on_config_load(fake_core, False)
                fallback.assert_not_called()
            self.assertEqual(fake_core.wmname, "offline-wm")
            self.assertEqual(calls, ["clients", "notifications", ("screen", None)])

    def test_native_x11_rebuild_preserves_all_existing_window_membership_and_frames(self):
        import contextlib
        from libqtile.backend.x11 import core, window as xwindow
        from libqtile.config import ScreenRect
        from libqtile.group import _Group

        with OfflineQtile() as fixture:
            fixture.load()
            manager = fixture.manager
            manager.rebuild()
            manager._drag = None
            manager.core.name = "x11"
            manager.core.masked = contextlib.nullcontext
            manager.core.clear_focus = lambda: manager.trace.append(("native.clear_focus",))
            fixture.module("patches").install(manager)
            manager.groups = []
            manager.groups_map = {}
            for definition in manager.config.groups:
                if definition.name == "scratchpad":
                    from libqtile.scratchpad import ScratchPad
                    group = ScratchPad("scratchpad", definition.dropdowns)
                else:
                    group = _Group(definition.name)
                group._configure(manager.config.layouts, manager.config.floating_layout, manager)
                manager.groups.append(group)
                manager.groups_map[group.name] = group
            from qtile_test_support import FakeScreen
            manager.screens = [FakeScreen(manager, index, manager.groups_map[name])
                               for index, name in enumerate(("h", "f"))]
            for screen in manager.screens:
                screen.get_rect = lambda screen=screen: ScreenRect(
                    screen.x, screen.y, screen.width, screen.height)
            manager.current_screen = manager.screens[1]
            windows = [FakeWindow(manager, index + 501, group=name, focused=focused)
                       for index, (name, focused) in enumerate((
                           ("scratchpad", False), ("h", False), ("f", True), ("o", False)))]
            for window in windows:
                window.fullscreen = False
                window.can_steal_focus = True
            tiled = FakeWindow(manager, 505, group="o", focused=False)
            tiled.floating = False
            tiled.fullscreen = False
            tiled.can_steal_focus = True
            group_o = manager.groups_map["o"]
            group_o.tiled_windows.add(tiled)
            for layout in group_o.layouts:
                layout.add_client(tiled)
            windows.append(tiled)
            module = fixture.module("scratchpads")
            module.attach_existing(manager.groups_map["scratchpad"], "stardict", windows[0])
            module.attach_existing(manager.groups_map["scratchpad"], "ioa", windows[1])
            before = [window.snapshot() for window in windows]
            fake_core = SimpleNamespace(
                qtile=manager, update_client_lists=mock.Mock(), fire_screen_change=mock.Mock(),
                conn=SimpleNamespace(enable_screen_change_notifications=mock.Mock()))
            def rebuild(initial=False):
                manager.config.load()
                manager.groups, manager.groups_map = [], {}
                for definition in manager.config.groups:
                    if definition.name == "scratchpad":
                        from libqtile.scratchpad import ScratchPad
                        group = ScratchPad("scratchpad", definition.dropdowns)
                    else:
                        group = _Group(definition.name)
                    group._configure(
                        manager.config.layouts, manager.config.floating_layout, manager)
                    manager.groups.append(group)
                    manager.groups_map[group.name] = group
                manager.screens = [FakeScreen(manager, index, manager.groups_map[name])
                                   for index, name in enumerate(("h", "f"))]
                for screen in manager.screens:
                    screen.get_rect = lambda screen=screen: ScreenRect(
                        screen.x, screen.y, screen.width, screen.height)
                manager.current_screen = manager.screens[0]
                manager._state.apply(manager)
                # Module reload replaces imported classes, so patch only at dispatch.
                with mock.patch.object(fixture.module("patches"), "Window", FakeWindow):
                    core.Core.on_config_load(fake_core, False)
                hook.fire("startup")
                for screen in manager.screens:
                    screen.group.layout_all()
                manager._state = None
            manager.load_config = rebuild
            manager.trace.clear()
            with mock.patch.object(fixture.module("patches"), "Window", FakeWindow):
                manager.reload_config()
            self.assertEqual(fake_core.update_client_lists.call_count, 1)
            self.assertEqual([window.snapshot() for window in windows], before)
            effects = window_effects(manager)
            self.assertTrue(all(event[0] == "window.focus" and event[1] == windows[2].wid
                                for event in effects), manager.trace)
            for window in windows:
                self.assertIs(window.group, manager.groups_map[window.group.name])
                self.assertIn(window, window.group.windows)
            self.assertEqual(manager.current_group.name, "f")
            self.assertIs(manager.current_window, windows[2])
            self.assertIn(tiled, manager.groups_map["o"].layout.clients.clients)
            self.assertEqual(manager.groups_map["scratchpad"].dropdowns["stardict"].window,
                             windows[0])


class X11TopologyTest(unittest.TestCase):
    def test_monadtall_runtime_partition_survives_reattachment(self):
        from libqtile.config import ScreenRect
        from libqtile.group import _Group
        from libqtile import layout
        from qtile_test_support import FakeScreen
        with OfflineQtile() as fixture:
            fixture.load()
            manager = fixture.manager
            manager._drag = None
            manager.core.name = "x11"
            patches = fixture.module("patches")
            patches.install(manager)
            group = _Group("h")
            group._configure([layout.MonadTall(border_width=0)], manager.config.floating_layout,
                             manager)
            manager.groups = [group]
            manager.groups_map = {"h": group}
            manager.screens = [FakeScreen(manager, 0, group)]
            manager.current_screen = manager.screens[0]
            windows = [FakeWindow(manager, index + 900, name="tiled", focused=index == 1)
                       for index in range(3)]
            for window in windows:
                window.floating = False
                group.tiled_windows.add(window)
            group.layout.clients.clients = windows[:]
            group.layout.clients.current_client = windows[1]
            group.layout.ratio, group.layout.align = .63, 1
            group.layout.relative_sizes, group.layout.do_normalize = [.3, .7], False
            rect = ScreenRect(0, 0, 1920, 1080)
            group.layout.layout(windows, rect)
            expected = [(window.x, window.y, window.width, window.height) for window in windows]
            fixture.module("runtime").capture_reload(manager)
            new = _Group("h")
            new._configure([layout.MonadTall(border_width=0)], manager.config.floating_layout,
                           manager)
            manager.groups, manager.groups_map = [new], {"h": new}
            manager.screens[0].group = new
            new.screen = manager.screens[0]
            manager._state = object()
            core = SimpleNamespace(qtile=manager, update_client_lists=mock.Mock(),
                fire_screen_change=mock.Mock(),
                conn=SimpleNamespace(enable_screen_change_notifications=mock.Mock()))
            with mock.patch.object(patches, "Window", FakeWindow):
                patches.on_config_load(core, False)
            new.layout.layout(windows, rect)
            self.assertEqual((new.layout.ratio, new.layout.align), (.63, 1))
            self.assertEqual(new.layout.relative_sizes, [.3, .7])
            self.assertEqual([(window.x, window.y, window.width, window.height)
                              for window in windows], expected)
            self.assertEqual(new.layout.clients.clients, windows)

    def test_tiled_client_selection_survives_a_focused_floating_overlay(self):
        from libqtile.group import _Group
        from libqtile import layout
        from qtile_test_support import FakeScreen
        with OfflineQtile() as fixture:
            fixture.load()
            manager = fixture.manager
            manager.core.name = "x11"
            patches = fixture.module("patches")
            patches.install(manager)
            group = _Group("h")
            group._configure([layout.Max()], manager.config.floating_layout, manager)
            manager.groups, manager.groups_map = [group], {"h": group}
            manager.screens = [FakeScreen(manager, 0, group)]
            manager.current_screen = manager.screens[0]
            tiled = [FakeWindow(manager, index + 950) for index in range(2)]
            for window in tiled:
                window.floating = False
                group.tiled_windows.add(window)
            group.layout.clients.clients = tiled[:]
            group.layout.clients.current_client = tiled[1]
            overlay = FakeWindow(manager, 952, focused=True)
            fixture.module("runtime").capture_reload(manager)
            new = _Group("h")
            new._configure([layout.Max()], manager.config.floating_layout, manager)
            manager.groups, manager.groups_map = [new], {"h": new}
            manager.screens[0].group = new
            new.screen = manager.screens[0]
            manager._state = object()
            core = SimpleNamespace(qtile=manager, update_client_lists=mock.Mock(),
                fire_screen_change=mock.Mock(),
                conn=SimpleNamespace(enable_screen_change_notifications=mock.Mock()))
            with mock.patch.object(patches, "Window", FakeWindow):
                patches.on_config_load(core, False)
            self.assertIs(new.current_window, overlay)
            self.assertIs(new.layout.clients.current_client, tiled[1])

    def test_visibility_and_geometry_reconcile_only_when_screen_context_changes(self):
        from libqtile.config import ScreenRect
        from libqtile.layout.floating import Floating

        cases = (("removed", "2", False, None), ("revealed", "other", True, (0, 0)),
                 ("reordered", "2", False, (0, 0)), ("unchanged", "2", False, (1920, 0)))
        for label, old_group, hidden, position in cases:
            with self.subTest(case=label), OfflineQtile() as fixture:
                fixture.load()
                manager = fixture.manager
                manager.rebuild()
                manager._drag = None
                manager.core.name = "x11"
                module = fixture.module("patches")
                module.install(manager)
                window = FakeWindow(manager, group=old_group)
                window.hidden = hidden
                window.x = 2050
                window.y = 90
                fixture.module("runtime").capture_reload(manager)
                state = fixture.module("runtime").get_state(manager)
                manager._state = object()
                group = window.group
                group.tiled_windows = set()
                group.layouts = []
                group.floating_layout = Floating(float_rules=[])
                group.windows = []
                if position is None:
                    group.screen = None
                else:
                    group.screen = SimpleNamespace(x=position[0], y=position[1],
                        dx=position[0], dy=position[1], width=1920, height=1080,
                        dwidth=1920, dheight=1080)
                # Other fixture groups need only empty bookkeeping in this adapter test.
                manager.groups = [group]
                core = SimpleNamespace(qtile=manager, update_client_lists=mock.Mock(),
                    fire_screen_change=mock.Mock(),
                    conn=SimpleNamespace(enable_screen_change_notifications=mock.Mock()))
                manager.trace.clear()
                with mock.patch.object(module, "Window", FakeWindow):
                    module.on_config_load(core, False)
                if group.screen is not None:
                    Floating.configure(group.floating_layout, window, ScreenRect(
                        group.screen.x, group.screen.y, 1920, 1080))
                effects = window_effects(manager)
                if label == "removed":
                    self.assertTrue(window.hidden)
                    self.assertEqual([event[0] for event in effects], ["window.hide"])
                elif label == "unchanged":
                    self.assertEqual(effects, [])
                    self.assertEqual((window.x, window.y), (2050, 90))
                else:
                    self.assertFalse(window.hidden)
                    self.assertGreaterEqual(window.x, group.screen.x)
                    self.assertLessEqual(window.x + window.width, group.screen.x + 1920)
                    self.assertIn("window.place", [event[0] for event in effects])
                    self.assertIn("window.unhide", [event[0] for event in effects])
                self.assertFalse(any(event[0] in {"window.focus", "window.kill", "spawn"}
                                     for event in manager.trace))


class X11ExpandedTopologyTest(unittest.TestCase):
    def test_expanded_geometry_tracks_screen_context_without_changing_restore_state(self):
        import contextlib
        from libqtile import layout
        from libqtile.backend.base import FloatStates
        from libqtile.config import ScreenRect
        from libqtile.group import _Group

        def screen(group, geometry, top):
            x, y, width, height = geometry
            result = SimpleNamespace(group=group, index=0, x=x, y=y, width=width,
                height=height, dx=x, dy=y + top, dwidth=width, dheight=height - top)
            result.get_rect = lambda: ScreenRect(
                result.dx, result.dy, result.dwidth, result.dheight)
            group.screen = result
            return result

        cases = (
            ("unchanged", (1920, 0, 1920, 1080), 44, (1920, 0, 1920, 1080), 44),
            ("resized", (0, 0, 1920, 1080), 44, (0, 0, 1280, 720), 44),
            ("repositioned", (1920, 0, 1920, 1080), 44, (0, 0, 1920, 1080), 44),
            ("work_area", (0, 0, 1920, 1080), 44, (0, 0, 1920, 1080), 88),
            ("revealed", None, 44, (0, 0, 1280, 720), 44),
            ("removed", (1920, 0, 1920, 1080), 44, None, 44),
        )
        for mode in (FloatStates.FULLSCREEN, FloatStates.MAXIMIZED):
            for label, old_rect, old_top, new_rect, new_top in cases:
                with self.subTest(mode=mode, case=label), OfflineQtile() as fixture:
                    fixture.load()
                    manager = fixture.manager
                    manager._drag = None
                    manager.core.name = "x11"
                    manager.core.masked = contextlib.nullcontext
                    manager.core.clear_focus = lambda: None
                    patches = fixture.module("patches")
                    patches.install(manager)

                    def groups():
                        floating = layout.Floating(float_rules=[], max_border_width=3,
                                                   fullscreen_border_width=2)
                        result = [_Group("h"), _Group("f")]
                        for group in result:
                            group._configure([layout.Max()], floating, manager)
                        manager.groups = result
                        manager.groups_map = {group.name: group for group in result}
                        return result

                    old, other = groups()
                    visible = old if old_rect is not None else other
                    manager.screens = [screen(visible, old_rect or (0, 0, 1920, 1080), old_top)]
                    manager.current_screen = manager.screens[0]
                    window = FakeWindow(manager, group="h")
                    original_rect = old_rect or (1920, 0, 1920, 1080)
                    x, y, width, height = original_rect
                    border = 2 if mode == FloatStates.FULLSCREEN else 3
                    if mode == FloatStates.MAXIMIZED:
                        y += old_top
                        height -= old_top
                    window.x, window.y = x, y
                    window.width, window.height = width - 2 * border, height - 2 * border
                    window._float_state = mode
                    window.saved_float_state = FloatStates.FLOATING
                    restore = (37, 59, 640, 480)
                    window.base_x, window.base_y, window.base_width, window.base_height = restore
                    window._float_width, window._float_height = 640, 480
                    fixture.module("runtime").capture_reload(manager)
                    new, other = groups()
                    visible = new if new_rect is not None else other
                    manager.screens = [screen(visible, new_rect or (0, 0, 1920, 1080), new_top)]
                    manager.current_screen = manager.screens[0]
                    manager._state = object()
                    core = SimpleNamespace(qtile=manager, update_client_lists=mock.Mock(),
                        fire_screen_change=mock.Mock(),
                        conn=SimpleNamespace(enable_screen_change_notifications=mock.Mock()))
                    before = window.snapshot()
                    manager.trace.clear()
                    with mock.patch.object(patches, "Window", FakeWindow):
                        patches.on_config_load(core, False)
                    # Production final draw: layout.show then group.layout_all.
                    for output in manager.screens:
                        output.group.layout.show(output.get_rect())
                        output.group.layout_all()
                    self.assertIs(window._float_state, mode)
                    self.assertIs(window.saved_float_state, FloatStates.FLOATING)
                    self.assertEqual((window.base_x, window.base_y, window.base_width,
                                      window.base_height), restore)
                    self.assertEqual((window._float_width, window._float_height), (640, 480))
                    if new_rect is None:
                        self.assertTrue(window.hidden)
                    else:
                        x, y, width, height = new_rect
                        if mode == FloatStates.MAXIMIZED:
                            y += new_top
                            height -= new_top
                        self.assertEqual((window.x, window.y, window.width, window.height),
                                         (x, y, width - 2 * border, height - 2 * border))
                        self.assertFalse(window.hidden)
                    unchanged = label == "unchanged" or (
                        label == "work_area" and mode == FloatStates.FULLSCREEN)
                    if unchanged:
                        self.assertEqual(window.snapshot(), before)
                        self.assertEqual(window_effects(manager), [])
                    self.assertFalse(any(event[0] in {
                        "window.focus", "window.bring_to_front", "window.kill", "spawn"
                    } for event in manager.trace))


class ReloadLifecycleTest(unittest.TestCase):
    def setUp(self):
        self.fixture = self.enterContext(OfflineQtile())
        self.manager = self.fixture.manager
        self.entry = self.fixture.load()
        # Import the real split modules; do not strip AST nodes or replace Qtile.
        self.runtime = self.fixture.module("runtime")
        self.scratchpads = self.fixture.module("scratchpads")
        self.patches = self.fixture.module("patches")
        self.manager.rebuild()
        self.manager.trace.clear()

    def attach(self, window, name="chatgpt", previous=None):
        scratchpad = self.manager.groups_map["scratchpad"]
        dropdown = self.scratchpads.attach_existing(scratchpad, name, window, previous=previous)
        self.assertIsInstance(dropdown, DropDownToggler)
        self.assertIs(scratchpad.dropdowns[name], dropdown)
        return dropdown

    def test_passive_attach_and_actual_reload_state_matrix(self):
        cases = (
            ("hidden", "scratchpad", False, 0),
            ("shown", "h", True, 0),
            ("shown_unfocused", "h", False, 0),
            ("custom_geometry", "h", True, 0),
            ("other_group", "other", False, 0),
            ("secondary_screen", "2", False, 0),
            ("secondary_screen_active", "2", True, 1),
        )
        for label, group, focused, current_screen in cases:
            with self.subTest(case=label), OfflineQtile() as fixture:
                fixture.load()
                manager = fixture.manager
                manager.rebuild()
                manager.current_screen = manager.screens[current_screen]
                window = FakeWindow(manager, group=group, focused=focused)
                window.x, window.y, window.width, window.height = 1933, 117, 731, 509
                before = window.snapshot()
                module = fixture.module("scratchpads")
                manager.trace.clear()
                dropdown = module.attach_existing(
                    manager.groups_map["scratchpad"], "chatgpt", window
                )
                dropdown.geometry = (0.13, 0.21, 0.51, 0.62)
                self.assertEqual(window_effects(manager), [], manager.trace)
                self.assertEqual(window.snapshot(), before)
                manager.reload_config()
                restored = manager.groups_map["scratchpad"].dropdowns["chatgpt"]
                self.assertIs(restored.window, window)
                self.assertEqual(restored.geometry, (0.13, 0.21, 0.51, 0.62))
                self.assertEqual(window.snapshot(), before)
                self.assertEqual(window_effects(manager), [], manager.trace)
                native_events = [event[0] for event in manager.trace]
                self.assertIn("native.finalize", native_events)
                self.assertIn("fixture.rebuild_groups_and_screens", native_events)
                self.assertIn("native.screen.set_group", native_events)
                self.assertIn("native.focus_screen", native_events)
                self.assertFalse(any(event[0] == "spawn" for event in manager.trace))

    def test_native_restart_state_stays_serializable_and_uses_native_match_restore(self):
        window = FakeWindow(self.manager, group="scratchpad")
        self.attach(window)
        scratchpad = self.manager.groups_map["scratchpad"]
        state = QtileState(self.manager, restart=True)
        self.assertEqual(state.scratchpads["scratchpad"], NATIVE_GET_STATE(scratchpad))
        self.assertEqual(state.scratchpads["scratchpad"], [("chatgpt", window.wid, False)])
        self.manager.rebuild()
        state.apply(self.manager)
        scratchpad = self.manager.groups_map["scratchpad"]
        self.assertIn("chatgpt", scratchpad._spawned)
        self.assertIn("chatgpt", scratchpad._to_hide)
        self.assertEqual(scratchpad.dropdowns, {})
        self.assertEqual(window_effects(self.manager), [])

    def test_overlapping_matchers_cannot_give_one_window_two_owners(self):
        from libqtile.config import Match
        window = FakeWindow(self.manager, name="shared")
        scratchpad = self.manager.groups_map["scratchpad"]
        for name in ("ioa", "stardict"):
            scratchpad._dropdownconfig[name].match = Match(title="shared")
        self.scratchpads.recover_windows(self.manager)
        self.scratchpads.recover_windows(self.manager)
        owners = [name for name, dropdown in scratchpad.dropdowns.items()
                  if dropdown.window is window]
        self.assertEqual(len(owners), 1)
        other = "stardict" if owners[0] == "ioa" else "ioa"
        with self.assertRaisesRegex(ValueError, "belongs|bound"):
            self.scratchpads.adopt_window(self.manager, other)
        self.assertEqual(window_effects(self.manager), [])

    def test_cold_managed_discovery_is_passive_before_startup(self):
        self.runtime.get_state(self.manager)["initializing"] = True
        window = FakeWindow(self.manager, name="iOA", group="2")
        before = window.snapshot()
        hook.fire("client_managed", window)
        self.assertIs(self.manager.groups_map["scratchpad"].dropdowns["ioa"].window, window)
        self.assertEqual(window.snapshot(), before)
        self.assertEqual(window_effects(self.manager), [])

    def test_pending_launch_survives_reload_without_respawn(self):
        scratchpad = self.manager.groups_map["scratchpad"]
        scratchpad.dropdown_toggle("chatgpt")
        pending = scratchpad._spawned["chatgpt"]
        scratchpad._to_hide.append("chatgpt")
        self.manager.trace.clear()
        self.manager.reload_config()
        restored = self.manager.groups_map["scratchpad"]
        self.assertIs(restored._spawned["chatgpt"], pending)
        self.assertIn("chatgpt", restored._to_hide)
        restored.dropdown_toggle("chatgpt")
        self.assertFalse(any(event[0] == "spawn" for event in self.manager.trace))
        self.assertEqual(window_effects(self.manager), [])
        callbacks = hook.subscriptions.get("qtile", {}).get("client_new", [])
        self.assertIn(restored.on_client_new, callbacks)
        self.assertNotIn(scratchpad.on_client_new, callbacks)

    def test_preexisting_native_signal_callback_refreshes_snapshot_on_every_reload(self):
        window = FakeWindow(self.manager, group="scratchpad")
        self.attach(window)
        NATIVE_RELOAD(self.manager)
        self.manager._state = None
        self.manager.groups_map["scratchpad"].dropdown_toggle("webchat")
        pending = self.manager.groups_map["scratchpad"]._spawned["webchat"]
        self.manager.trace.clear()
        NATIVE_RELOAD(self.manager)
        restored = self.manager.groups_map["scratchpad"]
        self.assertIs(restored.dropdowns["chatgpt"].window, window)
        self.assertIs(restored._spawned["webchat"], pending)
        self.assertEqual(window_effects(self.manager), [])
        self.assertFalse(any(event[0] == "spawn" for event in self.manager.trace))

    def test_native_first_migration_preserves_pending_dropdown_and_shell(self):
        import types
        from libqtile.config import Match
        from libqtile.scratchpad import ScratchPad
        from qtile_test_support import FakeManager

        with OfflineQtile() as fixture:
            manager = fixture.manager
            sys.path.insert(0, str(manager.config.file_path.rsplit("/", 1)[0]))
            declarations = fixture.module("declarations")
            legacy = ScratchPad("scratchpad", declarations.build_dropdowns(declarations.load()))
            legacy.qtile = manager
            manager.groups = [group for group in manager.groups if group.name != "scratchpad"]
            manager.groups.append(legacy)
            manager.groups_map["scratchpad"] = legacy
            legacy.dropdown_toggle("chatgpt")
            pending = legacy._spawned["chatgpt"]
            shell_pending = (Match(net_wm_pid=999), 2)
            legacy_module = types.ModuleType("config")
            legacy_module.__file__ = manager.config.file_path
            legacy_module.__spec__ = importlib.util.spec_from_file_location(
                "config", manager.config.file_path)
            legacy_module.shell = SimpleNamespace(shell=None, _spawned=shell_pending)
            sys.modules["config"] = legacy_module
            # Enter the native function already resolved by the previous config.
            manager.trace.clear()
            NATIVE_RELOAD(manager)
            restored = manager.groups_map["scratchpad"]
            self.assertIs(restored._spawned["chatgpt"], pending)
            holder = fixture.module("scratchpads").shell_holder(manager)
            self.assertIs(holder._spawned, shell_pending)
            restored.dropdown_toggle("chatgpt")
            holder.toggle_left()
            self.assertFalse(any(event[0] == "spawn" for event in manager.trace))
            self.assertIn(restored.on_client_new,
                          hook.subscriptions.get("qtile", {}).get("client_new", []))

    def test_recycled_window_id_cannot_restore_an_old_object(self):
        old = FakeWindow(self.manager, group="scratchpad")
        self.attach(old)
        replacement = FakeWindow(self.manager, wid=old.wid, group="other")
        before = replacement.snapshot()
        self.manager.trace.clear()
        self.manager.reload_config()
        dropdown = self.manager.groups_map["scratchpad"].dropdowns.get("chatgpt")
        self.assertIsNone(dropdown)
        self.assertEqual(replacement.snapshot(), before)
        self.assertEqual(window_effects(self.manager), [])

    def test_previous_toggler_for_another_object_is_rejected(self):
        old = FakeWindow(self.manager, group="scratchpad")
        previous = self.attach(old)
        replacement = FakeWindow(self.manager, wid=old.wid, group="other")
        scratchpad = self.manager.groups_map["scratchpad"]
        scratchpad.dropdowns.clear()
        self.manager.trace.clear()
        try:
            result = self.scratchpads.attach_existing(
                scratchpad, "chatgpt", replacement, previous=previous
            )
        except (ValueError, RuntimeError):
            result = None
        self.assertIsNone(result)
        self.assertNotIn("chatgpt", scratchpad.dropdowns)
        self.assertEqual(window_effects(self.manager), [])

    def test_shell_duplicate_recovery_is_passive_and_idempotent(self):
        first = FakeWindow(self.manager, wid=201, name="urxvt_scratchpad")
        second = FakeWindow(self.manager, wid=202, name="urxvt_scratchpad", focused=True)
        holder = self.scratchpads.ShellHolder()
        before = (first.snapshot(), second.snapshot())
        holder.recover([first, second])
        chosen = holder.shell.window
        holder.recover([second, first])
        self.assertIs(holder.shell.window, chosen)
        self.assertEqual((first.snapshot(), second.snapshot()), before)
        self.assertEqual(window_effects(self.manager), [])
        self.assertFalse(any(event[0] == "spawn" for event in self.manager.trace))

    def test_config_double_evaluation_has_no_patch_chains_or_hook_leaks(self):
        self.assertIsNot(Qtile.reload_config, NATIVE_RELOAD)
        wrapper = Qtile.reload_config
        self.manager.reload_config()
        expected = hook_counts()
        state = self.runtime.get_state(self.manager)
        marker = object()
        state["offline_fixture_marker"] = marker
        for _ in range(3):
            self.manager.trace.clear()
            self.manager.reload_config()
            self.assertIs(Qtile.reload_config, wrapper)
            self.assertTrue(hook_counts())
            callbacks = hook.subscriptions.get("qtile", {})
            installed_runtime = self.fixture.module("runtime")
            for event, callback in (
                ("startup", installed_runtime.on_startup),
                ("screens_reconfigured", installed_runtime.on_screens_reconfigured),
                ("client_managed", installed_runtime.after_window_created),
                ("client_killed", installed_runtime.window_killed),
                ("client_focus", installed_runtime.client_focused),
            ):
                self.assertIn(callback, callbacks.get(event, []), event)
            self.assertEqual(hook_counts(), expected)
            self.assertIs(self.fixture.module("runtime").get_state(self.manager), state)
            self.assertIs(state["offline_fixture_marker"], marker)
            self.assertEqual(sum(event[0] == "native.finalize" for event in self.manager.trace), 1)
            self.assertEqual(window_effects(self.manager), [])

    def test_delayed_input_callback_is_fenced_after_reload(self):
        bindings = self.fixture.module("bindings")
        query = SimpleNamespace(reply=lambda: SimpleNamespace(keys=[0] * 32))
        self.manager.core.qtile = self.manager
        self.manager.core.conn = SimpleNamespace(
            keysym_to_keycode=lambda keysym: [42],
            conn=SimpleNamespace(core=SimpleNamespace(QueryKeymap=lambda: query)),
        )
        command = bindings.defer_inputstr("0", "offline text")
        command.args[0](self.manager)
        bindings.handle_key_release(self.manager.core, SimpleNamespace(detail=42))
        self.assertTrue(self.manager.timers, "release must schedule the deferred callback")
        timers = self.manager.timers[:]
        self.manager.reload_config()
        self.manager.trace.clear()
        for timer in timers:
            timer.fire_even_if_cancelled()
        self.assertFalse(any(event[0] == "spawn" for event in self.manager.trace))
        self.assertEqual(window_effects(self.manager), [])

    def test_retired_refresh_commands_are_removed_and_reload_command_survives(self):
        # Simulate upgrading from a live Qtile process that exposed the retired refresh commands.
        Qtile.config_plan = lambda self: None
        Qtile.config_apply = lambda self, digest: None
        Qtile._commands = {**getattr(Qtile, "_commands", {}),
                           "config_plan": Qtile.config_plan,
                           "config_apply": Qtile.config_apply}
        state = self.runtime.get_state(self.manager)
        state["declarations"] = {"dropdowns": []}
        state["source_digest"] = {"legacy": "0"}
        # A rejected preflight reload must not strip the running process's commands prematurely.
        with mock.patch.object(self.manager.config, "validate", side_effect=ValueError("bad")):
            self.manager.reload_config()
        self.assertIn("config_plan", Qtile._commands)
        self.assertTrue(hasattr(Qtile, "config_plan"))
        for _ in range(2):
            self.manager.reload_config()
            self.manager._commands = Qtile._commands
            for retired in ("config_plan", "config_apply"):
                self.assertNotIn(retired, self.manager.commands())
                self.assertFalse(hasattr(Qtile, retired))
            for legacy_key in ("declarations", "source_digest"):
                self.assertNotIn(legacy_key, state)
            for expected in ("reload_config", "prepare_ordinary_window", "activate_ordinary_window"):
                self.assertIn(expected, self.manager.commands())

    def test_full_reload_loads_once_and_reinstalls_exact_hooks_after_native_clear(self):
        from libqtile.confreader import Config
        original_load = Config.load
        original_clear = hook.clear
        events = []

        def load(config):
            events.append("load")
            result = original_load(config)
            # Config.load reloads the module, replacing any earlier spy.
            runtime = self.fixture.module("runtime")
            install = runtime.install_hooks

            def reinstall(manager):
                events.append("install")
                self.assertIn("clear", events)
                return install(manager)

            self.enterContext(mock.patch.object(runtime, "install_hooks", reinstall))
            return result

        def clear():
            events.append("clear")
            original_clear()
            self.assertEqual(hook_counts(), {})

        with mock.patch.object(Config, "load", load), \
                mock.patch.object(hook, "clear", clear):
            self.manager.reload_config()
        self.assertEqual(events, ["load", "clear", "install"])
        runtime = self.fixture.module("runtime")
        self.assertEqual(hook.subscriptions.get("qtile", {}), {
            "startup": [runtime.on_startup],
            "startup_complete": [runtime.on_startup_complete],
            "startup_once": [runtime.startup_once],
            "screens_reconfigured": [runtime.on_screens_reconfigured],
            "group_window_add": [runtime.on_group_window_add],
            "group_window_remove": [runtime.publish_desktop_dock_hook],
            "layout_change": [runtime.publish_desktop_dock_hook],
            "client_new": [runtime.before_window_created],
            "client_managed": [runtime.after_window_created],
            "client_killed": [runtime.window_killed],
            "client_focus": [runtime.client_focused],
            "client_name_updated": [runtime.publish_desktop_dock_hook],
            "client_urgent_hint_changed": [runtime.publish_desktop_dock_hook],
            "focus_change": [runtime.sync_esc_close_hook, runtime.publish_desktop_dock_hook],
            "float_change": [runtime.sync_esc_close_hook, runtime.publish_desktop_dock_hook],
            "setgroup": [
                runtime.sync_esc_close_hook,
                runtime.sweep_tooltips_hook,
                runtime.publish_desktop_dock_hook,
            ],
            "current_screen_change": [
                runtime.sync_esc_close_hook,
                runtime.publish_desktop_dock_hook,
            ],
        })

    def test_rebuild_failure_is_observable_and_next_reload_recovers_original_bindings(self):
        window = FakeWindow(self.manager, group="scratchpad")
        self.attach(window)
        state = self.runtime.get_state(self.manager)
        pending = self.manager.groups_map["scratchpad"]
        pending.dropdown_toggle("webchat")
        waiter = pending._spawned["webchat"]
        original_load_config = self.manager.load_config
        calls = []

        def fail_once(initial=False):
            calls.append("rebuild")
            original_load_config(initial)
            if len(calls) == 1:
                self.manager._state = object()
                raise RuntimeError("offline backend failed after state creation")

        notifications = []

        def notify(*args, **kwargs):
            notifications.append(args)

        with mock.patch.object(self.manager, "load_config", fail_once), \
                mock.patch("libqtile.utils.send_notification", side_effect=notify):
            with self.assertRaisesRegex(RuntimeError, "offline backend failed"):
                self.manager.reload_config()
            self.assertIsNone(self.manager._state)
            self.assertFalse(state["reload_active"])
            self.assertIn("offline backend failed", state["reload_failure"])
            self.assertIsNotNone(state["reload_snapshot"])
            self.manager.trace.clear()
            self.manager.reload_config()
        self.assertEqual(calls, ["rebuild", "rebuild"])
        self.assertTrue(notifications)
        self.assertNotIn("reload_failure", state)
        self.assertIsNone(self.manager._state)
        restored = self.manager.groups_map["scratchpad"]
        self.assertIs(restored.dropdowns["chatgpt"].window, window)
        self.assertIs(restored._spawned["webchat"], waiter)
        self.assertEqual(window_effects(self.manager), [])

    def test_pending_client_consumed_in_failure_frame_is_not_resurrected_on_retry(self):
        scratchpad = self.manager.groups_map["scratchpad"]
        scratchpad.dropdown_toggle("chatgpt")
        original = self.manager.load_config
        calls = []

        def fail_once(initial=False):
            original(initial)
            calls.append(1)
            if len(calls) == 1:
                raise RuntimeError("offline failure interval")

        with mock.patch.object(self.manager, "load_config", fail_once), \
                mock.patch("libqtile.utils.send_notification"):
            with self.assertRaisesRegex(RuntimeError, "offline failure interval"):
                self.manager.reload_config()
            client = FakeWindow(self.manager, wid=881)
            client.get_wm_class = lambda: ("chatgpt",)
            client.keep_above = lambda: None
            with mock.patch.object(hook.logger, "exception",
                                   side_effect=AssertionError("hook callback failed")):
                hook.fire("client_new", client)
                hook.fire("client_managed", client)
            failed_group = self.manager.groups_map["scratchpad"]
            self.assertIs(failed_group.dropdowns["chatgpt"].window, client)
            self.assertNotIn("chatgpt", failed_group._spawned)
            self.manager.trace.clear()
            self.manager.reload_config()
        restored = self.manager.groups_map["scratchpad"]
        self.assertIs(restored.dropdowns["chatgpt"].window, client)
        self.assertNotIn("chatgpt", restored._spawned)
        self.assertFalse(any(event[0] == "spawn" for event in self.manager.trace))
        self.assertEqual(window_effects(self.manager), [])

    def test_arrival_after_failure_before_restore_is_passively_bound_on_retry(self):
        from libqtile.scratchpad import ScratchPad
        scratchpad = self.manager.groups_map["scratchpad"]
        scratchpad.dropdown_toggle("chatgpt")
        original = self.manager.load_config
        calls = []

        def fail_before_restore(initial=False):
            calls.append(1)
            if len(calls) == 1:
                self.manager.config.load()
                self.manager.rebuild()
                raise RuntimeError("offline before restore")
            original(initial)

        with mock.patch.object(self.manager, "load_config", fail_before_restore), \
                mock.patch("libqtile.utils.send_notification"):
            with self.assertRaisesRegex(RuntimeError, "offline before restore"):
                self.manager.reload_config()
            client = FakeWindow(self.manager, wid=882)
            client.get_wm_class = lambda: ("chatgpt",)
            client.keep_above = lambda: None
            hook.fire("client_new", client)
            hook.fire("client_managed", client)
            self.manager.trace.clear()
            self.manager.reload_config()
        restored = self.manager.groups_map["scratchpad"]
        self.assertIs(restored.dropdowns["chatgpt"].window, client)
        self.assertNotIn("chatgpt", restored._spawned)
        self.assertEqual(window_effects(self.manager), [])

    def test_preflight_validate_failure_restores_config_identity_without_teardown(self):
        window = FakeWindow(self.manager, group="h", focused=True)
        self.attach(window)
        config = self.manager.config
        before = vars(config).copy()
        before_window = window.snapshot()
        sentinel = object()
        original_load = config.load

        def candidate_load():
            original_load()
            config.wmname = sentinel
            config.offline_candidate_only = sentinel

        with mock.patch.object(config, "load", candidate_load), \
                mock.patch.object(config, "validate", side_effect=ValueError("offline invalid")):
            expected = vars(config).copy()
            self.manager.reload_config()
            self.assertEqual(set(vars(config)), set(expected))
            for name, value in expected.items():
                self.assertIs(vars(config)[name], value, name)
        self.assertIs(self.manager.config, config)
        self.assertEqual(set(vars(config)), set(before))
        for name, value in before.items():
            self.assertIs(vars(config)[name], value, name)
        self.assertEqual(window.snapshot(), before_window)
        self.assertEqual(window_effects(self.manager), [])
        self.assertFalse(any(event[0] in {
            "native.finalize", "native.ungrab_keys", "native.load_config.adapter"
        } for event in self.manager.trace), self.manager.trace)
        self.assertFalse(self.runtime.get_state(self.manager)["reload_active"])

    def test_shell_instances_rebind_to_new_classes_preserving_window_and_pending(self):
        from libqtile.config import Match
        window = FakeWindow(self.manager, name="urxvt_scratchpad", group="scratchpad")
        holder = self.scratchpads.shell_holder(self.manager)
        holder.recover([window])
        pending = (Match(net_wm_pid=999), 2)
        holder._spawned = pending
        old_shell, old_class, old_holder_class = holder.shell, type(holder.shell), type(holder)
        before = window.snapshot()
        self.manager.reload_config()
        current = self.fixture.module("scratchpads")
        rebound = current.shell_holder(self.manager)
        self.assertIs(type(rebound), current.ShellHolder)
        self.assertIs(type(rebound.shell), current.Shell)
        self.assertIsNot(type(rebound), old_holder_class)
        self.assertIsNot(type(rebound.shell), old_class)
        self.assertIsNot(rebound.shell, old_shell)
        self.assertIs(rebound.shell.window, window)
        self.assertIs(rebound._spawned, pending)
        self.assertEqual(window.snapshot(), before)
        self.assertEqual(window_effects(self.manager), [])
        self.assertFalse(any(event[0] == "spawn" for event in self.manager.trace))

    def test_pending_client_arrives_after_reload_consumed_once_then_close_and_reopen(self):
        for late_class in (False, True):
            with self.subTest(late_class=late_class):
                fixture = self.fixture
                manager = self.manager
                scratchpad = manager.groups_map["scratchpad"]
                scratchpad.dropdown_toggle("chatgpt")
                pending = scratchpad._spawned["chatgpt"]
                manager.trace.clear()
                manager.reload_config()
                restored = manager.groups_map["scratchpad"]
                self.assertIs(restored._spawned["chatgpt"], pending)
                runtime = fixture.module("runtime")
                self.assertEqual(hook.subscriptions["qtile"]["client_new"],
                                 [runtime.before_window_created, restored.on_client_new])
                client = FakeWindow(manager, wid=801)
                classes = [] if late_class else ["chatgpt"]
                client.get_wm_class = lambda: tuple(classes)
                client.keep_above = lambda: client.effect("keep_above")
                # hook.fire logs callback exceptions; make them fail the test as well.
                with mock.patch.object(hook.logger, "exception",
                                       side_effect=AssertionError("hook callback failed")):
                    hook.fire("client_new", client)
                    if late_class:
                        self.assertIs(restored._spawned["chatgpt"], pending)
                        self.assertNotIn("chatgpt", restored.dropdowns)
                        classes.append("chatgpt")
                    hook.fire("client_managed", client)
                    self.assertNotIn("chatgpt", restored._spawned)
                    self.assertEqual(hook.subscriptions["qtile"]["client_new"],
                                     [runtime.before_window_created])
                    dropdown = restored.dropdowns["chatgpt"]
                    self.assertIs(dropdown.window, client)
                    effects = window_effects(manager)[:]
                    hook.fire("client_new", client)
                    hook.fire("client_managed", client)
                    self.assertIs(restored.dropdowns["chatgpt"], dropdown)
                    self.assertEqual([event for event in window_effects(manager)[len(effects):]
                                      if event[0] != "window.keep_above"], [])
                    hook.fire("client_killed", client)
                self.assertNotIn("chatgpt", restored.dropdowns)
                self.assertNotIn(restored.on_client_killed,
                                 hook.subscriptions["qtile"].get("client_killed", []))
                manager.windows_map.pop(client.wid)
                client.group.windows.remove(client)
                manager.trace.clear()
                restored.dropdown_toggle("chatgpt")
                restored.dropdown_toggle("chatgpt")
                self.assertEqual([event for event in manager.trace if event[0] == "spawn"],
                                 [("spawn", restored._dropdownconfig["chatgpt"].command)])
                self.assertEqual(hook.subscriptions["qtile"]["client_new"],
                                 [runtime.before_window_created, restored.on_client_new])
                replacement = FakeWindow(manager, wid=802)
                replacement.get_wm_class = lambda: ("chatgpt",)
                replacement.keep_above = lambda: replacement.effect("keep_above")
                with mock.patch.object(hook.logger, "exception",
                                       side_effect=AssertionError("hook callback failed")):
                    hook.fire("client_new", replacement)
                    hook.fire("client_managed", replacement)
                    self.assertIs(restored.dropdowns["chatgpt"].window, replacement)
                    self.assertIsNot(restored.dropdowns["chatgpt"], dropdown)
                    self.assertNotIn("chatgpt", restored._spawned)
                    hook.fire("client_killed", replacement)
                manager.windows_map.pop(replacement.wid)
                replacement.group.windows.remove(replacement)
                self.assertEqual(hook.subscriptions["qtile"]["client_new"],
                                 [runtime.before_window_created])

    def test_preflight_import_failure_has_no_window_or_native_rebuild_effects(self):
        window = FakeWindow(self.manager, group="h", focused=True)
        self.attach(window)
        before = window.snapshot()
        self.manager.trace.clear()
        with mock.patch.object(importlib, "reload", side_effect=ImportError("offline preflight")):
            self.manager.reload_config()
        self.assertEqual(window.snapshot(), before)
        self.assertEqual(window_effects(self.manager), [])
        self.assertFalse(any(event[0] in {
            "native.finalize", "native.ungrab_keys", "native.load_config.adapter"
        } for event in self.manager.trace), self.manager.trace)


if __name__ == "__main__":
    unittest.main()
