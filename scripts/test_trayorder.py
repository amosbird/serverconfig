#!/usr/bin/env python3

import pathlib
import sys
import types
import unittest

import xcffib.xproto

ROOT = pathlib.Path(__file__).parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

import trayorder

OTHERS = ["iOALinux", "Telegram", "flameshot", "copyq"]
TAIL = [
    "fcitx5-indicator",
    "network-indicator",
    "bluetooth-indicator",
    "gpu-indicator",
    "battery-indicator",
]
TAIL += ["clock-indicator", "clock-indicator"]


class Tray:
    """A stand-in tray: an icon that docks takes the lowest free slot.

    When `compacts=True` (stalonetray's default shrink-back mode), leaving
    closes gaps immediately so remaining icons shift left before the next
    check.
    """

    def __init__(self, row=(), compacts=True):
        self.compacts = compacts
        self.slots = list(row)
        self.steps = []
        self.leaves = 0
        trayorder.GLib.timeout_add = lambda delay, callback: self.steps.append((delay, callback))

    @property
    def row(self):
        if self.slots is None:
            return None
        return [instance for instance in self.slots if instance is not None]

    def take(self, instance, count):
        if self.slots is None:
            return
        for _ in range(count):
            if None in self.slots:
                self.slots[self.slots.index(None)] = instance
            else:
                self.slots.append(instance)

    def free(self, instance):
        self.leaves += 1
        if self.slots is None:
            return
        self.slots = [None if slot == instance else slot for slot in self.slots]
        if self.compacts:
            self.slots = [slot for slot in self.slots if slot is not None]

    def tail(self, instance):
        slots = trayorder.SLOTS[instance]
        tail = trayorder.Tail(
            instance,
            lambda: self.take(instance, slots),
            lambda: self.free(instance),
        )
        tail.row.instances = lambda: self.row
        return tail

    def tails(self, instances=trayorder.ORDER):
        return [self.tail(instance) for instance in instances]

    def round(self, tails):
        """Every indicator reads the row, then the icons move."""
        if self.compacts and self.slots:
            self.slots = [slot for slot in self.slots if slot is not None]
        for tail in tails:
            tail.check()
        steps = sorted(self.steps, key=lambda step: step[0])
        self.steps = []
        for _delay, callback in steps:
            callback()
        return [delay for delay, _callback in steps if delay > trayorder.DECIDE_MS]

    def ready(self, tails, seen=True):
        """Indicators that are docked, with the row as they last saw it."""
        for tail in tails:
            tail.docked = True
            tail.before = list(self.row) if seen and self.row is not None else None
        return tails


class TrayOrderTest(unittest.TestCase):
    def setUp(self):
        timeout_add = trayorder.GLib.timeout_add
        schedule = trayorder.Tail.schedule
        self.addCleanup(setattr, trayorder.GLib, "timeout_add", timeout_add)
        self.addCleanup(setattr, trayorder.Tail, "schedule", schedule)
        # The periodic check drives itself; the tests call it.
        trayorder.Tail.schedule = lambda self: None

    def test_the_agreed_order_of_the_right_hand_icons(self):
        self.assertEqual(
            trayorder.ORDER,
            (
                "fcitx5-indicator",
                "network-indicator",
                "bluetooth-indicator",
                "gpu-indicator",
                "battery-indicator",
                "clock-indicator",
            ),
        )
        # The clock is drawn as one card across two slots.
        self.assertEqual(trayorder.SLOTS["clock-indicator"], 2)

    def test_only_the_icons_that_are_docked_are_expected(self):
        # Every indicator starts and stops on its own.
        self.assertEqual(
            trayorder.expected_tail(["copyq", "clock-indicator", "fcitx5-indicator"]),
            ["fcitx5-indicator", "clock-indicator", "clock-indicator"],
        )
        self.assertEqual(trayorder.expected_tail(["copyq", "flameshot"]), [])
        self.assertTrue(trayorder.sorted_row(OTHERS + TAIL))
        self.assertFalse(trayorder.sorted_row(OTHERS + TAIL + ["Telegram"]))

    def test_nothing_docks_before_the_applications_have_stopped_arriving(self):
        # This is the login race: every slot an application takes later is one
        # beyond ours, and there is no getting back in front of it.
        tray = Tray([])
        tails = tray.tails()
        tray.round(tails)
        self.assertEqual(tray.row, [])
        tray.slots += ["iOALinux", "flameshot"]
        tray.round(tails)
        self.assertEqual(tray.row, ["iOALinux", "flameshot"])
        tray.slots += ["copyq"]
        tray.round(tails)
        self.assertEqual(tray.row, ["iOALinux", "flameshot", "copyq"])
        # The row has not moved since the last look, so the icons take it.
        tray.round(tails)
        self.assertEqual(tray.row, ["iOALinux", "flameshot", "copyq"] + TAIL)

    def test_a_row_that_already_ends_in_order_is_left_alone(self):
        tray = Tray(OTHERS + TAIL)
        tails = tray.ready(tray.tails())
        self.assertEqual(tray.round(tails), [])
        self.assertEqual(tray.row, OTHERS + TAIL)

    def test_icons_that_docked_out_of_order_sort_themselves_out(self):
        # The slots at the end are ours, but the login race filled them in
        # the order the indicators happened to come up, halves and all.
        tray = Tray(
            [
                "iOALinux",
                "flameshot",
                "copyq",
                "clock-indicator",
                "battery-indicator",
                "gpu-indicator",
                "network-indicator",
                "clock-indicator",
                "bluetooth-indicator",
                "fcitx5-indicator",
            ]
        )
        tails = tray.ready(tray.tails())
        delays = tray.round(tails)  # leaves and docks back in ORDER within one check window
        self.assertEqual(tray.row, ["iOALinux", "flameshot", "copyq"] + TAIL)
        self.assertEqual(delays, sorted(delays))
        self.assertEqual(len(delays), len(trayorder.ORDER))
        leaves_after = tray.leaves
        self.assertEqual(tray.round(tails), [])  # row changed; settle
        self.assertEqual(tray.round(tails), [])  # sorted; quiet
        self.assertEqual(tray.leaves, leaves_after)

    def test_indicators_that_are_not_running_leave_a_gap_in_the_order(self):
        running = ["bluetooth-indicator", "clock-indicator"]
        tray = Tray(["copyq", "clock-indicator", "clock-indicator", "bluetooth-indicator"])
        tails = tray.ready(tray.tails(running))
        for _ in range(3):
            tray.round(tails)
        self.assertEqual(tray.row, ["copyq", "bluetooth-indicator"] + ["clock-indicator"] * 2)

    def test_a_row_that_is_still_moving_is_not_judged(self):
        tray = Tray(OTHERS + TAIL)
        tails = tray.ready(tray.tails(), seen=False)
        # The first look has nothing to compare against, and by the second
        # the row has moved, so neither says anything about the order.
        self.assertEqual(tray.round(tails), [])
        tray.slots += ["Telegram"]
        self.assertEqual(tray.round(tails), [])
        self.assertEqual(tray.row, OTHERS + TAIL + ["Telegram"])

    def test_an_icon_the_tray_dropped_is_docked_again(self):
        tray = Tray(OTHERS + ["fcitx5-indicator", "bluetooth-indicator"])
        (tail,) = tray.ready([tray.tail("clock-indicator")])
        for _ in range(3):
            tray.round([tail])
        self.assertEqual(tray.row[-2:], ["clock-indicator", "clock-indicator"])

    def test_the_icons_leave_a_tray_that_is_gone_rather_than_follow_it_back(self):
        tray = Tray(OTHERS + TAIL)
        tails = tray.ready(tray.tails())
        tray.slots = None  # the tray died and took the row with it
        tray.round(tails)
        self.assertEqual([tail.docked for tail in tails], [False] * len(tails))
        tray.slots = list(OTHERS)  # a new tray, with the applications back
        tray.round(tails)
        self.assertEqual(tray.row, OTHERS)
        tray.round(tails)
        self.assertEqual(tray.row, OTHERS + TAIL)

    def test_a_late_docking_app_is_moved_before_the_tail_without_restarting_tray(self):
        tray = Tray(["iOALinux", "flameshot", "copyq"] + TAIL + ["Telegram"], compacts=True)
        tails = tray.ready(tray.tails())
        delays = tray.round(tails)  # undock, compact Telegram left, re-dock in ORDER in one round
        self.assertEqual(tray.row, ["iOALinux", "flameshot", "copyq", "Telegram"] + TAIL)
        self.assertEqual(delays, sorted(delays))
        self.assertEqual(len(delays), len(trayorder.ORDER))
        self.assertLess(max(delays), trayorder.CHECK_MS)
        tray.round(tails)  # row changed; wait for settle
        leaves_before = tray.leaves
        self.assertEqual(tray.round(tails), [])
        self.assertEqual(tray.leaves, leaves_before)

    def test_fresh_arrival_during_sort_still_lands_in_order(self):
        # All indicators except gpu-indicator are already docked when Telegram
        # docks at the end; gpu-indicator joins on the same check boundary.
        present = [name for name in trayorder.ORDER if name != "gpu-indicator"]
        present_tail = []
        for name in present:
            present_tail += [name] * trayorder.SLOTS[name]
        tray = Tray(["copyq"] + present_tail + ["Telegram"], compacts=True)
        docked_tails = tray.ready(tray.tails(present))
        newcomer = tray.tail("gpu-indicator")
        newcomer.before = list(tray.row)
        delays = tray.round(docked_tails + [newcomer])
        self.assertEqual(tray.row, ["copyq", "Telegram"] + TAIL)
        self.assertEqual(len(delays), len(trayorder.ORDER))
        self.assertEqual(delays, sorted(delays))

    def test_a_stubborn_unsorted_row_stops_retrying_instead_of_looping(self):
        stubborn = ["iOALinux"] + TAIL + ["copyq"]
        tray = Tray(stubborn, compacts=False)
        tails = tray.ready(tray.tails())
        # Each attempt undocks and re-docks into the same slots in one round;
        # after MAX_SORT_TRIES attempts on the identical row, it goes quiet.
        for _ in range(trayorder.MAX_SORT_TRIES):
            tray.round(tails)
        leaves_after_cap = tray.leaves
        for _ in range(5):
            tray.round(tails)
        self.assertEqual(tray.leaves, leaves_after_cap)
        # If the row later changes, sorting resumes automatically.
        tray.slots.append("Telegram")
        tray.round(tails)  # sees changed row
        tray.round(tails)  # settled on new row -> tries again
        self.assertGreater(tray.leaves, leaves_after_cap)

    def test_trayorder_never_restarts_the_tray_service(self):
        source = (ROOT / "scripts/trayorder.py").read_text()
        self.assertNotIn("systemctl", source)
        self.assertNotIn("restart_tray", source)

    def test_tray_row_skips_unmapped_and_vanishing_slots(self):
        class FakeReply:
            def __init__(self, **kwargs):
                self.__dict__.update(kwargs)

            def reply(self):
                return self

        class FakeValue:
            def __init__(self, text):
                self._text = text

            def to_string(self):
                return self._text

        class FakeCore:
            def InternAtom(self, *_args):
                return FakeReply(atom=42)

            def GetSelectionOwner(self, atom):
                assert atom == 42
                return FakeReply(owner=100)

            def QueryTree(self, window):
                if window == 100:
                    return FakeReply(children=[1, 2, 3, 4])
                if window == 3:
                    raise xcffib.xproto.WindowError.__new__(xcffib.xproto.WindowError)
                return FakeReply(children=[])

            def GetWindowAttributes(self, window):
                if window == 2:
                    return FakeReply(map_state=xcffib.xproto.MapState.Unmapped)
                return FakeReply(map_state=xcffib.xproto.MapState.Unviewable)

            def GetProperty(self, _del, window, *_args):
                names = {1: "copyq\0copyq\0", 4: "fcitx5-indicator\0Fcitx5-indicator\0"}
                return FakeReply(value=FakeValue(names.get(window, "")))

            def GetGeometry(self, window):
                return FakeReply(x={1: 0, 4: 96}[window])

        conn = types.SimpleNamespace(pref_screen=0, core=FakeCore(), disconnect=lambda: None)
        row = trayorder.TrayRow()
        row.conn = conn
        row.atom = 42
        self.assertEqual(row.instances(), ["copyq", "fcitx5-indicator"])
        # Vanishing child did NOT drop the X connection.
        self.assertIs(row.conn, conn)

    def test_tray_row_returns_none_when_tray_window_vanishes(self):
        class FakeReply:
            def __init__(self, **kwargs):
                self.__dict__.update(kwargs)

            def reply(self):
                return self

        class FakeCore:
            def GetSelectionOwner(self, _atom):
                return FakeReply(owner=100)

            def QueryTree(self, _window):
                raise xcffib.xproto.WindowError.__new__(xcffib.xproto.WindowError)

        conn = types.SimpleNamespace(pref_screen=0, core=FakeCore(), disconnect=lambda: None)
        row = trayorder.TrayRow()
        row.conn = conn
        row.atom = 42
        self.assertIsNone(row.instances())
        self.assertIs(row.conn, conn)

    def test_the_indicators_read_the_same_row_at_the_same_instant(self):
        self.assertLessEqual(trayorder.ms_to_next_check(), trayorder.CHECK_MS + 20)
        self.assertGreater(trayorder.ms_to_next_check(), 0)
        source = (ROOT / "scripts/trayorder.py").read_text()
        self.assertIn("int(time.time() * 1000) % CHECK_MS", source)
        # The whole sort (decide + settle + every indicator docking) has to
        # finish well before the next check comes round.
        self.assertLess(
            trayorder.DECIDE_MS + trayorder.SETTLE_MS + len(trayorder.ORDER) * trayorder.STEP_MS,
            trayorder.CHECK_MS,
        )

    def test_the_row_query_survives_a_tray_that_is_gone(self):
        row = trayorder.TrayRow()

        def explode():
            raise RuntimeError("tray went away")

        row.read_instances = explode
        self.assertIsNone(row.instances())

    def test_every_indicator_leaves_its_icons_to_a_tail(self):
        for instance in trayorder.ORDER:
            source = (ROOT / "scripts" / instance).read_text()
            self.assertIn("import trayorder", source, instance)
            self.assertIn(f'INSTANCE = "{instance}"', source, instance)
            self.assertIn("trayorder.Tail(INSTANCE, self.dock, self.undock)", source, instance)
            self.assertIn("    def dock(self):", source, instance)
            self.assertIn("    def undock(self):", source, instance)
            # Docking before the row has settled is what loses the order.
            init = source.split("    def __init__(self):", 1)[1].split("    def ", 1)[0]
            self.assertNotIn("self.dock()", init, instance)


if __name__ == "__main__":
    unittest.main()
