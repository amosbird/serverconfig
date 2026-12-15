#!/usr/bin/env python3

import importlib.machinery
import importlib.util
import pathlib
import shutil
import signal
import tempfile
import unittest

ROOT = pathlib.Path(__file__).parents[1]
SCRIPT = ROOT / "scripts/togglewemeet"
QTILE_DESKTOP = ROOT / ".config/qtile/amos_qtile/desktop.py"
QTILE_BINDINGS = ROOT / ".config/qtile/amos_qtile/bindings.py"


def load_togglewemeet():
    loader = importlib.machinery.SourceFileLoader("togglewemeet_mod", str(SCRIPT))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


def write_proc(proc_root, pid, name, ppid=1, state="S (sleeping)", nspids=None, cmdline=None):
    proc_dir = pathlib.Path(proc_root) / str(pid)
    proc_dir.mkdir(parents=True, exist_ok=True)
    if nspids is None:
        nspids = [pid]
    status_lines = [
        f"Name:\t{name}",
        f"State:\t{state}",
        f"Pid:\t{pid}",
        f"PPid:\t{ppid}",
        "NSpid:\t" + "\t".join(str(x) for x in nspids),
    ]
    (proc_dir / "status").write_text("\n".join(status_lines) + "\n", encoding="utf-8")
    if cmdline is not None:
        raw_cmdline = b"\0".join(arg.encode("utf-8") for arg in cmdline) + b"\0"
        (proc_dir / "cmdline").write_bytes(raw_cmdline)


class FakeGroup:
    def __init__(self, events, name):
        self.events = events
        self.name = name

    def toscreen(self):
        self.events.append(("toscreen", self.name))


class FakeClient:
    def __init__(self, windows, events):
        self._windows = windows
        self._events = events
        self.group = {"2": FakeGroup(events, "2")}

    def windows(self):
        self._events.append(("windows",))
        return list(self._windows)


class ToggleWemeetTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.mod = load_togglewemeet()

    def test_shows_group_before_starting_or_activating_wemeet(self):
        events = []
        client = FakeClient([], events)
        with tempfile.TemporaryDirectory() as proc_root:
            self.mod.toggle_wemeet(
                client=client,
                proc_root=proc_root,
                window_pid_lookup=lambda ids: {},
                popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                sleep_fn=lambda _s: None,
            )
        self.assertEqual(
            events,
            [
                ("toscreen", "2"),
                ("windows",),
                ("popen", ["wemeet"]),
            ],
        )

    def test_does_not_restart_wemeet_for_live_or_duplicate_windows(self):
        script = SCRIPT.read_text()
        self.assertNotIn("len(wemeet_windows) > 1", script)
        self.assertNotIn("next_window()", script)

        events = []
        windows = [
            {"id": 0x3400020, "wm_class": ["wemeetapp", "wemeetapp"]},
            {"id": 0x3400099, "wm_class": ["wemeetapp", "wemeetapp"]},
        ]
        client = FakeClient(windows, events)
        with tempfile.TemporaryDirectory() as proc_root:
            write_proc(
                proc_root,
                6748,
                "bwrap",
                ppid=1,
                cmdline=["bwrap", "--unshare-pid", "/opt/wemeet/bin/wemeetapp"],
            )
            write_proc(proc_root, 6750, "wemeetapp", ppid=6748, nspids=[6750, 2])
            self.mod.toggle_wemeet(
                client=client,
                proc_root=proc_root,
                window_pid_lookup=lambda ids: {wid: 2 for wid in ids},
                kill_fn=lambda pid, sig: events.append(("kill", pid, sig)),
                popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                sleep_fn=lambda _s: None,
            )
        self.assertEqual(events, [("toscreen", "2"), ("windows",)])

    def test_launches_wemeet_when_process_is_closed_even_if_qtile_has_a_stale_window(self):
        events = []
        windows = [{"id": 0x3400020, "wm_class": ["wemeetapp", "wemeetapp"]}]
        client = FakeClient(windows, events)
        with tempfile.TemporaryDirectory() as proc_root:
            self.mod.toggle_wemeet(
                client=client,
                proc_root=proc_root,
                window_pid_lookup=lambda ids: {0x3400020: 2},
                kill_fn=lambda pid, sig: events.append(("kill", pid, sig)),
                popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                sleep_fn=lambda _s: None,
            )
        self.assertEqual(events, [("toscreen", "2"), ("windows",), ("popen", ["wemeet"])])

    def test_restarts_wemeet_when_orphan_child_keeps_dead_window_alive_in_bwrap(self):
        events = []
        killed = []
        windows = [{"id": 0x3400020, "wm_class": ["wemeetapp", "wemeetapp"]}]
        client = FakeClient(windows, events)
        with tempfile.TemporaryDirectory() as proc_root:
            write_proc(
                proc_root,
                6748,
                "bwrap",
                ppid=1,
                cmdline=["bwrap", "--unshare-pid", "/opt/wemeet/bin/wemeetapp"],
            )
            write_proc(proc_root, 6764, "QtWebEngineProc", ppid=6748, nspids=[6764, 13])
            write_proc(proc_root, 6765, "QtWebEngineProc", ppid=6748, nspids=[6765, 14])
            write_proc(proc_root, 266727, "wemeetapp", ppid=6748, nspids=[266727, 210])
            write_proc(proc_root, 266728, "helper", ppid=266727, nspids=[266728, 211])
            write_proc(
                proc_root,
                9999,
                "bwrap",
                ppid=1,
                cmdline=["bwrap", "--unshare-pid", "/usr/bin/other-app"],
            )
            write_proc(proc_root, 10000, "other-app", ppid=9999, nspids=[10000, 2])

            def fake_kill(pid, sig):
                killed.append((pid, sig))
                shutil.rmtree(pathlib.Path(proc_root) / str(pid), ignore_errors=True)

            self.mod.toggle_wemeet(
                client=client,
                proc_root=proc_root,
                window_pid_lookup=lambda ids: {0x3400020: 2},
                kill_fn=fake_kill,
                popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                sleep_fn=lambda _s: None,
            )

        self.assertEqual(
            {pid for pid, _sig in killed},
            {6748, 6764, 6765, 266727, 266728},
        )
        self.assertTrue(all(sig == signal.SIGTERM for _pid, sig in killed))
        self.assertEqual(events, [("toscreen", "2"), ("windows",), ("popen", ["wemeet"])])

    def test_restarts_wemeet_when_process_has_no_window_and_falls_back_to_sigkill(self):
        events = []
        killed = []
        client = FakeClient([], events)
        with tempfile.TemporaryDirectory() as proc_root:
            write_proc(proc_root, 5000, "wemeetapp", ppid=1, nspids=[5000])

            def fake_kill(pid, sig):
                killed.append((pid, sig))
                if sig == signal.SIGKILL:
                    shutil.rmtree(pathlib.Path(proc_root) / str(pid), ignore_errors=True)

            orig_monotonic = self.mod.time.monotonic
            now = [0.0]

            def fake_monotonic():
                now[0] += 1.0
                return now[0]

            self.mod.time.monotonic = fake_monotonic
            try:
                self.mod.toggle_wemeet(
                    client=client,
                    proc_root=proc_root,
                    window_pid_lookup=lambda ids: {},
                    kill_fn=fake_kill,
                    popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                    sleep_fn=lambda _s: None,
                )
            finally:
                self.mod.time.monotonic = orig_monotonic

        self.assertEqual(killed, [(5000, signal.SIGTERM), (5000, signal.SIGKILL)])
        self.assertEqual(events, [("toscreen", "2"), ("windows",), ("popen", ["wemeet"])])

    def test_zombie_main_process_is_not_treated_as_live(self):
        events = []
        killed = []
        windows = [{"id": 0x3400020, "wm_class": ["wemeetapp", "wemeetapp"]}]
        client = FakeClient(windows, events)
        with tempfile.TemporaryDirectory() as proc_root:
            write_proc(
                proc_root,
                6748,
                "bwrap",
                ppid=1,
                cmdline=["bwrap", "--unshare-pid", "/opt/wemeet/bin/wemeetapp"],
            )
            write_proc(
                proc_root,
                6750,
                "wemeetapp",
                ppid=6748,
                state="Z (zombie)",
                nspids=[6750, 2],
            )
            write_proc(proc_root, 6764, "QtWebEngineProc", ppid=6748, nspids=[6764, 13])

            def fake_kill(pid, sig):
                killed.append((pid, sig))
                shutil.rmtree(pathlib.Path(proc_root) / str(pid), ignore_errors=True)

            self.mod.toggle_wemeet(
                client=client,
                proc_root=proc_root,
                window_pid_lookup=lambda ids: {0x3400020: 2},
                kill_fn=fake_kill,
                popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                sleep_fn=lambda _s: None,
            )

        self.assertEqual({pid for pid, _sig in killed}, {6748, 6764})
        self.assertEqual(events, [("toscreen", "2"), ("windows",), ("popen", ["wemeet"])])

    def test_unknown_window_pid_does_not_kill_live_wemeet(self):
        events = []
        windows = [{"id": 0x3400020, "wm_class": ["wemeetapp", "wemeetapp"]}]
        client = FakeClient(windows, events)
        with tempfile.TemporaryDirectory() as proc_root:
            write_proc(proc_root, 6750, "wemeetapp", ppid=1, nspids=[6750])
            self.mod.toggle_wemeet(
                client=client,
                proc_root=proc_root,
                window_pid_lookup=lambda ids: {0x3400020: None},
                kill_fn=lambda pid, sig: events.append(("kill", pid, sig)),
                popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                sleep_fn=lambda _s: None,
            )
        self.assertEqual(events, [("toscreen", "2"), ("windows",)])

    def test_missing_x11_window_triggers_restart(self):
        events = []
        killed = []
        windows = [{"id": 0x3400020, "wm_class": ["wemeetapp", "wemeetapp"]}]
        client = FakeClient(windows, events)
        with tempfile.TemporaryDirectory() as proc_root:
            write_proc(proc_root, 6750, "wemeetapp", ppid=1, nspids=[6750])

            def fake_kill(pid, sig):
                killed.append((pid, sig))
                shutil.rmtree(pathlib.Path(proc_root) / str(pid), ignore_errors=True)

            self.mod.toggle_wemeet(
                client=client,
                proc_root=proc_root,
                window_pid_lookup=lambda ids: {0x3400020: self.mod.MISSING_WINDOW},
                kill_fn=fake_kill,
                popen_fn=lambda cmd, **kw: events.append(("popen", cmd)),
                sleep_fn=lambda _s: None,
            )
        self.assertEqual(killed, [(6750, signal.SIGTERM)])
        self.assertEqual(events, [("toscreen", "2"), ("windows",), ("popen", ["wemeet"])])

    def test_does_not_force_map_wemeet_internal_windows(self):
        script = SCRIPT.read_text()
        self.assertNotIn("xdotool", script)
        self.assertNotIn("focus_by_name", script)

    def test_wemeet_group_uses_max_layout_for_auxiliary_windows(self):
        self.assertIn('Group("2", layout="max")', QTILE_DESKTOP.read_text())

    def test_qtile_binding_still_uses_togglewemeet(self):
        self.assertIn(
            'Key([ctrl, alt], "2", lazy.spawn("togglewemeet"))', QTILE_BINDINGS.read_text()
        )


if __name__ == "__main__":
    unittest.main()
