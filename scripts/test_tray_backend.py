#!/usr/bin/env python3

import importlib.machinery
import importlib.util
import io
import json
import pathlib
import sys
import unittest

ROOT = pathlib.Path(__file__).parents[1]
BACKEND_PATH = ROOT / "scripts" / "tray-backend"

loader = importlib.machinery.SourceFileLoader("tray_backend", str(BACKEND_PATH))
spec = importlib.util.spec_from_loader(loader.name, loader)
assert spec is not None
module = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = module
loader.exec_module(module)


class TrayBackendTest(unittest.TestCase):
    def test_fcitx5_states_and_tooltips(self):
        absent = module.format_fcitx5_payload(
            running=False, state=0, im="", name="", ascii_mode=False,
            group="", layout="", schema="", schemas=[], items=[],
        )
        self.assertEqual((absent["label"], absent["sublabel"], absent["color"]), ("—", "off", module.COLOR_ABSENT))
        self.assertIn("fcitx5 is not running", absent["tooltip"])

        cn = module.format_fcitx5_payload(
            running=True, state=2, im="rime", name="Rime", ascii_mode=False,
            group="Default", layout="us", schema="double_pinyin",
            schemas=["double_pinyin", "luna_pinyin"],
            items=[{"name": "keyboard-us", "label": "us"}, {"name": "rime", "label": "rime"}],
        )
        self.assertEqual((cn["label"], cn["sublabel"], cn["color"]), ("中", "rime", module.COLOR_GREEN))
        self.assertIn("Schema  double_pinyin", cn["tooltip"])

        asc = module.format_fcitx5_payload(
            running=True, state=2, im="rime", name="Rime", ascii_mode=True,
            group="Default", layout="us", schema="double_pinyin", schemas=[], items=[],
        )
        self.assertEqual((asc["label"], asc["color"]), ("EN", module.COLOR_BLUE))

        inactive = module.format_fcitx5_payload(
            running=True, state=1, im="keyboard-us", name="Keyboard - English (US)",
            ascii_mode=False, group="Default", layout="us", schema="", schemas=[], items=[],
        )
        self.assertEqual((inactive["label"], inactive["sublabel"], inactive["color"]), ("EN", "us", module.COLOR_SLATE))

    def test_network_wifi_wired_portal_and_hysteresis(self):
        self.assertEqual(module.signal_bars(-50), 4)
        self.assertEqual(module.signal_bars(-66, previous=3), 3)
        self.assertEqual(module.signal_bars(-68, previous=3), 3)  # within 3 dB hysteresis
        self.assertEqual(module.signal_bars(-71, previous=3), 2)

        describe = {
            "Interfaces": [
                {
                    "Name": "wlan0",
                    "Type": "wlan",
                    "OperationalState": "routable",
                    "CarrierState": "carrier",
                    "Addresses": [{"Family": 2, "ScopeString": "global", "AddressString": "10.0.0.5", "PrefixLength": 24}],
                    "Routes": [{"Family": 2, "DestinationPrefixLength": 0, "TableString": "main", "Priority": 600, "GatewayString": "10.0.0.1"}],
                },
                {
                    "Name": "tailscale0",
                    "Type": "wireguard",
                    "OperationalState": "routable",
                    "CarrierState": "carrier",
                    "Addresses": [{"Family": 2, "ScopeString": "global", "AddressString": "100.64.0.9", "PrefixLength": 32}],
                    "Routes": [],
                },
            ]
        }
        ifaces, routes = module.parse_networkd_describe(describe)
        stations = {"wlan0": {"path": "/net", "powered": True, "state": "connected", "ssid": "Office", "has_diagnostic": True}}
        diags = {"wlan0": {"AverageRSSI": -60, "Frequency": 5220, "Security": "WPA2"}}
        wifi = module.build_network_payload(ifaces, routes, stations, diags)
        self.assertEqual((wifi["kind"], wifi["label"], wifi["bars"], wifi["tailscale"]), ("wifi", "Office", 3, "100.64.0.9"))
        self.assertEqual(wifi["color"], module.COLOR_BLUE)

        portal = module.build_network_payload(ifaces, routes, stations, diags, portal_url="http://captive.test")
        self.assertEqual((portal["label"], portal["color"]), ("LOGIN", module.COLOR_ORANGE))

        wired_desc = {
            "Interfaces": [{
                "Name": "eth0", "Type": "ether", "OperationalState": "routable", "CarrierState": "carrier",
                "Addresses": [{"Family": 2, "ScopeString": "global", "AddressString": "192.168.1.2", "PrefixLength": 24}],
                "Routes": [{"Family": 2, "DestinationPrefixLength": 0, "TableString": "main", "Priority": 100, "GatewayString": "192.168.1.1"}],
            }]
        }
        wif, wrt = module.parse_networkd_describe(wired_desc)
        wired = module.build_network_payload(wif, wrt, {}, {}, link_speed_fn=lambda _: 1000)
        self.assertEqual((wired["kind"], wired["label"], wired["color"]), ("wired", "1G", module.COLOR_TEAL))

    def test_gpu_and_battery_payloads(self):
        nv = module.format_gpu_payload(
            layout="nvidia", rstat="active", ctrl="auto",
            healthy=True, health_status="ok", health_reason="",
        )
        self.assertEqual((nv["label"], nv["color"], nv["dgpu_active"]), ("NV", module.COLOR_NVIDIA, True))

        intel_idle = module.format_gpu_payload(
            layout="intel", rstat="suspended", ctrl="auto",
            healthy=True, health_status="ok", health_reason="",
        )
        self.assertEqual((intel_idle["label"], intel_idle["color"], intel_idle["dgpu_active"]), ("INT", module.COLOR_INTEL, False))
        self.assertIn("dGPU  suspended (D3cold)  ·  control=auto", intel_idle["tooltip"])

        fault = module.format_gpu_payload(
            layout="nvidia", rstat="active", ctrl="auto",
            healthy=False, health_status="faulted", health_reason="Xid 79",
        )
        self.assertEqual((fault["label"], fault["color"]), ("ERR", module.COLOR_RED))

        chg = module.format_battery_payload(
            present=True, percentage=42.4, state=1, rate=22.5,
            time_to_full=3900, time_to_empty=0, health=85.2, cycles=226,
        )
        self.assertEqual((chg["label"], chg["color"], chg["charging"]), ("42", module.COLOR_BLUE, True))
        self.assertIn("1h 5m until full", chg["tooltip"])
        self.assertIn("Health  85%  ·  226 cycles", chg["tooltip"])

        low = module.format_battery_payload(
            present=True, percentage=9.6, state=2, rate=11.0,
            time_to_full=0, time_to_empty=1800, health=None, cycles=None,
        )
        self.assertEqual((low["label"], low["color"]), ("10", module.COLOR_RED))

    def test_emitter_deduplicates_identical_updates(self):
        buf = io.StringIO()
        emit = module.Emitter(buf)
        self.assertTrue(emit.send("gpu", {"label": "NV"}))
        self.assertFalse(emit.send("gpu", {"label": "NV"}))
        self.assertTrue(emit.send("gpu", {"label": "INT"}))
        lines = [json.loads(line) for line in buf.getvalue().splitlines()]
        self.assertEqual(lines, [
            {"type": "gpu", "data": {"label": "NV"}},
            {"type": "gpu", "data": {"label": "INT"}},
        ])

    def test_backend_has_no_gtk_or_x11_gui_dependency(self):
        source = BACKEND_PATH.read_text(encoding="utf-8")
        self.assertNotIn("gi.require_version(\"Gtk\"", source)
        self.assertNotIn("import cairo", source)
        self.assertNotIn("trayorder", source)

    def test_gpu_provider_skips_periodic_xrandr_layout_poll(self):
        from unittest import mock

        prov = object.__new__(module.GpuProvider)
        prov.emit = module.Emitter(io.StringIO())
        prov.layout = "unknown"
        prov.gpulayout = mock.Mock()
        prov.gpulayout.detect_current_layout.return_value = "nvidia"
        prov.displayctl = mock.Mock()
        prov.displayctl.check_nvidia_gpu_health.return_value = mock.Mock(
            healthy=True, status="ok", reason=""
        )

        with mock.patch.object(prov, "_read_dgpu_pm", return_value=("active", "auto")):
            prov.refresh(refresh_layout=True)
            self.assertEqual(prov.layout, "nvidia")
            self.assertEqual(prov.gpulayout.detect_current_layout.call_count, 1)

            prov.refresh(refresh_layout=False)
            prov.refresh(refresh_layout=False)
            self.assertEqual(prov.gpulayout.detect_current_layout.call_count, 1)

            prov.refresh(refresh_layout=True)
            self.assertEqual(prov.gpulayout.detect_current_layout.call_count, 2)

    def test_window_dock_provider_parses_state_and_relays_actions(self):
        import tempfile

        self.assertEqual(module.parse_desktop_dock_payload(""), {"screens": []})
        self.assertEqual(module.parse_desktop_dock_payload("{bad"), {"screens": []})

        raw = json.dumps({
            "screens": [{
                "index": 0, "x": 0, "y": 0, "width": 3840, "height": 2160,
                "visible": True, "group": "2", "group_name": "企业微信",
                "group_icon_kind": "img", "group_icon_path": "/usr/share/icons/hicolor/256x256/apps/uniwecom.png",
                "group_color": "#60a5fa", "mode": "desktop", "bottom_reserve": 68,
                "windows": [
                    {"wid": 101, "title": "企业微信", "app": "WeCom", "focused": True},
                    {"wid": 0, "title": "ignored"},
                ],
            }]
        })
        parsed = module.parse_desktop_dock_payload(raw)
        self.assertEqual(len(parsed["screens"]), 1)
        self.assertEqual(parsed["screens"][0]["group_name"], "企业微信")
        self.assertEqual(parsed["screens"][0]["group_icon_kind"], "img")
        self.assertEqual(parsed["screens"][0]["mode"], "desktop")
        self.assertEqual(len(parsed["screens"][0]["windows"]), 1)
        self.assertEqual(parsed["screens"][0]["windows"][0]["wid"], 101)

        with tempfile.TemporaryDirectory() as tmp:
            state_file = pathlib.Path(tmp) / "qtile-desktop-dock.json"
            sock_file = pathlib.Path(tmp) / "qtile-desktop-dock.sock"
            state_file.write_text(raw, encoding="utf-8")
            buf = io.StringIO()
            actions = []
            prov = module.WindowDockProvider(
                module.Emitter(buf),
                state_path=state_file,
                socket_path=sock_file,
                action_runner=lambda sub, wid: actions.append((sub, wid)),
            )
            try:
                lines = [json.loads(line) for line in buf.getvalue().splitlines() if line.strip()]
                self.assertEqual(len(lines), 1)
                self.assertEqual(lines[0]["type"], "dock")
                self.assertEqual(lines[0]["data"]["screens"][0]["group"], "2")

                # Sub-millisecond SOCK_DGRAM push coalesces rapid bursts and keeps latest state.
                import socket as _socket

                sender = _socket.socket(_socket.AF_UNIX, _socket.SOCK_DGRAM)
                try:
                    burst1 = json.dumps({"screens": [{"index": 0, "visible": True, "group": "3", "windows": []}]})
                    burst2 = json.dumps({"screens": [{"index": 0, "visible": False, "group": "e", "windows": []}]})
                    sender.sendto(burst1.encode("utf-8"), str(sock_file))
                    sender.sendto(burst2.encode("utf-8"), str(sock_file))
                finally:
                    sender.close()
                prov._on_datagram(prov._sock.fileno(), None)
                lines = [json.loads(line) for line in buf.getvalue().splitlines() if line.strip()]
                self.assertEqual(len(lines), 2)
                self.assertEqual(lines[1]["data"]["screens"][0]["group"], "e")
                self.assertFalse(lines[1]["data"]["screens"][0]["visible"])

                prov.handle("dock.activate", {"wid": 101})
                prov.handle("dock.toggle_maximize", {"wid": 101})
                prov.handle("dock.close", {"wid": 101})
                prov.handle("dock.unknown", {"wid": 101})
                prov.handle("dock.activate", {"wid": 0})
                self.assertEqual(actions, [
                    ("activate", 101),
                    ("toggle_maximize", 101),
                    ("close", 101),
                ])
            finally:
                prov.close()

    def test_qs_tray_startup_restore_and_legacy_cleanup_contracts(self):
        qs_tray = (ROOT / "scripts/qs-tray").read_text(encoding="utf-8")
        self.assertIn("wait-ready)", qs_tray)
        self.assertIn("StatusNotifierWatcher", qs_tray)
        self.assertIn("systemctl --user start qs-tray.service", qs_tray)

        unit = (ROOT / "systemd/qs-tray.service").read_text(encoding="utf-8")
        self.assertIn("ExecStart=/home/amos/scripts/qs-tray run", unit)
        self.assertIn("Restart=always", unit)
        self.assertIn("LANG=en_US.UTF-8", unit)

        ioa_unit = (ROOT / "systemd/ioagui.service").read_text(encoding="utf-8")
        self.assertIn("After=qs-tray.service", ioa_unit)

        startup = (ROOT / "scripts/startup").read_text(encoding="utf-8")
        self.assertIn('run "qs-tray" systemctl --user start qs-tray.service', startup)
        self.assertIn('run "qs-tray-ready" qs-tray wait-ready', startup)
        for retired in (
            "tray.service",
            "bluetooth-indicator.service",
            "network-indicator.service",
            "gpu-indicator.service",
            "battery-indicator.service",
            "fcitx5-indicator.service",
            "clock-indicator.service",
        ):
            self.assertNotRegex(startup, rf"(?<![-\w]){retired.replace('.', r'\.')}\b")
            self.assertFalse((ROOT / "systemd" / retired).exists(), retired)

        restore = (ROOT / "restore.sh").read_text(encoding="utf-8")
        self.assertIn('install -Dm644 "$DIR/systemd/qs-tray.service"', restore)
        self.assertIn('install -Dm644 "$DIR/systemd/audio-mute-led.service"', restore)
        self.assertNotIn('install -Dm644 "$DIR/systemd/tray.service"', restore)

        for qml in (
            "shell.qml",
            "Backend.qml",
            "GlyphCanvas.qml",
            "ActionDrawer.qml",
            "ChineseCalendar.js",
            "StatusGlyph.qml",
            "SysmonSparkline.qml",
            "TrayIconsRow.qml",
            "WindowDock.qml",
        ):
            self.assertTrue((ROOT / ".config/quickshell/tray" / qml).is_file(), qml)

    def test_sysmon_proc_parsers_and_rates(self):
        stat_t0 = (
            "cpu  100 0 50 800 50 0 0 0 0 0\n"
            "cpu0 50 0 25 400 25 0 0 0 0 0\n"
            "cpu1 50 0 25 400 25 0 0 0 0 0\n"
            "intr 12345\n"
        )
        stat_t1 = (
            "cpu  160 0 70 820 50 0 0 0 0 0\n"
            "cpu0 100 0 40 410 25 0 0 0 0 0\n"
            "cpu1 60 0 30 410 25 0 0 0 0 0\n"
        )
        p0 = module.parse_proc_stat(stat_t0)
        p1 = module.parse_proc_stat(stat_t1)
        total_pct, cores = module.compute_cpu_percentages(p0, p1)
        # delta active = 80, delta total = 100 -> 80%
        self.assertAlmostEqual(total_pct, 80.0, places=2)
        self.assertEqual(cores, [87, 60])

        mem_txt = (
            "MemTotal:       32000000 kB\n"
            "MemFree:         2000000 kB\n"
            "MemAvailable:    8000000 kB\n"
            "Buffers:          500000 kB\n"
            "Cached:          4500000 kB\n"
            "SReclaimable:     600000 kB\n"
            "Shmem:            400000 kB\n"
            "SwapTotal:             0 kB\n"
            "SwapFree:              0 kB\n"
        )
        mem = module.parse_proc_meminfo(mem_txt)
        # Used = Total - Available = 24,000,000 kB -> 75%
        self.assertAlmostEqual(mem["pct"], 75.0, places=2)
        self.assertEqual(mem["used"], 24000000 * 1024)
        self.assertEqual(mem["available"], 8000000 * 1024)
        self.assertEqual(mem["swap_total"], 0)

        psi_txt = (
            "some avg10=12.50 avg60=3.10 avg300=0.40 total=100\n"
            "full avg10=4.25 avg60=1.00 avg300=0.10 total=20\n"
        )
        self.assertEqual(module.parse_proc_pressure(psi_txt), (12.5, 4.25))

        # Diskstats: whole disk nvme0n1 counted, partition nvme0n1p2 & loop0 ignored
        d0 = (
            " 259       0 nvme0n1 10 0 1000 0 20 0 2000 0 0 0 0 0 0 0 0 0 0\n"
            " 259       2 nvme0n1p2 10 0 1000 0 20 0 2000 0 0 0 0 0 0 0 0 0\n"
            "   7       0 loop0 5 0 500 0 0 0 0 0 0 0 0 0 0 0 0 0 0\n"
        )
        d1 = (
            " 259       0 nvme0n1 20 0 5096 0 40 0 10192 0 0 0 0 0 0 0 0 0\n"
            " 259       2 nvme0n1p2 20 0 5096 0 40 0 10192 0 0 0 0 0 0 0 0 0\n"
        )
        s0 = module.parse_proc_diskstats(d0)
        s1 = module.parse_proc_diskstats(d1)
        self.assertEqual(s0, (1000, 2000))
        r_bps, w_bps = module.compute_disk_io_rates(s0, s1, 2.0)
        self.assertAlmostEqual(r_bps, (4096 * 512.0) / 2.0, places=1)
        self.assertAlmostEqual(w_bps, (8192 * 512.0) / 2.0, places=1)

    def test_format_sysmon_payload_alert_levels_and_safe_hwmon_allowlist(self):
        # Ensure GPU hwmon nodes are strictly excluded from safe CPU temp allowlist.
        for forbidden in ("nvidia", "nouveau", "amdgpu"):
            self.assertNotIn(forbidden, module._SAFE_CPU_HWMON_NAMES)

        gib = 1024 ** 3
        payload = module.format_sysmon_payload(
            cpu_pct=14.2,
            cpu_cores=[12, 18, 10, 16],
            cpu_history=[10, 12, 14],
            cpu_temp_c=54,
            load_avg=(1.42, 1.18, 0.96),
            uptime_secs=90000,
            mem={
                "total": 32 * gib,
                "used": 25 * gib,
                "available": 7 * gib,
                "cache": 4 * gib,
                "free": 3 * gib,
                "pct": 78.125,
                "swap_total": 0,
                "swap_used": 0,
                "swap_pct": 0.0,
            },
            mounts=[
                {
                    "mount": "/",
                    "device": "nvme0n1p2",
                    "fstype": "ext4",
                    "total": 467 * gib,
                    "used": 408 * gib,
                    "avail": 35 * gib,
                    "pct": 92.6,
                },
                {
                    "mount": "/boot",
                    "device": "nvme0n1p1",
                    "fstype": "vfat",
                    "total": 2 * gib,
                    "used": int(0.2 * gib),
                    "avail": int(1.8 * gib),
                    "pct": 9.5,
                },
            ],
            disk_read_bps=0.0,
            disk_write_bps=1.5 * 1024 * 1024,
            psi_cpu=(0.0, 0.0),
            psi_mem=(0.0, 0.0),
            psi_io=(0.0, 0.0),
        )
        self.assertEqual(payload["cpu_level"], "normal")
        self.assertEqual(payload["mem_level"], "normal")
        self.assertEqual(payload["disk_level"], "danger")
        self.assertEqual(payload["disk_pct"], 93)
        self.assertEqual(payload["mounts"][1]["mount"], "/boot")
        self.assertEqual(payload["mounts"][1]["level"], "normal")
        self.assertTrue(payload["disk_io_active"])
        self.assertEqual(payload["uptime_text"], "1d 1h")
        self.assertEqual(len(payload["tooltip"]), 4)
        self.assertIn("54°C", payload["tooltip"][0])

        # PSI memory pressure escalates mem_level even when raw % is moderate.
        psi_payload = module.format_sysmon_payload(
            cpu_pct=91.0,
            cpu_cores=[90, 92],
            cpu_history=[91],
            cpu_temp_c=88,
            load_avg=(8.0, 6.0, 4.0),
            uptime_secs=3600,
            mem={
                "total": 32 * gib,
                "used": 20 * gib,
                "available": 12 * gib,
                "cache": 4 * gib,
                "free": 8 * gib,
                "pct": 62.5,
                "swap_total": 0,
                "swap_used": 0,
                "swap_pct": 0.0,
            },
            mounts=[],
            disk_read_bps=0.0,
            disk_write_bps=0.0,
            psi_cpu=(0.0, 0.0),
            psi_mem=(6.5, 1.0),
            psi_io=(0.0, 0.0),
        )
        self.assertEqual(psi_payload["cpu_level"], "danger")
        self.assertEqual(psi_payload["mem_level"], "warn")


if __name__ == "__main__":
    unittest.main()
