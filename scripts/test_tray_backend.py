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


if __name__ == "__main__":
    unittest.main()
