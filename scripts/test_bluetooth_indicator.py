#!/usr/bin/env python3

import importlib.machinery
import importlib.util
import os
import pathlib
import unittest

ROOT = pathlib.Path(__file__).parents[1]
INDICATOR = ROOT / "scripts/bluetooth-indicator"
STARTUP = ROOT / "scripts/startup"

loader = importlib.machinery.SourceFileLoader("bluetooth_indicator", str(INDICATOR))
spec = importlib.util.spec_from_loader(loader.name, loader)
module = importlib.util.module_from_spec(spec)
loader.exec_module(module)


class BluetoothIndicatorTest(unittest.TestCase):
    def test_profile_labels_are_compact(self):
        self.assertEqual(
            module.profile_details(
                "a2dp-sink", "High Fidelity Playback (A2DP Sink, codec AAC)"
            ),
            ("A2DP · AAC", "A2DP", "High quality playback"),
        )
        self.assertEqual(
            module.profile_details(
                "headset-head-unit", "Headset Head Unit (HSP/HFP, codec MSBC)"
            ),
            ("HFP · MSBC", "HFP", "Calls + microphone"),
        )

    def test_profile_is_prominent_in_icon_and_menu(self):
        source = INDICATOR.read_text()
        self.assertIn("ICON_SIZE = 96", source)
        self.assertIn("DESIGN_SIZE = 96", source)
        self.assertIn('self.icon.connect("size-changed", self.on_icon_size_changed)', source)
        self.assertIn("return True", source)
        self.assertIn('"title": "A2DP"', source)
        self.assertIn('"title": "HFP"', source)
        self.assertIn('"High quality playback"', source)
        self.assertIn('"Calls + microphone"', source)

    def test_managed_freeclip_displays_effective_route(self):
        indicator = module.BluetoothIndicator.__new__(module.BluetoothIndicator)
        for state, expected in (
            ("A2DP_READY", ("A2DP", "A2DP", "High quality playback")),
            ("HFP_READY", ("HFP", "HFP", "Calls + microphone")),
            (
                "LOCAL_FALLBACK",
                ("LOCAL", "LOCAL", "Bluetooth unavailable · using built-in audio"),
            ),
            ("A2DP_STARTING", ("···", "···", "Switching audio profile")),
        ):
            indicator.session = {"state": state}
            self.assertEqual(indicator.managed_profile(), expected)
        indicator.session = {"state": "LOCAL_FALLBACK"}
        self.assertEqual(
            indicator.effective_profile_name(module.FREECLIP_ADDRESS, "headset-head-unit"),
            "",
        )
        self.assertEqual(
            indicator.effective_profile_name("AA:BB", "headset-head-unit"),
            "headset-head-unit",
        )

    def test_indicator_is_global_but_freeclip_uses_session_manager(self):
        source = INDICATOR.read_text()
        self.assertIn('properties.get("device.bus") == "bluetooth"', source)
        self.assertIn('["pactl", "set-card-profile", card_name, profile]', source)
        self.assertIn('[BLUETOOTH_PROFILE, "a2dp"]', source)
        self.assertIn('[BLUETOOTH_PROFILE, "hfp"]', source)
        self.assertNotIn("rfkill", source)
        self.assertNotIn("systemctl", source)
        # bluetoothctl is confined to the approved zombie-eSCO remedy
        # (request_reconnect/reconnect_headset); profile management never
        # touches BlueZ directly.
        self.assertEqual(source.count("bluetoothctl"), 2)

    def test_repo_scripts_are_resolved_without_path(self):
        # The systemd user environment has no ~/scripts in PATH, so the
        # indicator must reach the sibling CLI by absolute path (bzmenu is
        # a system binary and stays on PATH).
        self.assertTrue(os.path.isfile(module.BLUETOOTH_PROFILE))
        source = INDICATOR.read_text()
        self.assertNotIn('["bluetooth-profile",', source)

    def test_indicator_is_event_driven(self):
        source = INDICATOR.read_text()
        self.assertIn("signal_subscribe", source)
        self.assertIn('["pactl", "subscribe"]', source)
        self.assertIn('["pw-metadata", "-n", "default", "-m"]', source)
        self.assertIn('[BLUETOOTH_PROFILE, "status", "--json"]', source)
        self.assertIn('os.read(stream.fileno(), 65536)', source)
        self.assertIn("os.set_blocking", source)
        self.assertNotIn("stream.readline()", source)
        # One-shot timers (dead pipe respawn, failed-read retry, metadata
        # watcher recycle debounce, refresh coalescing, deferred reconnect)
        # are fine, but there must be no periodic polling of refresh().
        self.assertEqual(source.count("timeout_add"), 5)
        self.assertNotIn("GLib.idle_add(self.refresh)", source)
        self.assertIn("GLib.timeout_add_seconds(2, self.respawn_event_source", source)
        self.assertIn("GLib.timeout_add_seconds(3, self.retry_refresh)", source)
        self.assertIn("GLib.timeout_add_seconds(10, self.respawn_metadata_watcher)", source)

    def test_metadata_watcher_is_recycled_on_graph_churn(self):
        # pw-metadata silently goes deaf when the "default" metadata object
        # is recreated by a WirePlumber restart; the watcher must be
        # recycled whenever the graph churns.
        source = INDICATOR.read_text()
        self.assertIn("def kick_metadata_watcher(self):", source)
        self.assertEqual(source.count("self.kick_metadata_watcher()"), 2)

    def test_output_mute_is_a_first_class_icon_state(self):
        # A muted default sink silences every app while the profile icon
        # claims HFP; the mute state must override the profile display and
        # sink/source pulse events must trigger a refresh to pick it up.
        source = INDICATOR.read_text()
        self.assertIn('elif state == "MUTED":', source)
        self.assertIn('["wpctl", "get-volume", "@DEFAULT_AUDIO_SINK@"]', source)
        self.assertIn("if self.adapter_powered and self.output_muted:", source)
        self.assertIn('self.set_icon_state("MUTED")', source)
        self.assertIn("Output muted — Ctrl-F1", source)
        self.assertIn('elif facilities & {"sink", "source"}:', source)

    def test_stream_and_client_events_do_not_refresh(self):
        events = (
            "Event 'new' on client #1\n"
            "Event 'change' on sink-input #2\n"
            "Event 'remove' on source-output #3\n"
        )
        self.assertEqual(
            set(module.PULSE_EVENT.findall(events)), {"client", "sink-input", "source-output"}
        )
        self.assertEqual(
            set(module.PULSE_EVENT.findall("Event 'change' on sink #4\n")), {"sink"}
        )

    def test_refresh_requests_are_coalesced(self):
        indicator = module.BluetoothIndicator.__new__(module.BluetoothIndicator)
        indicator.refresh_pending = False
        indicator.last_refresh_at = 0.0
        scheduled = []
        original = module.GLib.timeout_add
        module.GLib.timeout_add = lambda delay, callback: scheduled.append(delay)
        try:
            for _ in range(50):
                indicator.request_refresh()
        finally:
            module.GLib.timeout_add = original
        self.assertEqual(len(scheduled), 1)

    def test_transport_dead_triggers_rated_reconnect(self):
        # The zombie-eSCO wedge (HCI-proven) has exactly one remedy: an
        # ACL-level reconnect. The session manager publishes a
        # transport-dead generation; the indicator must reconnect the
        # headset once per incident, globally rate-limited.
        source = INDICATOR.read_text()
        self.assertIn("freeclip.session.transport-dead", source)
        self.assertIn('["bluetoothctl", "disconnect", FREECLIP_ADDRESS]', source)
        self.assertIn('["bluetoothctl", "connect", FREECLIP_ADDRESS]', source)
        self.assertIn("self.last_reconnect_generation", source)
        self.assertIn("self.last_reconnect_at + 60 - time.monotonic()", source)
        # Rate-limited requests are deferred, not dropped, and a replayed
        # stale transport-dead must not tear down a healthy link.
        self.assertIn("self.deferred_reconnect", source)
        self.assertIn('"HFP_RECONNECTING", "LOCAL_FALLBACK"', source)

    def test_failed_status_read_keeps_last_known_state(self):
        source = INDICATOR.read_text()
        self.assertIn("if session and session.get(\"state\"):", source)
        self.assertIn("return  # keep the last known cards", source)
        # FreeClip falls back to the physical card profile when the session
        # state is unreadable instead of showing LINK.
        self.assertIn("fall back to the physical profile", source)

    def test_indicator_respawns_dead_event_sources(self):
        source = INDICATOR.read_text()
        self.assertIn("respawning:", source)
        self.assertIn("faulthandler.enable()", source)

    def test_startup_launches_indicator(self):
        self.assertIn(
            'run "bluetooth-indicator" systemctl --user start bluetooth-indicator.service',
            STARTUP.read_text(),
        )
        unit = (ROOT / "systemd/bluetooth-indicator.service").read_text()
        self.assertIn("Restart=always", unit)
        self.assertIn("GDK_SCALE=2", unit)

    def test_restore_deploys_audio_stack(self):
        restore = (ROOT / "restore.sh").read_text()
        for unit in ("audio-mute-led.service", "bluetooth-indicator.service"):
            self.assertIn(f'install -Dm644 "$DIR/systemd/{unit}"', restore)
        # A fresh machine must come up with the HFP intent seeded.
        self.assertIn("desired-mode=hfp", restore)

    def test_bluez_scan_noise_is_ignored_while_real_changes_propagate(self):
        connected = {"/org/bluez/hci0/dev_C0_DA_5E_EC_FB_7F"}
        stranger = "/org/bluez/hci0/dev_33_7C_F4_C3_00_20"
        headset = "/org/bluez/hci0/dev_C0_DA_5E_EC_FB_7F"

        # BLE scan chatter (RSSI, ManufacturerData, unconnected add/remove) is ignored.
        self.assertIsNone(
            module.classify_bluez_signal(
                stranger,
                "org.freedesktop.DBus.Properties",
                "PropertiesChanged",
                ("org.bluez.Device1", {"RSSI": -82, "ManufacturerData": {76: [1]}}, []),
                connected,
            )
        )
        self.assertIsNone(
            module.classify_bluez_signal(
                "/",
                "org.freedesktop.DBus.ObjectManager",
                "InterfacesAdded",
                (stranger, {"org.bluez.Device1": {"Connected": False}}),
                connected,
            )
        )
        self.assertIsNone(
            module.classify_bluez_signal(
                "/",
                "org.freedesktop.DBus.ObjectManager",
                "InterfacesRemoved",
                (stranger, ["org.bluez.Device1"]),
                connected,
            )
        )
        self.assertIsNone(
            module.classify_bluez_signal(
                "/org/bluez/hci0",
                "org.freedesktop.DBus.Properties",
                "PropertiesChanged",
                ("org.bluez.Adapter1", {"Discovering": True}, []),
                connected,
            )
        )

        # Adapter power, device connect/disconnect, and connected device removal recycle graph.
        self.assertEqual(
            module.classify_bluez_signal(
                "/org/bluez/hci0",
                "org.freedesktop.DBus.Properties",
                "PropertiesChanged",
                ("org.bluez.Adapter1", {"Powered": False}, []),
                connected,
            ),
            "graph",
        )
        self.assertEqual(
            module.classify_bluez_signal(
                headset,
                "org.freedesktop.DBus.Properties",
                "PropertiesChanged",
                ("org.bluez.Device1", {"Connected": False}, []),
                connected,
            ),
            "graph",
        )
        self.assertEqual(
            module.classify_bluez_signal(
                "/",
                "org.freedesktop.DBus.ObjectManager",
                "InterfacesRemoved",
                (headset, ["org.bluez.Device1"]),
                connected,
            ),
            "graph",
        )

        # Battery updates on a connected headset refresh without killing pw-metadata.
        self.assertEqual(
            module.classify_bluez_signal(
                headset,
                "org.freedesktop.DBus.Properties",
                "PropertiesChanged",
                ("org.bluez.Battery1", {"Percentage": 80}, []),
                connected,
            ),
            "refresh",
        )

    def test_set_icon_state_skips_redraw_when_unchanged(self):
        indicator = module.BluetoothIndicator.__new__(module.BluetoothIndicator)
        indicator.icon_state = "hfp"
        draws = []

        class FakeIcon:
            def get_size(self):
                return 96

            def set_from_pixbuf(self, pixbuf):
                draws.append(pixbuf)

        indicator.icon = FakeIcon()
        indicator.status_icon = lambda state, size: (state, size)
        indicator.set_icon_state("hfp")
        self.assertEqual(draws, [])
        indicator.set_icon_state("a2dp")
        self.assertEqual(draws, [("a2dp", 96)])


if __name__ == "__main__":
    unittest.main()
