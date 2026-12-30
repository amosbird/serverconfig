#!/usr/bin/env python3
"""Offline unit tests for USB-only scrcpy 5.x phone workflow scripts."""

import json
import os
import pathlib
import stat
import subprocess
import tempfile
import unittest


ROOT = pathlib.Path(__file__).resolve().parents[1]
SCRIPTS = ROOT / "scripts"
PHONE_MIRROR = SCRIPTS / "phone-mirror"
PHONE_MEDIA = SCRIPTS / "phone-media"
PHONE_SWIPE = SCRIPTS / "phone-swipe"
SCRCPY_WRAPPER = SCRIPTS / "scrcpy"
ROFIPHONE = SCRIPTS / "rofiphone"
TEMP_ROOT = ROOT / ".tmp"


def write_exec(path: pathlib.Path, body: str) -> pathlib.Path:
    path.write_text(body, encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return path


class PhoneWorkflowTest(unittest.TestCase):
    def setUp(self):
        TEMP_ROOT.mkdir(parents=True, exist_ok=True)
        self.tmpdir = pathlib.Path(self.enterContext(tempfile.TemporaryDirectory(dir=TEMP_ROOT)))
        self.log_file = self.tmpdir / "calls.jsonl"
        self.bin_dir = self.tmpdir / "bin"
        self.bin_dir.mkdir()

    def make_recorder(self, name: str, stdout: str = "", exit_code: int = 0) -> pathlib.Path:
        return write_exec(
            self.bin_dir / name,
            f"""#!/usr/bin/env python3
import json, pathlib, sys
log = pathlib.Path({str(self.log_file)!r})
with log.open("a", encoding="utf-8") as fh:
    fh.write(json.dumps({{"bin": {name!r}, "argv": sys.argv[1:]}}) + "\\n")
if {stdout!r}:
    sys.stdout.write({stdout!r})
sys.exit({exit_code})
""",
        )

    def read_calls(self):
        if not self.log_file.exists():
            return []
        return [
            json.loads(line)
            for line in self.log_file.read_text(encoding="utf-8").splitlines()
            if line.strip()
        ]

    def base_env(self, **overrides):
        env = os.environ.copy()
        env["XDG_CACHE_HOME"] = str(self.tmpdir / "cache")
        env["TMPDIR"] = str(self.tmpdir)
        env["HOME"] = str(self.tmpdir / "home")
        (self.tmpdir / "home").mkdir(exist_ok=True)
        env.update(overrides)
        return env

    def test_legacy_gnirehtet_and_scrcpy_scripts_are_removed(self):
        for rel in ("scripts/rungnirehtet", "scripts/runscrcpy", "scripts/androidclip"):
            self.assertFalse((ROOT / rel).exists(), f"{rel} should be removed")
        startup = (ROOT / "scripts/startup").read_text(encoding="utf-8")
        self.assertNotIn("rungnirehtet", startup)
        self.assertNotIn("runscrcpy", startup)

    def test_scripts_have_valid_bash_syntax_and_executable_bits(self):
        for script in (PHONE_MIRROR, PHONE_SWIPE, SCRCPY_WRAPPER, ROFIPHONE):
            self.assertTrue(os.access(script, os.X_OK), f"{script} must be executable")
            res = subprocess.run(
                ["bash", "-n", str(script)],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(res.returncode, 0, res.stderr)
        self.assertTrue(os.access(PHONE_MEDIA, os.X_OK), f"{PHONE_MEDIA} must be executable")
        res = subprocess.run(
            ["python3", "-B", "-m", "py_compile", str(PHONE_MEDIA)],
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(res.returncode, 0, res.stderr)

    def test_scrcpy_wrapper_delegates_no_args_to_phone_mirror_and_passes_through_args(self):
        fake_mirror = self.make_recorder("phone-mirror")
        fake_scrcpy = self.make_recorder("scrcpy")
        env = self.base_env(
            PHONE_MIRROR_BIN=str(fake_mirror),
            SCRCPY_BIN=str(fake_scrcpy),
        )

        r1 = subprocess.run([str(SCRCPY_WRAPPER)], env=env, capture_output=True, text=True)
        self.assertEqual(r1.returncode, 0, r1.stderr)
        r2 = subprocess.run(
            [str(SCRCPY_WRAPPER), "--version"],
            env=env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(r2.returncode, 0, r2.stderr)

        self.assertEqual(
            self.read_calls(),
            [
                {"bin": "phone-mirror", "argv": []},
                {"bin": "scrcpy", "argv": ["--version"]},
            ],
        )

    def test_phone_mirror_selects_usb_only_and_uses_uhid_external_keyboard_defaults(self):
        adb_out = (
            "* daemon not running; starting now at tcp:5037\n"
            "* daemon started successfully\n"
            "List of devices attached\n"
            "192.168.1.42:5555      device product:wifi model:Pixel_WiFi transport_id:1\n"
            "adb-ABC123-xyz._adb-tls-connect._tcp device product:tls model:TLS_Phone\n"
            "emulator-5554          device product:sdk model:Emulator\n"
            "R5CT12345AB            device usb:1-2 product:s24 model:SM_S9210 transport_id:4\n"
        )
        fake_adb = self.make_recorder("adb", stdout=adb_out)
        fake_scrcpy = self.make_recorder("scrcpy")
        fake_dunst = self.make_recorder("dunstify")
        env = self.base_env(
            ADB_BIN=str(fake_adb),
            SCRCPY_BIN=str(fake_scrcpy),
            DUNSTIFY_BIN=str(fake_dunst),
        )

        res = subprocess.run([str(PHONE_MIRROR)], env=env, capture_output=True, text=True)
        self.assertEqual(res.returncode, 0, res.stderr)

        calls = self.read_calls()
        scrcpy_call = next(c for c in calls if c["bin"] == "scrcpy")
        self.assertEqual(
            scrcpy_call["argv"],
            [
                "-s", "R5CT12345AB",
                "--window-title=scrcpy-phone",
                "--hwdec=auto",
                "--max-fps=60",
                "--video-bit-rate=12M",
                "--keyboard=uhid",
                "--shortcut-mod=lctrl,lalt,rsuper,lsuper",
                "--no-mouse-hover",
                "--disable-screensaver",
                "--window-borderless",
                "--no-window-aspect-ratio-lock",
                "--turn-screen-off",
                "--no-audio",
            ],
        )

    def test_phone_mirror_rejects_tcpip_only_and_alerts_dock_without_dunstify(self):
        import socket

        self.assertNotIn("dunstify", PHONE_MIRROR.read_text(encoding="utf-8"))
        cases = [
            (
                "List of devices attached\n192.168.1.8:5555 device model:WifiOnly\n",
                "disconnected",
                "未检测到 USB",
            ),
            (
                "List of devices attached\nUSB999 unauthorized usb:1-1\n",
                "unauthorized",
                "允许 USB 调试授权",
            ),
            (
                "List of devices attached\nUSB888 offline usb:1-1\n",
                "offline",
                "USB 手机离线",
            ),
        ]
        for idx, (adb_out, expected_reason, expected_fragment) in enumerate(cases):
            with self.subTest(reason=expected_reason):
                self.log_file.unlink(missing_ok=True)
                sock_path = self.tmpdir / f"mirror-case-{idx}.sock"
                srv = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
                srv.bind(str(sock_path))
                srv.setblocking(False)
                self.addCleanup(srv.close)

                fake_adb = self.make_recorder("adb", stdout=adb_out)
                fake_scrcpy = self.make_recorder("scrcpy")
                env = self.base_env(
                    ADB_BIN=str(fake_adb),
                    SCRCPY_BIN=str(fake_scrcpy),
                    PHONE_MEDIA_SOCK=str(sock_path),
                )
                res = subprocess.run([str(PHONE_MIRROR)], env=env, capture_output=True, text=True)
                self.assertNotEqual(res.returncode, 0)
                calls = self.read_calls()
                self.assertFalse(any(c["bin"] == "scrcpy" for c in calls))
                msg = json.loads(srv.recv(2048).decode("utf-8"))
                self.assertEqual(msg["error"], expected_reason)
                self.assertIn(expected_fragment, msg["detail"])

    def test_phone_mirror_flex_app_and_audio_modes(self):
        adb_out = "List of devices attached\nUSB001 device usb:1-3 model:PhoneA\n"
        fake_adb = self.make_recorder("adb", stdout=adb_out)
        fake_scrcpy = self.make_recorder("scrcpy")
        fake_dunst = self.make_recorder("dunstify")
        env = self.base_env(
            ADB_BIN=str(fake_adb),
            SCRCPY_BIN=str(fake_scrcpy),
            DUNSTIFY_BIN=str(fake_dunst),
        )

        r_app = subprocess.run(
            [str(PHONE_MIRROR), "--app", "com.tencent.mm", "--label", "WeChat"],
            env=env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(r_app.returncode, 0, r_app.stderr)

        r_audio = subprocess.run(
            [str(PHONE_MIRROR), "--audio"],
            env=env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(r_audio.returncode, 0, r_audio.stderr)

        scrcpy_calls = [c["argv"] for c in self.read_calls() if c["bin"] == "scrcpy"]
        self.assertEqual(len(scrcpy_calls), 2)
        self.assertEqual(
            scrcpy_calls[0],
            [
                "-s", "USB001",
                "--window-title=scrcpy-app: WeChat",
                "--hwdec=auto",
                "--max-fps=60",
                "--video-bit-rate=12M",
                "--keyboard=uhid",
                "--shortcut-mod=lctrl,lalt,rsuper,lsuper",
                "--no-mouse-hover",
                "--disable-screensaver",
                "--new-display=/240",
                "--flex-display",
                "--no-vd-system-decorations",
                "--no-vd-destroy-content",
                "--start-app=com.tencent.mm",
                "--no-audio",
            ],
        )
        self.assertNotIn("--no-audio", scrcpy_calls[1])
        self.assertIn("--turn-screen-off", scrcpy_calls[1])
        self.assertIn("--window-borderless", scrcpy_calls[1])
        self.assertNotIn("--stay-awake", scrcpy_calls[1])
        self.assertNotIn("--power-off-on-close", scrcpy_calls[1])
        self.assertIn("--keyboard=uhid", scrcpy_calls[1])

    def test_phone_mirror_multiple_usb_devices_uses_rofi_picker(self):
        adb_out = (
            "List of devices attached\n"
            "USB001 device usb:1-1 model:Pixel_8\n"
            "USB002 device usb:1-2 model:Galaxy_S24\n"
        )
        fake_adb = self.make_recorder("adb", stdout=adb_out)
        fake_scrcpy = self.make_recorder("scrcpy")
        fake_rofi = self.make_recorder("rofi", stdout="USB002 (Galaxy_S24)\n")
        env = self.base_env(
            ADB_BIN=str(fake_adb),
            SCRCPY_BIN=str(fake_scrcpy),
            ROFI_BIN=str(fake_rofi),
        )

        res = subprocess.run(
            [str(PHONE_MIRROR), "--resolve-serial"],
            env=env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "USB002")

    def test_rofiphone_parses_app_cache_and_copies_screenshot_to_copyq(self):
        adb_script = write_exec(
            self.bin_dir / "adb",
            f"""#!/usr/bin/env python3
import json, pathlib, sys
log = pathlib.Path({str(self.log_file)!r})
with log.open("a", encoding="utf-8") as fh:
    fh.write(json.dumps({{"bin": "adb", "argv": sys.argv[1:]}}) + "\\n")
if sys.argv[1:3] == ["devices", "-l"]:
    sys.stdout.write("List of devices attached\\nUSB001 device usb:1-1 model:Pixel\\n")
elif "screencap" in sys.argv:
    sys.stdout.buffer.write(b"\\x89PNG\\r\\n\\x1a\\nfake-png-bytes")
""",
        )
        scrcpy_out = (
            "List of apps:\n"
            " * WeChat                         com.tencent.mm\n"
            " * Chrome Beta                    com.chrome.beta\n"
            " - Settings                       com.android.settings\n"
        )
        fake_scrcpy = self.make_recorder("scrcpy", stdout=scrcpy_out)
        fake_copyq = write_exec(
            self.bin_dir / "copyq",
            f"""#!/usr/bin/env python3
import json, pathlib, sys
data = sys.stdin.buffer.read()
log = pathlib.Path({str(self.log_file)!r})
with log.open("a", encoding="utf-8") as fh:
    fh.write(json.dumps({{"bin": "copyq", "argv": sys.argv[1:], "bytes": len(data)}}) + "\\n")
""",
        )
        fake_dunst = self.make_recorder("dunstify")
        env = self.base_env(
            ADB_BIN=str(adb_script),
            SCRCPY_BIN=str(fake_scrcpy),
            COPYQ_BIN=str(fake_copyq),
            DUNSTIFY_BIN=str(fake_dunst),
            PHONE_MIRROR_BIN=str(PHONE_MIRROR),
        )

        r_refresh = subprocess.run(
            [str(ROFIPHONE), "refresh"],
            env=env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(r_refresh.returncode, 0, r_refresh.stderr)
        cache_file = self.tmpdir / "cache/rofiphone/apps-USB001.tsv"
        self.assertEqual(
            cache_file.read_text(encoding="utf-8").splitlines(),
            [
                "user\tWeChat\tcom.tencent.mm",
                "user\tChrome Beta\tcom.chrome.beta",
                "sys\tSettings\tcom.android.settings",
            ],
        )

        r_shot = subprocess.run(
            [str(ROFIPHONE), "screenshot"],
            env=env,
            capture_output=True,
            text=True,
        )
        self.assertEqual(r_shot.returncode, 0, r_shot.stderr)
        copyq_calls = [c for c in self.read_calls() if c["bin"] == "copyq"]
        self.assertEqual(len(copyq_calls), 1)
        self.assertEqual(copyq_calls[0]["argv"], ["copyImage", "-"])
        self.assertGreater(copyq_calls[0]["bytes"], 8)

    def test_phone_mirror_treats_usb_unplug_and_sigterm_as_normal_silent_exit(self):
        import socket

        adb_out = "List of devices attached\nUSB001 device usb:1-1 model:Redmi\n"
        cases = [
            ("exit_code_2_disconnect", "echo 'WARN: Device disconnected' >&2\nexit 2\n"),
            ("exit_code_1_device_disconnected", "echo 'WARN: Device disconnected' >&2\nexit 1\n"),
            ("sigterm_replace", "exit 143\n"),
        ]
        for name, script_body in cases:
            with self.subTest(case=name):
                sock_path = self.tmpdir / f"unplug-{name}.sock"
                srv = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
                srv.bind(str(sock_path))
                srv.setblocking(False)
                self.addCleanup(srv.close)

                fake_adb = self.make_recorder("adb", stdout=adb_out)
                fake_scrcpy = write_exec(
                    self.bin_dir / f"scrcpy-{name}",
                    "#!/usr/bin/env bash\n" + script_body,
                )
                env = self.base_env(
                    ADB_BIN=str(fake_adb),
                    SCRCPY_BIN=str(fake_scrcpy),
                    PHONE_MEDIA_SOCK=str(sock_path),
                )
                res = subprocess.run([str(PHONE_MIRROR)], env=env, capture_output=True, text=True)
                self.assertEqual(res.returncode, 0, res.stderr)
                with self.assertRaises(BlockingIOError):
                    srv.recv(2048)

    def test_phone_mirror_alerts_dock_and_logs_on_real_scrcpy_startup_failure(self):
        import socket

        adb_out = "List of devices attached\nUSB001 device usb:1-1 model:Redmi\n"
        fake_adb = self.make_recorder("adb", stdout=adb_out)
        fake_scrcpy = write_exec(
            self.bin_dir / "scrcpy",
            "#!/usr/bin/env bash\necho 'ERROR: Interop vaapi unavailable' >&2\nexit 1\n",
        )
        sock_path = self.tmpdir / "fail.sock"
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
        srv.bind(str(sock_path))
        srv.setblocking(False)
        self.addCleanup(srv.close)

        env = self.base_env(
            ADB_BIN=str(fake_adb),
            SCRCPY_BIN=str(fake_scrcpy),
            PHONE_MEDIA_SOCK=str(sock_path),
        )

        res = subprocess.run([str(PHONE_MIRROR)], env=env, capture_output=True, text=True)
        self.assertEqual(res.returncode, 1)
        msg = json.loads(srv.recv(2048).decode("utf-8"))
        self.assertEqual(msg["error"], "error")
        self.assertIn("Interop vaapi unavailable", msg["detail"])
        log_file = self.tmpdir / "cache/phone-mirror/last.log"
        self.assertIn("Interop vaapi unavailable", log_file.read_text(encoding="utf-8"))

    def test_phone_mirror_auto_recovers_from_adb_no_permissions_hotplug_race(self):
        state_file = self.tmpdir / "adb_killed"
        adb_script = write_exec(
            self.bin_dir / "adb",
            f"""#!/usr/bin/env python3
import json, pathlib, sys
log = pathlib.Path({str(self.log_file)!r})
state = pathlib.Path({str(state_file)!r})
with log.open("a", encoding="utf-8") as fh:
    fh.write(json.dumps({{"bin": "adb", "argv": sys.argv[1:]}}) + "\\n")
if sys.argv[1:] == ["kill-server"]:
    state.write_text("1", encoding="utf-8")
elif sys.argv[1:3] == ["devices", "-l"]:
    if state.exists():
        sys.stdout.write("List of devices attached\\n4aa18dc3 device usb:1-5.4 model:24117RK2CC\\n")
    else:
        sys.stdout.write(
            "List of devices attached\\n"
            "4aa18dc3 no permissions (missing udev rules?) usb:1-5.4 transport_id:16\\n"
        )
""",
        )
        fake_scrcpy = self.make_recorder("scrcpy")
        fake_dunst = self.make_recorder("dunstify")
        env = self.base_env(
            ADB_BIN=str(adb_script),
            SCRCPY_BIN=str(fake_scrcpy),
            DUNSTIFY_BIN=str(fake_dunst),
        )

        res = subprocess.run([str(PHONE_MIRROR)], env=env, capture_output=True, text=True)
        self.assertEqual(res.returncode, 0, res.stderr)
        calls = self.read_calls()
        self.assertIn({"bin": "adb", "argv": ["kill-server"]}, calls)
        scrcpy_calls = [c for c in calls if c["bin"] == "scrcpy"]
        self.assertEqual(len(scrcpy_calls), 1)
        self.assertEqual(scrcpy_calls[0]["argv"][:2], ["-s", "4aa18dc3"])

    def test_phone_mirror_reports_persistent_no_permissions_clearly(self):
        import socket

        adb_out = (
            "List of devices attached\n"
            "4aa18dc3 no permissions (missing udev rules?) usb:1-5.4 transport_id:16\n"
        )
        fake_adb = self.make_recorder("adb", stdout=adb_out)
        fake_scrcpy = self.make_recorder("scrcpy")
        sock_path = self.tmpdir / "noperm.sock"
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
        srv.bind(str(sock_path))
        srv.setblocking(False)
        self.addCleanup(srv.close)

        env = self.base_env(
            ADB_BIN=str(fake_adb),
            SCRCPY_BIN=str(fake_scrcpy),
            PHONE_MEDIA_SOCK=str(sock_path),
        )

        res = subprocess.run([str(PHONE_MIRROR)], env=env, capture_output=True, text=True)
        self.assertNotEqual(res.returncode, 0)
        msg = json.loads(srv.recv(2048).decode("utf-8"))
        self.assertEqual(msg["error"], "no_permissions")
        self.assertIn("no permissions", msg["detail"])

    def test_xkeysnail_maps_escape_to_android_back_in_scrcpy(self):
        cfg = (ROOT / "xkeysnail.py").read_text(encoding="utf-8")
        self.assertIn('re.compile(r"^scrcpy$")', cfg)
        self.assertIn('K("esc"): K("RM-b")', cfg)

    def test_phone_swipe_caches_override_size_and_runs_usb_swipes(self):
        adb_script = write_exec(
            self.bin_dir / "adb",
            f"""#!/usr/bin/env python3
import json, pathlib, sys
log = pathlib.Path({str(self.log_file)!r})
with log.open("a", encoding="utf-8") as fh:
    fh.write(json.dumps({{"bin": "adb", "argv": sys.argv[1:]}}) + "\\n")
if sys.argv[1:] == ["-d", "shell", "wm", "size"]:
    sys.stdout.write("Physical size: 1440x3200\\nOverride size: 1080x2400\\n")
""",
        )
        env = self.base_env(ADB_BIN=str(adb_script))

        r_left = subprocess.run([str(PHONE_SWIPE), "left"], env=env, capture_output=True, text=True)
        self.assertEqual(r_left.returncode, 0, r_left.stderr)
        r_right = subprocess.run([str(PHONE_SWIPE), "right"], env=env, capture_output=True, text=True)
        self.assertEqual(r_right.returncode, 0, r_right.stderr)
        r_back = subprocess.run([str(PHONE_SWIPE), "back"], env=env, capture_output=True, text=True)
        self.assertEqual(r_back.returncode, 0, r_back.stderr)

        calls = [c["argv"] for c in self.read_calls() if c["bin"] == "adb"]
        self.assertEqual(
            calls,
            [
                ["-d", "shell", "wm", "size"],
                ["-d", "shell", "input", "swipe", "864", "1200", "216", "1200", "160"],
                ["-d", "shell", "input", "swipe", "216", "1200", "864", "1200", "160"],
                ["-d", "shell", "input", "keyevent", "KEYCODE_BACK"],
            ],
        )

    def test_touchegg_config_valid_xml_and_binds_scrcpy_gestures(self):
        import xml.etree.ElementTree as ET

        tree = ET.parse(ROOT / ".config/touchegg/touchegg.conf")
        apps = [el for el in tree.getroot().findall("application") if el.attrib.get("name") == "scrcpy"]
        self.assertEqual(len(apps), 1)
        cmds = {
            (g.attrib["fingers"], g.attrib["direction"]): (
                g.find("action/command").text,
                g.find("action/on").text,
            )
            for g in apps[0].findall("gesture")
        }
        self.assertEqual(cmds[("3", "LEFT")], ("/home/amos/scripts/phone-swipe left &", "begin"))
        self.assertEqual(cmds[("3", "RIGHT")], ("/home/amos/scripts/phone-swipe right &", "begin"))
        self.assertEqual(cmds[("4", "LEFT")], ("/home/amos/scripts/phone-swipe back &", "begin"))
        self.assertEqual(cmds[("4", "UP")], ("/home/amos/scripts/phone-swipe home &", "begin"))

    def test_phone_media_prev_next_and_call_aware_toggle_pulses_dock_without_notifications(self):
        import socket

        stub_bin = self.tmpdir / "android_bin"
        stub_bin.mkdir()
        write_exec(
            stub_bin / "dumpsys",
            """#!/usr/bin/env bash
if [[ "${1:-}" == "telephony.registry" ]]; then
    printf '    mCallState=%s\\n    mCallState=%s\\n' "${FAKE_CALL_SIM1:-0}" "${FAKE_CALL_SIM2:-0}"
elif [[ "${1:-}" == "media_session" ]]; then
    if [[ "${FAKE_MEDIA_MODE:-stack}" == "empty" ]]; then
        printf '  Sessions Stack - have 0 sessions:\\n'
    else
        cat <<EOF
  Media button session is com.ss.android.ugc.aweme/FeedPlayerSession/65 (userId=0)
  Sessions Stack - have 2 sessions:
    Tag com.luna.music/Tag/24 (userId=0)
      package=com.luna.music
      active=true
      flags=3
      state=PlaybackState {state=${FAKE_LUNA_STATE:-PAUSED(2)}, position=431600}
      metadata: size=8, description=Track A, Artist B, Album C
    FeedPlayerSession com.ss.android.ugc.aweme/FeedPlayerSession/65 (userId=0)
      package=com.ss.android.ugc.aweme
      active=true
      flags=0
      state=PlaybackState {state=STOPPED(1), position=0}
      metadata: null
  Sessions Stack - have 0 sessions:
EOF
    fi
fi
""",
        )
        write_exec(
            stub_bin / "cmd",
            f"""#!/usr/bin/env python3
import json, pathlib, sys
stdin_lines = [line.strip() for line in sys.stdin.read().splitlines() if line.strip()] if not sys.stdin.isatty() else []
with pathlib.Path({str(self.log_file)!r}).open("a", encoding="utf-8") as fh:
    fh.write(json.dumps({{"bin": "android_cmd", "argv": sys.argv[1:], "stdin": stdin_lines}}) + "\\n")
""",
        )
        write_exec(
            stub_bin / "input",
            f"""#!/usr/bin/env python3
import json, pathlib, sys
with pathlib.Path({str(self.log_file)!r}).open("a", encoding="utf-8") as fh:
    fh.write(json.dumps({{"bin": "android_input", "argv": sys.argv[1:]}}) + "\\n")
""",
        )
        fake_adb = write_exec(
            self.bin_dir / "adb",
            f"""#!/usr/bin/env python3
import os, subprocess, sys
assert sys.argv[1:3] == ["-d", "shell"], sys.argv
env = os.environ.copy()
env["PATH"] = {str(stub_bin)!r} + ":" + env.get("PATH", "")
res = subprocess.run(["sh", "-c", sys.argv[3]], env=env)
sys.exit(res.returncode)
""",
        )
        sock_path = self.tmpdir / "dock.sock"
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
        srv.bind(str(sock_path))
        srv.setblocking(False)
        self.addCleanup(srv.close)

        env = self.base_env(ADB_BIN=str(fake_adb), PHONE_MEDIA_SOCK=str(sock_path))
        # Direct session targeting bypasses zombie Douyin FeedPlayerSession
        self.assertEqual(subprocess.run([str(PHONE_MEDIA), "prev"], env=env).returncode, 0)
        self.assertEqual(
            subprocess.run([str(PHONE_MEDIA), "next", "--from-dock"], env=env).returncode, 0
        )
        self.assertEqual(
            subprocess.run(
                [str(PHONE_MEDIA), "toggle"],
                env={**env, "FAKE_LUNA_STATE": "PAUSED(2)"},
            ).returncode,
            0,
        )
        self.assertEqual(
            subprocess.run(
                [str(PHONE_MEDIA), "toggle"],
                env={**env, "FAKE_LUNA_STATE": "PLAYING(3)"},
            ).returncode,
            0,
        )
        # Empty stack falls back cleanly to system dispatch
        self.assertEqual(
            subprocess.run(
                [str(PHONE_MEDIA), "toggle"],
                env={**env, "FAKE_MEDIA_MODE": "empty"},
            ).returncode,
            0,
        )
        # Cellular calls always take priority on toggle
        self.assertEqual(
            subprocess.run(
                [str(PHONE_MEDIA), "toggle"],
                env={**env, "FAKE_CALL_SIM1": "0", "FAKE_CALL_SIM2": "1"},
            ).returncode,
            0,
        )
        self.assertEqual(
            subprocess.run(
                [str(PHONE_MEDIA), "toggle"],
                env={**env, "FAKE_CALL_SIM1": "2", "FAKE_CALL_SIM2": "0"},
            ).returncode,
            0,
        )

        dock_msgs = []
        while True:
            try:
                dock_msgs.append(json.loads(srv.recv(1024).decode("utf-8")))
            except BlockingIOError:
                break

        self.assertEqual(
            dock_msgs,
            [
                {"pulse": "prev"},
                {"refresh": True},
                {"refresh": True},  # --from-dock skips duplicate pulse
                {"pulse": "toggle"},
                {"refresh": True},
                {"pulse": "toggle"},
                {"refresh": True},
                {"pulse": "toggle"},
                {"refresh": True},
                {"pulse": "toggle"},
                {"refresh": True},
                {"pulse": "toggle"},
                {"refresh": True},
            ],
        )

        android_calls = [
            c for c in self.read_calls() if c["bin"] in ("android_cmd", "android_input")
        ]
        self.assertEqual(
            android_calls,
            [
                {"bin": "android_cmd", "argv": ["media_session", "monitor", "Tag"], "stdin": ["previous", "q"]},
                {"bin": "android_cmd", "argv": ["media_session", "monitor", "Tag"], "stdin": ["next", "q"]},
                {"bin": "android_cmd", "argv": ["media_session", "monitor", "Tag"], "stdin": ["play", "q"]},
                {"bin": "android_cmd", "argv": ["media_session", "monitor", "Tag"], "stdin": ["pause", "q"]},
                {"bin": "android_cmd", "argv": ["media_session", "dispatch", "play-pause"], "stdin": []},
                {"bin": "android_input", "argv": ["keyevent", "KEYCODE_HEADSETHOOK"]},
                {"bin": "android_input", "argv": ["keyevent", "KEYCODE_ENDCALL"]},
            ],
        )
        self.assertNotIn("dunstify", PHONE_MEDIA.read_text(encoding="utf-8"))

    def test_phone_media_sends_structured_error_alert_to_dock_when_disconnected(self):
        import socket

        fake_adb = write_exec(
            self.bin_dir / "adb",
            "#!/usr/bin/env bash\necho 'adb: no devices/emulators found' >&2\nexit 1\n",
        )
        sock_path = self.tmpdir / "err.sock"
        srv = socket.socket(socket.AF_UNIX, socket.SOCK_DGRAM)
        srv.bind(str(sock_path))
        srv.setblocking(False)
        self.addCleanup(srv.close)

        env = self.base_env(ADB_BIN=str(fake_adb), PHONE_MEDIA_SOCK=str(sock_path))
        res = subprocess.run([str(PHONE_MEDIA), "toggle"], env=env, capture_output=True, text=True)
        self.assertNotEqual(res.returncode, 0)

        msgs = []
        while True:
            try:
                msgs.append(json.loads(srv.recv(1024).decode("utf-8")))
            except BlockingIOError:
                break
        self.assertEqual(msgs[0], {"pulse": "toggle"})
        self.assertEqual(msgs[1]["error"], "disconnected")
        self.assertEqual(msgs[1]["button"], "toggle")


if __name__ == "__main__":
    unittest.main()
