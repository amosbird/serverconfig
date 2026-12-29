#!/usr/bin/env python3

import configparser
import os
import pathlib
import shlex
import socket
import stat
import subprocess
import tempfile
import unittest


ROOT = pathlib.Path(__file__).resolve().parents[1]
APPS_DIR = ROOT / ".local" / "share" / "applications"
MIMEAPPS = ROOT / ".config" / "mimeapps.list"
WIN_HANDLER = ROOT / "scripts" / "win-handler.sh"
UNIWECOM_OPEN = ROOT / "scripts" / "uniwecom-open"
FEISHU_OPEN = ROOT / "scripts" / "feishu-open"
MYFEH = ROOT / "scripts" / "myfeh"
ZATHURA = ROOT / "scripts" / "zathura"


def parse_desktop(path: pathlib.Path) -> configparser.ConfigParser:
    parser = configparser.ConfigParser(interpolation=None, strict=False)
    parser.optionxform = str
    parser.read(path, encoding="utf-8")
    return parser


def make_stub(directory: pathlib.Path, name: str, body: str) -> pathlib.Path:
    stub = directory / name
    stub.write_text("#!/usr/bin/env bash\n" + body, encoding="utf-8")
    stub.chmod(stub.stat().st_mode | stat.S_IXUSR)
    return stub


class DesktopRegistrationTest(unittest.TestCase):
    def test_mimeapps_defaults_are_declared_in_repo_desktop_files(self):
        mimeapps = parse_desktop(MIMEAPPS)
        defaults = mimeapps["Default Applications"]

        for mime_type, value in defaults.items():
            desktop_name = value.split(";")[0]
            desktop_path = APPS_DIR / desktop_name
            if not desktop_path.exists():
                continue
            entry = parse_desktop(desktop_path)["Desktop Entry"]
            declared = {m for m in entry.get("MimeType", "").split(";") if m}
            self.assertIn(
                mime_type,
                declared,
                f"{desktop_name} must declare MimeType {mime_type}",
            )

    def test_repo_desktop_files_use_absolute_exec_and_tryexec(self):
        for desktop_path in sorted(APPS_DIR.glob("*.desktop")):
            if desktop_path.name.startswith("org.telegram.desktop._"):
                continue
            entry = parse_desktop(desktop_path)["Desktop Entry"]
            exec_cmd = shlex.split(entry["Exec"])[0]
            self.assertTrue(
                exec_cmd.startswith("/"),
                f"{desktop_path.name} Exec must use an absolute path for portal PATH",
            )
            if "TryExec" in entry:
                self.assertTrue(
                    entry["TryExec"].startswith("/"),
                    f"{desktop_path.name} TryExec must use an absolute path for portal PATH",
                )

    def test_local_file_handlers_use_percent_f(self):
        for name in ("mympv.desktop", "zathura.desktop", "myfeh.desktop"):
            entry = parse_desktop(APPS_DIR / name)["Desktop Entry"]
            self.assertIn("%f", entry["Exec"], f"{name} should use %f for local paths")
            self.assertNotIn("%u", entry["Exec"])
            self.assertNotIn("%U", entry["Exec"])

    def test_telegram_desktop_does_not_claim_nonexistent_dbus_activation(self):
        entry = parse_desktop(APPS_DIR / "org.telegram.desktop.desktop")["Desktop Entry"]
        self.assertNotEqual(entry.get("DBusActivatable"), "true")
        self.assertEqual(entry.get("TryExec"), "/opt/telegram/Telegram")
        # Must match Telegram's base::Platform::CheckUrlScheme() verbatim so
        # RegisterUrlScheme() does not overwrite ~/.config/mimeapps.list.
        self.assertEqual(entry.get("Exec"), "/opt/telegram/Telegram -- %u")

    def test_mimeapps_does_not_reference_generated_telegram_desktop(self):
        mimeapps = parse_desktop(MIMEAPPS)
        for section in ("Added Associations", "Default Applications"):
            for mime_type, value in mimeapps[section].items():
                entries = [item for item in value.split(";") if item]
                for desktop_name in entries:
                    self.assertFalse(
                        desktop_name.startswith("org.telegram.desktop._"),
                        f"{section} {mime_type} must not reference generated {desktop_name}",
                    )
        self.assertEqual(
            mimeapps["Default Applications"]["x-scheme-handler/tg"],
            "org.telegram.desktop.desktop;",
        )

    def test_wecom_schemes_route_to_native_uniwecom_handler(self):
        mimeapps = parse_desktop(MIMEAPPS)
        for section in ("Added Associations", "Default Applications"):
            for scheme in ("uniwecom", "wework", "wxwork", "wxworksaas"):
                self.assertEqual(
                    mimeapps[section][f"x-scheme-handler/{scheme}"],
                    "uniwecom.desktop;",
                )
        self.assertFalse((APPS_DIR / "wxwork.desktop").exists())

        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = pathlib.Path(tmp)
            bin_dir = tmpdir / "bin"
            bin_dir.mkdir()
            qtile_log = tmpdir / "qtile.log"
            wecom_log = tmpdir / "wecom.log"
            make_stub(bin_dir, "qtile", f'printf "%s\\n" "$*" > "{qtile_log}"\n')
            wecom_stub = make_stub(
                bin_dir, "uniwecom", f'printf "%s\\n" "$@" > "{wecom_log}"\n'
            )
            env = {
                "PATH": f"{bin_dir}:{os.environ['PATH']}",
                "UNIWECOM_BIN": str(wecom_stub),
            }
            uri = "wxwork://message?uin=12345&type=1"
            proc = subprocess.run(
                [str(UNIWECOM_OPEN), uri],
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(qtile_log.read_text(encoding="utf-8").strip(),
                             "cmd-obj -o group 2 -f toscreen")
            self.assertEqual(wecom_log.read_text(encoding="utf-8").strip(), uri)

    def test_feishu_schemes_route_to_native_feishu_handler(self):
        mimeapps = parse_desktop(MIMEAPPS)
        for section in ("Added Associations", "Default Applications"):
            for scheme in ("feishu", "feishu-open", "lark", "x-feishu"):
                self.assertEqual(
                    mimeapps[section][f"x-scheme-handler/{scheme}"],
                    "feishu.desktop;",
                )

        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = pathlib.Path(tmp)
            bin_dir = tmpdir / "bin"
            bin_dir.mkdir()
            qtile_log = tmpdir / "qtile.log"
            feishu_log = tmpdir / "feishu.log"
            make_stub(bin_dir, "qtile", f'printf "%s\\n" "$*" > "{qtile_log}"\n')
            feishu_stub = make_stub(
                bin_dir, "feishu", f'printf "%s\\n" "$@" > "{feishu_log}"\n'
            )
            env = {
                "PATH": f"{bin_dir}:{os.environ['PATH']}",
                "FEISHU_BIN": str(feishu_stub),
            }
            uri = "feishu://client/chat/open?openChatId=oc_12345"
            proc = subprocess.run(
                [str(FEISHU_OPEN), uri],
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(qtile_log.read_text(encoding="utf-8").strip(),
                             "cmd-obj -o group 4 -f toscreen")
            self.assertEqual(feishu_log.read_text(encoding="utf-8").strip(), uri)

    def test_zathura_resolves_helper_relative_to_script_dir(self):
        text = ZATHURA.read_text(encoding="utf-8")
        self.assertIn('"$script_dir/zathura_getfifo.pl"', text)

    def test_default_browser_handlers_and_xprofile_browser_env(self):
        mimeapps = parse_desktop(MIMEAPPS)
        defaults = mimeapps["Default Applications"]
        for mime_type in (
            "x-scheme-handler/http",
            "x-scheme-handler/https",
            "text/html",
            "application/xhtml+xml",
            "application/xhtml_xml",
        ):
            self.assertEqual(defaults[mime_type], "chromium-amos.desktop;")

        entry = parse_desktop(APPS_DIR / "chromium-amos.desktop")["Desktop Entry"]
        self.assertEqual(entry["Exec"], "/home/amos/scripts/chromium %U")
        categories = {c for c in entry.get("Categories", "").split(";") if c}
        self.assertIn("WebBrowser", categories)

        xprofile = (ROOT / ".xprofile").read_text(encoding="utf-8")
        self.assertIn('export BROWSER="$HOME/scripts/chromium"', xprofile)
        self.assertRegex(xprofile, r"_envs=\([\s\S]*\bBROWSER\b[\s\S]*\)")


class WinHandlerTest(unittest.TestCase):
    def _run_win_handler(
        self,
        args: list[str],
        *,
        xfreerdp_running: bool = True,
        rdp2tcp_running: bool = True,
    ):
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = pathlib.Path(tmp)
            qtile_log = tmpdir / "qtile.log"
            notify_log = tmpdir / "notify.log"

            pgrep_cases = []
            if xfreerdp_running:
                pgrep_cases.append("xfreerdp*) exit 0 ;;")
            if rdp2tcp_running:
                pgrep_cases.append("rdp2tcp) exit 0 ;;")
            make_stub(
                tmpdir,
                "pgrep",
                'case "${*: -1}" in\n' + "\n".join(pgrep_cases) + "\n*) exit 1 ;;\nesac\n",
            )
            make_stub(
                tmpdir,
                "qtile",
                f'printf "%s\\n" "$*" >> "{qtile_log}"\n',
            )
            make_stub(
                tmpdir,
                "notify-send",
                f'printf "%s\\n" "$*" >> "{notify_log}"\n',
            )

            sock = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
            sock.bind(("127.0.0.1", 0))
            sock.settimeout(0.5)
            port = sock.getsockname()[1]
            try:
                env = os.environ.copy()
                env["PATH"] = f"{tmpdir}:/usr/local/bin:/usr/bin"
                env["WIN_HANDLER_PORT"] = str(port)
                proc = subprocess.run(
                    [str(WIN_HANDLER), *args],
                    env=env,
                    capture_output=True,
                    text=True,
                    check=False,
                )
                try:
                    packet = sock.recv(4096).decode("utf-8")
                except socket.timeout:
                    packet = None
            finally:
                sock.close()

            qtile_calls = qtile_log.read_text(encoding="utf-8") if qtile_log.exists() else ""
            notify_calls = notify_log.read_text(encoding="utf-8") if notify_log.exists() else ""
            return proc, packet, qtile_calls, notify_calls

    def test_quotes_ampersand_and_escapes_double_quote(self):
        uri = 'wxwork://message?uin=8444250993322557&type=1&q="test"'
        proc, packet, qtile_calls, notify_calls = self._run_win_handler([uri])

        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertEqual(proc.stdout, "")
        self.assertEqual(
            packet,
            'cmd /v:off /c start "" "wxwork://message?uin=8444250993322557&type=1&q=%22test%22"\n',
        )
        self.assertEqual(qtile_calls.strip(), "cmd-obj -o group w -f toscreen")
        self.assertEqual(notify_calls, "")

    def test_rejects_newline_injection_and_empty_uri(self):
        for bad_uri in ([], [""], ["wxwork://a\ncalc.exe"], ["wxwork://a\rcalc.exe"]):
            with self.subTest(bad_uri=bad_uri):
                proc, packet, qtile_calls, notify_calls = self._run_win_handler(bad_uri)
                self.assertNotEqual(proc.returncode, 0)
                self.assertIsNone(packet)
                self.assertEqual(qtile_calls, "")
                self.assertIn("Invalid remote Windows URI", notify_calls)

    def test_notifies_when_xfreerdp_or_rdp2tcp_missing(self):
        proc, packet, qtile_calls, notify_calls = self._run_win_handler(
            ["wxwork://message?uin=1"], xfreerdp_running=False
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIsNone(packet)
        self.assertEqual(qtile_calls, "")
        self.assertIn("There is no remote Windows", notify_calls)

        proc, packet, qtile_calls, notify_calls = self._run_win_handler(
            ["wxwork://message?uin=1"], xfreerdp_running=True, rdp2tcp_running=False
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIsNone(packet)
        self.assertEqual(qtile_calls, "")
        self.assertIn("rdp2tcp is not running", notify_calls)


class MyFehTest(unittest.TestCase):
    def test_rotates_webp_and_spaces_without_substring_collision(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = pathlib.Path(tmp)
            bin_dir = tmpdir / "bin"
            img_dir = tmpdir / "imgs"
            bin_dir.mkdir()
            img_dir.mkdir()

            for name in ("a.png", "ba.png", "my photo.webp", "z.tiff"):
                (img_dir / name).write_bytes(b"")

            feh_log = tmpdir / "feh.log"
            pkill_log = tmpdir / "pkill.log"
            make_stub(bin_dir, "pkill", f'printf "%s\\n" "$*" >> "{pkill_log}"\n')
            make_stub(bin_dir, "feh", f'printf "%s\\n" "$@" > "{feh_log}"\n')

            env = os.environ.copy()
            env["PATH"] = f"{bin_dir}:/usr/local/bin:/usr/bin"
            proc = subprocess.run(
                [str(MYFEH), str(img_dir / "my photo.webp")],
                env=env,
                capture_output=True,
                text=True,
                check=False,
            )

            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(pkill_log.read_text(encoding="utf-8").strip(), "-x feh")
            self.assertEqual(
                feh_log.read_text(encoding="utf-8").splitlines(),
                ["-g", "1280x800", "my photo.webp", "z.tiff", "a.png", "ba.png"],
            )


if __name__ == "__main__":
    unittest.main()
