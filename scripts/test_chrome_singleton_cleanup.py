#!/usr/bin/env python3

import importlib.util
import json
import os
import pathlib
import socket
import subprocess
import tempfile
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[1]
CLEANER = ROOT / "scripts/chrome-profile-running.py"
CHROMIUM = ROOT / "scripts/chromium"
BOOKMARK_MANAGER = ROOT / "scripts/bookmark-manager"
RUNCHAT = ROOT / "scripts/runchat"
RUNAI = ROOT / "scripts/runai"
STARTJUPYTERLAB = ROOT / "scripts/startjupyterlab"
BINDINGS = ROOT / ".config/qtile/amos_qtile/bindings.py"


def temporary_directory(test):
    tmp_root = ROOT / ".tmp"
    tmp_root.mkdir(parents=True, exist_ok=True)
    directory = tempfile.TemporaryDirectory(prefix="singleton-", dir=tmp_root)
    test.addCleanup(directory.cleanup)
    return pathlib.Path(directory.name)


class ChromeSingletonCleanupTest(unittest.TestCase):
    def setUp(self):
        self.base = temporary_directory(self)
        self.profile = self.base / "google-chrome-main"
        self.profile.mkdir()
        self.proc = self.base / "proc"
        self.proc.mkdir()
        self.runtime = self.base / "runtime"
        self.runtime.mkdir(mode=0o700)
        self.hostname = "test-host"

    def env(self, **extra):
        result = {
            key: value for key, value in os.environ.items()
            if not key.startswith(("ABUSH_", "XDG_RUNTIME_DIR"))
        }
        result.update({
            "XDG_RUNTIME_DIR": str(self.runtime),
            "ABUSH_TEST_HOSTNAME": self.hostname,
        })
        result.update(extra)
        return result

    def create_stale_singletons(self, profile=None, host=None, pid=6449,
                                socket_target="/tmp/nonexistent-chrome-socket/SingletonSocket"):
        target_profile = profile or self.profile
        lock_host = host or self.hostname
        (target_profile / "SingletonLock").symlink_to(f"{lock_host}-{pid}")
        (target_profile / "SingletonSocket").symlink_to(socket_target)
        (target_profile / "SingletonCookie").symlink_to("deadbeef12345678")

    def add_proc(self, pid, cmdline):
        entry = self.proc / str(pid)
        entry.mkdir()
        (entry / "cmdline").write_bytes(cmdline)

    def run_cleaner(self, *args, **extra_env):
        return subprocess.run(
            ["python3", "-B", "-S", str(CLEANER), *args],
            env=self.env(**extra_env),
            capture_output=True,
            text=True,
            timeout=5,
        )

    def test_cleans_stale_singletons_when_pid_is_reused_by_another_chrome_profile(self):
        self.create_stale_singletons(pid=6449)
        sentinel = self.profile / "Local State"
        sentinel.write_text('{"keep":true}')
        # Exact reboot collision: another Chrome profile reused the old PID.
        self.add_proc(
            6449,
            b"/opt/google/chrome/chrome\0--user-data-dir=/home/amos/.config/chrome-chat\0",
        )

        result = self.run_cleaner("--clean-stale-singleton", str(self.proc), str(self.profile))

        self.assertEqual(result.returncode, 1, result.stderr)
        for name in ("SingletonLock", "SingletonSocket", "SingletonCookie"):
            self.assertFalse(os.path.lexists(self.profile / name), f"{name} should be removed")
        self.assertEqual(sentinel.read_text(), '{"keep":true}')

    def test_preserves_singletons_when_same_profile_process_is_running(self):
        self.create_stale_singletons(pid=6449)
        self.add_proc(
            7001,
            b"/opt/google/chrome/chrome\0--user-data-dir=" + os.fsencode(self.profile) + b"\0",
        )

        result = self.run_cleaner("--clean-stale-singleton", str(self.proc), str(self.profile))

        self.assertEqual(result.returncode, 0, result.stderr)
        for name in ("SingletonLock", "SingletonSocket", "SingletonCookie"):
            self.assertTrue(os.path.lexists(self.profile / name), f"{name} must be kept")

    def test_preserves_singletons_via_symlink_profile_alias_and_trailing_slash(self):
        self.create_stale_singletons(pid=6449)
        alias = self.base / "profile-alias"
        alias.symlink_to(self.profile)
        self.add_proc(
            7002,
            b"/opt/google/chrome/chrome\0--user-data-dir=" + os.fsencode(self.profile) + b"\0",
        )

        result = self.run_cleaner("--clean-stale-singleton", str(self.proc), f"{alias}/")

        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertTrue(os.path.lexists(self.profile / "SingletonLock"))

    def test_preserves_singletons_when_singleton_socket_is_live(self):
        sock_path = self.base / "live.sock"
        listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self.addCleanup(listener.close)
        listener.bind(str(sock_path))
        listener.listen(1)
        self.create_stale_singletons(pid=6449, socket_target=str(sock_path))

        # Even with empty proc_root, live SingletonSocket must block cleanup.
        result = self.run_cleaner("--clean-stale-singleton", str(self.proc), str(self.profile))

        self.assertEqual(result.returncode, 0, result.stderr)
        for name in ("SingletonLock", "SingletonSocket", "SingletonCookie"):
            self.assertTrue(os.path.lexists(self.profile / name), f"{name} must be kept")

    def test_cleans_singletons_when_singleton_socket_refuses_connection(self):
        dead_sock = self.base / "dead.sock"
        listener = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        listener.bind(str(dead_sock))
        listener.close()
        self.create_stale_singletons(pid=6449, socket_target=str(dead_sock))

        result = self.run_cleaner("--clean-stale-singleton", str(self.proc), str(self.profile))

        self.assertEqual(result.returncode, 1, result.stderr)
        for name in ("SingletonLock", "SingletonSocket", "SingletonCookie"):
            self.assertFalse(os.path.lexists(self.profile / name))
        # Cleanup must never delete files outside the profile directory.
        self.assertTrue(dead_sock.exists())

    def test_preserves_foreign_host_singleton_lock(self):
        self.create_stale_singletons(host="other-host", pid=6449)

        result = self.run_cleaner("--clean-stale-singleton", str(self.proc), str(self.profile))

        self.assertEqual(result.returncode, 1, result.stderr)
        for name in ("SingletonLock", "SingletonSocket", "SingletonCookie"):
            self.assertTrue(os.path.lexists(self.profile / name))

    def test_never_deletes_regular_files_named_like_singletons(self):
        (self.profile / "SingletonLock").write_text("not-a-symlink")
        (self.profile / "SingletonSocket").symlink_to("/tmp/missing-sock")

        result = self.run_cleaner("--clean-stale-singleton", str(self.proc), str(self.profile))

        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertEqual((self.profile / "SingletonLock").read_text(), "not-a-symlink")
        self.assertTrue(os.path.lexists(self.profile / "SingletonSocket"))

    def test_proc_scan_failure_exits_2_without_deleting_singletons(self):
        self.create_stale_singletons(pid=6449)

        result = self.run_cleaner(
            "--clean-stale-singleton", str(self.base / "missing-proc"), str(self.profile),
        )

        self.assertEqual(result.returncode, 2)
        for name in ("SingletonLock", "SingletonSocket", "SingletonCookie"):
            self.assertTrue(os.path.lexists(self.profile / name))


class LauncherSingletonIntegrationTest(unittest.TestCase):
    def setUp(self):
        self.base = temporary_directory(self)
        self.home = self.base / "home"
        self.home.mkdir()
        self.proc = self.base / "proc"
        self.proc.mkdir()
        self.runtime = self.base / "runtime"
        self.runtime.mkdir(mode=0o700)
        self.root = self.base / "root"
        scripts = self.root / "scripts"
        scripts.mkdir(parents=True)
        (scripts / "chrome-profile-running.py").symlink_to(CLEANER)
        updater = scripts / "update-external-links-profile"
        updater.write_text("#!/usr/bin/env bash\nexit 0\n")
        updater.chmod(0o755)
        self.client = scripts / "ordinary-open-client.py"
        self.client.write_text(
            "import json, os, pathlib, sys\n"
            "if sys.argv[1:] == ['--focus-desktop']:\n"
            "    raise SystemExit(0)\n"
            "metadata = os.environ.get('ABUSH_ORDINARY_OPEN_LEASE_METADATA')\n"
            "request_id = os.environ.get('ABUSH_ORDINARY_OPEN_REQUEST_ID', 'test')\n"
            "if metadata:\n"
            "    pathlib.Path(metadata).write_text(json.dumps({\n"
            "        'request_id': request_id, 'deadline_ms': 1,\n"
            "        'lease_path': str(pathlib.Path(os.environ['XDG_RUNTIME_DIR']) /\n"
            "            'abush/ordinary-launch' / f'{request_id}.json')}))\n"
        )
        self.chrome_state = self.base / "chrome-state.json"
        self.fake_chrome = self.base / "fake-chrome"
        self.fake_chrome.write_text(
            "#!/usr/bin/env python3\n"
            "import json, os, pathlib, sys\n"
            "profile = pathlib.Path(os.environ['ABUSH_CHROME_PROFILE'])\n"
            "ppid = os.getppid()\n"
            "try:\n"
            "    parent_cmd = pathlib.Path(f'/proc/{ppid}/cmdline').read_bytes().decode('utf-8', 'replace')\n"
            "except OSError:\n"
            "    parent_cmd = ''\n"
            "state = {\n"
            "    'argv': sys.argv[1:],\n"
            "    'singletons': [name for name in ('SingletonLock', 'SingletonSocket', 'SingletonCookie')\n"
            "                   if os.path.lexists(profile / name)],\n"
            "    'parent_is_chromium_wrapper': 'scripts/chromium' in parent_cmd,\n"
            "}\n"
            "pathlib.Path(os.environ['TEST_CHROME_STATE']).write_text(json.dumps(state))\n"
        )
        self.fake_chrome.chmod(0o755)

    def env(self, profile, **extra):
        result = {
            key: value for key, value in os.environ.items()
            if not key.startswith("ABUSH_")
        }
        result.update({
            "HOME": str(self.home),
            "XDG_RUNTIME_DIR": str(self.runtime),
            "ABUSH_CHROME_PROFILE": str(profile),
            "ABUSH_CHROME_BIN": str(self.fake_chrome),
            "ABUSH_PROC_ROOT": str(self.proc),
            "ABUSH_SERVERCONFIG_ROOT": str(self.root),
            "ABUSH_TEST_HOSTNAME": "test-host",
            "TEST_CHROME_STATE": str(self.chrome_state),
        })
        result.update(extra)
        return result

    def test_chromium_cold_url_cleans_stale_singletons_and_execs_without_wrapper_parent(self):
        profile = self.base / "profile with spaces"
        profile.mkdir()
        (profile / "SingletonLock").symlink_to("test-host-6449")
        (profile / "SingletonSocket").symlink_to("/tmp/missing-chrome/SingletonSocket")
        (profile / "SingletonCookie").symlink_to("deadbeef")
        # Another Chrome profile holds PID 6449.
        other = self.proc / "6449"
        other.mkdir()
        (other / "cmdline").write_bytes(
            b"/opt/google/chrome/chrome\0--user-data-dir=/home/amos/.config/chrome-chat\0"
        )

        result = subprocess.run(
            [str(CHROMIUM), "https://example.test/from-kitty"],
            env=self.env(profile),
            capture_output=True,
            text=True,
            timeout=5,
        )

        self.assertEqual(result.returncode, 0, result.stderr)
        deadline = 50
        while deadline > 0 and not self.chrome_state.exists():
            import time
            time.sleep(0.02)
            deadline -= 1
        state = json.loads(self.chrome_state.read_text())
        self.assertEqual(state["singletons"], [])
        self.assertFalse(state["parent_is_chromium_wrapper"])

    def test_chromium_cold_no_arg_cleans_stale_singletons_before_launch(self):
        profile = self.base / "google-chrome-main"
        profile.mkdir()
        (profile / "SingletonLock").symlink_to("test-host-6449")
        (profile / "SingletonSocket").symlink_to("/tmp/missing-chrome/SingletonSocket")
        (profile / "SingletonCookie").symlink_to("deadbeef")

        result = subprocess.run(
            [str(CHROMIUM), "--current-group"],
            env=self.env(profile),
            capture_output=True,
            text=True,
            timeout=5,
        )

        self.assertEqual(result.returncode, 0, result.stderr)
        state = json.loads(self.chrome_state.read_text())
        self.assertEqual(state["singletons"], [])

    def test_bookmark_manager_cold_launch_cleans_stale_singletons(self):
        profile = self.base / "google-chrome-main"
        profile.mkdir()
        (profile / "SingletonLock").symlink_to("test-host-6449")
        (profile / "SingletonSocket").symlink_to("/tmp/missing-chrome/SingletonSocket")
        (profile / "SingletonCookie").symlink_to("deadbeef")
        fake_bin = self.base / "bin"
        fake_bin.mkdir()
        mode = fake_bin / "rofi-chrome-mode"
        mode.write_text("#!/usr/bin/env bash\nprintf 'aocepclkpgckjeikiphffdlileoaceec\\n'\n")
        mode.chmod(0o755)
        env = self.env(profile, PATH=f"{fake_bin}:{os.defpath}")

        result = subprocess.run(
            [str(BOOKMARK_MANAGER)],
            env=env,
            capture_output=True,
            text=True,
            timeout=5,
        )

        self.assertEqual(result.returncode, 0, result.stderr)
        state = json.loads(self.chrome_state.read_text())
        self.assertEqual(state["singletons"], [])

    def test_all_dedicated_profile_launchers_clean_stale_singletons(self):
        for path in (CHROMIUM, BOOKMARK_MANAGER, RUNCHAT, RUNAI, STARTJUPYTERLAB, BINDINGS):
            with self.subTest(path=str(path.relative_to(ROOT))):
                self.assertIn("--clean-stale-singleton", path.read_text())

    def test_chromium_profile_remote_check_detects_live_and_dead_sockets(self):
        remote_profile = ROOT / "scripts/chromium-profile-remote"
        tmp = temporary_directory(self)
        profile = tmp / "profile"
        sock_dir = tmp / "sock"
        profile.mkdir()
        sock_dir.mkdir()
        sock_path = sock_dir / "SingletonSocket"
        server = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        try:
            server.bind(str(sock_path))
            server.listen(1)
            (sock_dir / "SingletonCookie").symlink_to("cookie-123")
            (profile / "SingletonCookie").symlink_to("cookie-123")
            (profile / "SingletonSocket").symlink_to(str(sock_path))

            live = subprocess.run(
                [str(remote_profile), str(profile), "--check"],
                capture_output=True,
                timeout=5,
            )
            self.assertEqual(live.returncode, 0)
        finally:
            server.close()

        sock_path.unlink()
        dead = subprocess.run(
            [str(remote_profile), str(profile), "--check"],
            capture_output=True,
            timeout=5,
        )
        self.assertEqual(dead.returncode, 1)

    def test_runai_creates_missing_default_dir_before_writing_preferences(self):
        self.assertIn("path.parent.mkdir(parents=True, exist_ok=True)", RUNAI.read_text())

    def test_host_receive_response_is_bounded_and_validates_objects(self):
        spec = importlib.util.spec_from_file_location(
            "external_links_host_bounded", ROOT / "chromium/external-links/host.py"
        )
        host_mod = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(host_mod)

        class FloodSocket:
            def recv(self, timeout=1):
                return json.dumps({"method": "Runtime.consoleAPICalled"})

        with self.assertRaises(TimeoutError):
            host_mod.receive_response(FloodSocket(), 1, limit=3)

        class BadJsonSocket:
            def recv(self, timeout=1):
                return json.dumps(["not", "a", "dict"])

        with self.assertRaises(ValueError):
            host_mod.receive_response(BadJsonSocket(), 1, limit=3)


if __name__ == "__main__":
    unittest.main()
