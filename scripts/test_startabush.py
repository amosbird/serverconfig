#!/usr/bin/env python3

import os
import pathlib
import shutil
import subprocess
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "scripts/startabush"


class StartAbushTest(unittest.TestCase):
    def setUp(self):
        self.temporary = ROOT / ".tmp" / f"startabush-{os.getpid()}-{id(self):x}"
        home = self.temporary / "home"
        (home / "scripts").mkdir(parents=True)
        (home / "git/abush/target/release").mkdir(parents=True)
        self.marker = self.temporary / "relay-args"
        self.abush_args = self.temporary / "abush-args"
        self.abush_environment = self.temporary / "abush-environment"
        self.abush_rust_log = self.temporary / "abush-rust-log"
        self.abush_selected = self.temporary / "abush-selected"
        self._script(home / "scripts/abush-browser-local.py", f'''case "${{1:-}}" in
--wait-ready)
    for _ in 1 2 3 4 5 6 7 8 9 10; do
        [[ -f {self.marker} ]] && exit 0
        sleep 0.01
    done
    exit 1
    ;;
esac
printf started > {self.marker}
''')
        self.release_bin = home / "git/abush/target/release/abush"
        self.release_dist_bin = home / "git/abush/target/release-dist/abush"
        self._install_abush_stub(self.release_bin, "release")
        self.bin = self.temporary / "bin"
        self.bin.mkdir()
        self._script(self.bin / "pass", "printf ''\n")
        self.home = home

    def tearDown(self):
        shutil.rmtree(self.temporary)

    @staticmethod
    def _script(path, body):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("#!/usr/bin/env bash\n" + body)
        path.chmod(0o755)

    def _install_abush_stub(self, path, label, version=None):
        version_branch = ""
        if version is not None:
            version_branch = (
                'if [[ "${1:-}" == "--version" && $# -eq 1 ]]; then\n'
                f"    printf '%s\\n' {version!r}\n"
                "    exit 0\n"
                "fi\n"
            )
        else:
            version_branch = (
                'if [[ "${1:-}" == "--version" && $# -eq 1 ]]; then\n'
                "    printf 'unknown command: --version\\n' >&2\n"
                "    exit 2\n"
                "fi\n"
            )
        self._script(
            path,
            version_branch
            + f"printf '%s\\n' {label} > {self.abush_selected}\n"
            + f"printf '%s\\n' \"$@\" > {self.abush_args}\n"
            + f"printf '%s\\n' \"$ABUSH_LOG\" > {self.abush_environment}\n"
            + f"printf '%s\\n' \"$RUST_LOG\" > {self.abush_rust_log}\n",
        )

    def run_startabush(self, *args, check=True, environment=None):
        return subprocess.run(
            [str(SCRIPT), *args], check=check,
            env={**os.environ, "HOME": str(self.home),
                 "PATH": f"{self.bin}:{os.environ['PATH']}", **(environment or {})},
            stdout=subprocess.DEVNULL, stderr=subprocess.PIPE,
            timeout=5,
        )

    def test_local_is_detected_after_other_flags(self):
        self.run_startabush("--other", "--local")
        self.assertEqual(self.marker.read_text(), "started")
        self.assertEqual(self.abush_args.read_text().splitlines(), ["--other", "--local"])
        self.assertEqual(self.abush_environment.read_text().strip(), "/tmp/abush.log")

    def test_explicit_log_is_exported_before_publisher_readiness(self):
        log = self.temporary / "browser.log"
        self.run_startabush("--local", environment={"ABUSH_LOG": str(log)})
        self.assertEqual(self.abush_environment.read_text().strip(), str(log))

    def test_browser_tool_does_not_configure_a_chrome_launcher(self):
        script = SCRIPT.read_text()
        self.assertNotIn("ABUSH_BROWSER_LAUNCHER", script)
        self.assertNotIn("abush-browser-chrome-bootstrap", script)

    def test_publisher_readiness_failure_blocks_abush(self):
        self._script(self.home / "scripts/abush-browser-local.py", '''case "${1:-}" in
--wait-ready) exit 1 ;;
esac
exit 1
''')
        result = self.run_startabush("--local", check=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse(self.abush_args.exists())
        self.assertIn(b"local browser transport failed", result.stderr)

    def test_local_option_value_is_not_mistaken_for_flag(self):
        self.run_startabush("--remote-web-port", "--local")
        self.assertFalse(self.marker.exists())

    def test_subcommand_arguments_are_not_tui_flags(self):
        self.run_startabush("ask", "--local")
        self.assertFalse(self.marker.exists())

    def test_prefers_release_when_newer_than_release_dist(self):
        self._install_abush_stub(self.release_dist_bin, "release-dist")
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

    def test_prefers_release_dist_when_newer_than_release(self):
        self._install_abush_stub(self.release_dist_bin, "release-dist")
        os.utime(self.release_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_dist_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release-dist")

    def test_prefers_release_dist_when_same_mtime_as_release(self):
        self._install_abush_stub(self.release_dist_bin, "release-dist")
        os.utime(self.release_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release-dist")

    def test_uses_release_dist_when_release_missing(self):
        self.release_bin.unlink()
        self._install_abush_stub(self.release_dist_bin, "release-dist")
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release-dist")

    def test_uses_release_when_release_dist_missing(self):
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

    def test_fails_before_starting_relay_when_no_binary_exists(self):
        self.release_bin.unlink()
        result = self.run_startabush("--local", check=False)
        self.assertNotEqual(result.returncode, 0)
        self.assertFalse(self.marker.exists())
        self.assertIn(b"no executable abush binary found", result.stderr)

    def test_prefers_release_dist_when_same_clean_commit_even_if_release_mtime_is_newer(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (2c59fe2e, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.3.1 (2c59fe2e, release-dist/O3, proto 33)",
        )
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release-dist")

    def test_prefers_release_when_different_commit_and_newer_mtime(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (deadbeef, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.3.1 (2c59fe2e, release-dist/O3, proto 33)",
        )
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

    def test_prefers_release_when_dirty_and_newer_than_clean_release_dist(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (2c59fe2e-dirty, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.3.1 (2c59fe2e, release-dist/O3, proto 33)",
        )
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

    def test_prefers_release_dist_when_clean_and_newer_than_dirty_release(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (2c59fe2e-dirty, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.3.1 (2c59fe2e, release-dist/O3, proto 33)",
        )
        os.utime(self.release_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_dist_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release-dist")

    def test_prefers_higher_semver_numerically_regardless_of_mtime(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.10.0 (2c59fe2e, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.9.9 (deadbeef, release-dist/O3, proto 33)",
        )
        os.utime(self.release_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_dist_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.9.9 (deadbeef, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.10.0 (2c59fe2e, release-dist/O3, proto 33)",
        )
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release-dist")

    def test_unknown_commit_falls_back_to_mtime(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (unknown, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.3.1 (unknown, release-dist/O3, proto 33)",
        )
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

    def test_falls_back_to_mtime_when_one_binary_predates_version_flag(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (2c59fe2e, release/O0, proto 33)",
        )
        self._install_abush_stub(self.release_dist_bin, "release-dist", version=None)
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

    def test_both_dirty_on_same_commit_uses_mtime(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (2c59fe2e-dirty, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.3.1 (2c59fe2e-dirty, release-dist/O3, proto 33)",
        )
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release")

        os.utime(self.release_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_dist_bin, (1_700_000_010, 1_700_000_010))
        self.run_startabush()
        self.assertEqual(self.abush_selected.read_text().strip(), "release-dist")

    def test_version_flag_forwards_to_selected_binary_without_relay(self):
        self._install_abush_stub(
            self.release_bin,
            "release",
            version="abush 0.3.1 (2c59fe2e, release/O0, proto 33)",
        )
        self._install_abush_stub(
            self.release_dist_bin,
            "release-dist",
            version="abush 0.3.1 (2c59fe2e, release-dist/O3, proto 33)",
        )
        os.utime(self.release_dist_bin, (1_700_000_000, 1_700_000_000))
        os.utime(self.release_bin, (1_700_000_010, 1_700_000_010))
        result = subprocess.run(
            [str(SCRIPT), "--version"],
            check=True,
            env={
                **os.environ,
                "HOME": str(self.home),
                "PATH": f"{self.bin}:{os.environ['PATH']}",
            },
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=5,
        )
        self.assertFalse(self.marker.exists())
        self.assertEqual(
            result.stdout.decode().strip(),
            "abush 0.3.1 (2c59fe2e, release-dist/O3, proto 33)",
        )

    def test_default_rust_log_includes_abush_client_and_tui(self):
        env = {k: v for k, v in os.environ.items() if k != "RUST_LOG"}
        env["HOME"] = str(self.home)
        env["PATH"] = f"{self.bin}:{os.environ['PATH']}"
        subprocess.run(
            [str(SCRIPT)],
            check=True,
            env=env,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.PIPE,
            timeout=5,
        )
        rust_log = self.abush_rust_log.read_text().strip().split(",")
        self.assertIn("abush=info", rust_log)
        self.assertIn("abush_tui=info", rust_log)


if __name__ == "__main__":
    unittest.main()
