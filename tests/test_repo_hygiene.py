#!/usr/bin/env python3
"""Offline repository hygiene checks for restore.sh and shared config invariants."""

import os
import pathlib
import re
import subprocess
import unittest


ROOT = pathlib.Path(__file__).resolve().parents[1]
RESTORE = ROOT / "restore.sh"
GITIGNORE = ROOT / ".gitignore"

# Build outputs created during restore.sh rather than tracked in git.
GENERATED_RESTORE_PATHS = frozenset({
    "chromium/external-links/package/external-extension.json",
})


class RepoHygieneTest(unittest.TestCase):
    def test_restore_bash_syntax(self):
        result = subprocess.run(
            ["bash", "-n", str(RESTORE)],
            capture_output=True,
            text=True,
            check=False,
        )
        self.assertEqual(result.returncode, 0, result.stderr)

    def test_restore_configs_array_entries_exist(self):
        text = RESTORE.read_text(encoding="utf-8")
        match = re.search(r"configs=\((.*?)\)", text, re.DOTALL)
        self.assertIsNotNone(match, "configs=(...) array not found in restore.sh")
        entries = match.group(1).split()
        self.assertTrue(entries)
        missing = [item for item in entries if not (ROOT / item).exists()]
        self.assertEqual(missing, [], f"dangling entries in restore.sh configs=(): {missing}")

    def test_restore_source_paths_exist(self):
        text = RESTORE.read_text(encoding="utf-8")
        refs = re.findall(r'"\$DIR"/([^\s"\\]+)|"\$DIR/([^\s"\\]+)"', text)
        missing = []
        for left, right in refs:
            rel = (left or right).rstrip("/")
            if not rel or any(ch in rel for ch in ("$", "*", "{", "}")):
                continue
            if rel in GENERATED_RESTORE_PATHS:
                continue
            if not (ROOT / rel).exists():
                missing.append(rel)
        self.assertEqual(
            sorted(set(missing)),
            [],
            f"missing source paths referenced by restore.sh: {sorted(set(missing))}",
        )

    def test_gitignore_covers_local_runtime_and_agent_artifacts(self):
        lines = {line.strip() for line in GITIGNORE.read_text(encoding="utf-8").splitlines()}
        for required in (
            "/.config/kache/.config.toml.lock",
            "/.ruff_cache/",
            "/.tmp/",
            "/.worktrees/",
        ):
            self.assertIn(required, lines)

    def test_restore_bootstraps_fresh_machine_prerequisites(self):
        text = RESTORE.read_text(encoding="utf-8")
        self.assertIn("ensure_rt_tables", text)
        for table in ("19 wired_underlay", "230 ioa_src", "400 ioa", "500 underlay"):
            self.assertIn(table, text)
        for china_conf in (
            "accelerated-domains.china.smartdns.conf",
            "apple.china.smartdns.conf",
            "bogus-nxdomain.china.smartdns.conf",
        ):
            self.assertIn(china_conf, text)
        self.assertIn("select_nvidia_rtd3_conf", text)

    def test_setup_vinput_handles_missing_deps_and_provisions_model_under_set_e(self):
        text = RESTORE.read_text(encoding="utf-8")
        start = text.index("setup_vinput() {")
        end = text.index("\n}\n", start) + 3
        func_body = text[start:end]

        import shutil
        import sys
        import tempfile

        bash_bin = shutil.which("bash")
        self.assertIsNotNone(bash_bin)

        # 1. Missing vinput or jq must return 0 cleanly under `set -e` (never abort restore.sh)
        #    and runs cleanly even on test hosts where jq is not installed.
        with tempfile.TemporaryDirectory() as tmp:
            res = subprocess.run(
                [bash_bin, "-ec", f"{func_body}\nsetup_vinput\n"],
                env={"PATH": tmp, "HOME": tmp},
                capture_output=True,
                text=True,
            )
            self.assertEqual(res.returncode, 0, msg=res.stderr)
            self.assertIn("skipping", res.stderr)

            # Also when vinput exists but jq is missing.
            stub_vinput = pathlib.Path(tmp) / "vinput"
            stub_vinput.write_text("#!/usr/bin/env bash\nexit 0\n", encoding="utf-8")
            stub_vinput.chmod(0o755)
            res2 = subprocess.run(
                [bash_bin, "-ec", f"{func_body}\nsetup_vinput\n"],
                env={"PATH": tmp, "HOME": tmp},
                capture_output=True,
                text=True,
            )
            self.assertEqual(res2.returncode, 0, msg=res2.stderr)
            self.assertIn("skipping", res2.stderr)

        # 2. When vinput + jq exist and model/daemon are missing, setup_vinput provisions them.
        with tempfile.TemporaryDirectory() as tmp:
            bin_dir = pathlib.Path(tmp) / "bin"
            bin_dir.mkdir()
            log_file = pathlib.Path(tmp) / "calls.log"
            cfg_dir = pathlib.Path(tmp) / ".config" / "vinput"
            cfg_dir.mkdir(parents=True)
            (cfg_dir / "config.json").write_text("{}", encoding="utf-8")

            jq_bin = shutil.which("jq")
            if jq_bin is not None:
                (bin_dir / "jq").symlink_to(jq_bin)
            else:
                jq_stub = bin_dir / "jq"
                jq_stub.write_text(
                    f"#!{sys.executable}\n"
                    "import json, sys\n"
                    "data = json.load(sys.stdin)\n"
                    "sys.exit(0 if data else 1)\n",
                    encoding="utf-8",
                )
                jq_stub.chmod(0o755)

            vinput_stub = bin_dir / "vinput"
            vinput_stub.write_text(
                "#!/usr/bin/env bash\n"
                f'printf "vinput %s\\n" "$*" >> "{log_file}"\n'
                'if [[ "$*" == "-j model list" ]]; then echo "[]"; exit 0; fi\n'
                'if [[ "$*" == "-j provider list" ]]; then echo "[]"; exit 0; fi\n'
                "exit 0\n",
                encoding="utf-8",
            )
            vinput_stub.chmod(0o755)

            systemctl_stub = bin_dir / "systemctl"
            systemctl_stub.write_text(
                "#!/usr/bin/env bash\n"
                f'printf "systemctl %s\\n" "$*" >> "{log_file}"\n'
                'if [[ "$*" == *"is-enabled"* || "$*" == *"is-active"* ]]; then exit 1; fi\n'
                "exit 0\n",
                encoding="utf-8",
            )
            systemctl_stub.chmod(0o755)

            res = subprocess.run(
                [bash_bin, "-ec", f"{func_body}\nsetup_vinput\n"],
                env={"PATH": f"{bin_dir}:/usr/bin:/bin", "HOME": tmp},
                capture_output=True,
                text=True,
            )
            self.assertEqual(res.returncode, 0, msg=res.stderr)
            calls = log_file.read_text(encoding="utf-8").splitlines()
            self.assertIn("vinput model add onnx-xasr-zh-en-960ms-punct-stream", calls)
            self.assertIn("vinput model use onnx-xasr-zh-en-960ms-punct-stream", calls)
            self.assertIn("vinput provider use sherpa-onnx", calls)
            self.assertIn("systemctl --user enable --now vinput-daemon.service", calls)

    def test_no_broken_tracked_symlinks(self):
        result = subprocess.run(
            ["git", "-C", str(ROOT), "ls-files", "-z"],
            capture_output=True,
            check=True,
        )
        broken = []
        for raw in result.stdout.split(b"\x00"):
            if not raw:
                continue
            rel = os.fsdecode(raw)
            path = ROOT / rel
            if path.is_symlink() and not path.exists():
                broken.append(f"{rel} -> {os.readlink(path)}")
        self.assertEqual(broken, [], f"broken tracked symlinks: {broken}")


if __name__ == "__main__":
    unittest.main()
