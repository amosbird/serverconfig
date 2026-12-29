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
