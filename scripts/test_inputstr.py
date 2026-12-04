#!/usr/bin/env python3

import os
import subprocess
import tempfile
import time
import unittest
from pathlib import Path


SCRIPT = Path(__file__).with_name("inputstr")


class InputstrTest(unittest.TestCase):
    def test_forwards_unicode_without_blocking(self):
        with tempfile.TemporaryDirectory() as directory:
            directory = Path(directory)
            output = directory / "input"
            copyq = directory / "copyq"
            copyq.write_text(
                "#!/usr/bin/env bash\n"
                'printf "%s" "${@: -1}" >"$INPUTSTR_TEST_OUTPUT"\n'
                "sleep 1\n"
            )
            copyq.chmod(0o755)
            value = "中文 🐦\nline\t\\"
            env = os.environ | {
                "PATH": f"{directory}:{os.environ['PATH']}",
                "INPUTSTR_TEST_OUTPUT": str(output),
                "XDG_RUNTIME_DIR": directory,
            }

            started = time.monotonic()
            subprocess.run([SCRIPT, value], env=env, check=True)
            elapsed = time.monotonic() - started

            self.assertLess(elapsed, 0.5)
            actual = None
            for _ in range(50):
                if output.exists():
                    actual = output.read_text()
                    if actual == value:
                        break
                time.sleep(0.02)
            self.assertEqual(actual, value)

    def test_qtile_defers_direct_input_until_hyper_release(self):
        qtile_pkg = SCRIPT.parent.parent / ".config" / "qtile" / "amos_qtile"
        bindings_source = (qtile_pkg / "bindings.py").read_text()
        patches_source = (qtile_pkg / "patches.py").read_text()
        self.assertIn("def defer_inputstr", bindings_source)
        self.assertIn('Key([super_r], "0", defer_inputstr("0", "0.0.0.0"))', bindings_source)
        self.assertIn('Key([super_r], "1", defer_inputstr("1", "127.0.0.1"))', bindings_source)
        self.assertIn('Key([super_r], "4", defer_inputstr("4", "amosbird@gmail.com"))', bindings_source)
        self.assertIn('defer_inputstr("k", "$(pass show scripts/otp | bash)", shell=True)', bindings_source)
        self.assertIn("xcffib.xproto.KeyReleaseEvent", patches_source)
        self.assertIn("xcffib.xproto.EventMask.KeyRelease", bindings_source)
        self.assertIn("QueryKeymap().reply().keys", bindings_source)
        self.assertIn("flush_pending_inputstr", bindings_source)
        self.assertIn("xcbq.keysyms[key]", bindings_source)
        self.assertIn('xcbq.keysyms["super_r"]', bindings_source)
        self.assertNotIn('xkeysyms.keysyms["Super_R"]', bindings_source)
        self.assertIn('state["pending_inputstr"] = (trigger_keycodes, command, shell)', bindings_source)
        self.assertIn('_, command, shell = state["pending_inputstr"]', bindings_source)
        self.assertIn('state["pending_inputstr"] = None', bindings_source)
        self.assertNotIn("for command, shell in pending", bindings_source)

    def test_copyq_worker_uses_existing_fill_text_transaction(self):
        source = SCRIPT.read_text()
        self.assertIn('copyq fillText -- "$@"', source)
        self.assertNotIn("queryKeyboardModifiers", source)
        self.assertNotIn("copy(oldClipboard)", source)


if __name__ == "__main__":
    unittest.main()
