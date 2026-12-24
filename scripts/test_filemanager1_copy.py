import importlib.machinery
import importlib.util
import pathlib
import tempfile
import unittest


ROOT = pathlib.Path(__file__).resolve().parents[1]
SCRIPT = ROOT / "scripts" / "filemanager1-copy"


def load_module():
    loader = importlib.machinery.SourceFileLoader("filemanager1_copy", str(SCRIPT))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    module = importlib.util.module_from_spec(spec)
    loader.exec_module(module)
    return module


class FileManager1CopyTest(unittest.TestCase):
    def setUp(self):
        self.mod = load_module()

    def test_uris_to_paths_decodes_spaces_unicode_and_localhost(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = pathlib.Path(tmp)
            spaced = base / "Telegram Desktop" / "中文 报告 (2).pdf"
            spaced.parent.mkdir(parents=True)
            spaced.write_text("ok", encoding="utf-8")
            literal_pct = base / "100%_report.txt"
            literal_pct.write_text("ok", encoding="utf-8")

            uris = [
                spaced.as_uri(),
                f"file://localhost{spaced.as_posix().replace(' ', '%20')}",
                f"file://{literal_pct}",
                f"file://{base / 'missing.pdf'}",
                "https://example.com/not-local.pdf",
                str(spaced),
            ]
            paths = self.mod.uris_to_paths(uris)
            self.assertEqual(paths, [str(spaced), str(literal_pct)])

    def test_uri_to_path_rejects_embedded_newlines(self):
        self.assertIsNone(
            self.mod.uri_to_path("file:///tmp/bad%0Aname.txt", exists=lambda _p: True)
        )

    def test_handle_uris_invokes_copyq_and_notify_send(self):
        calls = []

        def fake_run(argv, **kwargs):
            calls.append((argv, kwargs))

        with tempfile.TemporaryDirectory() as tmp:
            f1 = pathlib.Path(tmp) / "a.tar.gz"
            f2 = pathlib.Path(tmp) / "b.png"
            f1.write_text("1", encoding="utf-8")
            f2.write_text("2", encoding="utf-8")

            result = self.mod.handle_uris(
                [f1.as_uri(), f2.as_uri()],
                run=fake_run,
                env={"LANG": "C", "PATH": "/usr/bin"},
            )

        self.assertEqual(result, [str(f1), str(f2)])
        self.assertEqual(len(calls), 2)
        self.assertEqual(calls[0][0], ["copyq", "copyUriList", f"{f1}\n{f2}"])
        self.assertEqual(calls[0][1]["env"]["LANG"], "en_US.UTF-8")
        self.assertIn("/scripts", calls[0][1]["env"]["PATH"])
        self.assertEqual(
            calls[1][0],
            ["notify-send", "-a", "FileManager1", "Copied 2 file paths", f"{f1}\n{f2}"],
        )

    def test_dbus_service_file_and_restore_entry(self):
        svc = (ROOT / "portal-app-chooser/org.freedesktop.FileManager1.service").read_text(
            encoding="utf-8"
        )
        self.assertIn("Name=org.freedesktop.FileManager1", svc)
        self.assertIn("Exec=/home/amos/scripts/filemanager1-copy", svc)
        restore = (ROOT / "restore.sh").read_text(encoding="utf-8")
        self.assertIn("portal-app-chooser/org.freedesktop.FileManager1.service", restore)


if __name__ == "__main__":
    unittest.main()
