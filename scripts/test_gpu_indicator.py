#!/usr/bin/env python3

import importlib.machinery
import importlib.util
import pathlib
import sys
import tempfile
import unittest
from unittest import mock

ROOT = pathlib.Path(__file__).parents[1]
sys.path.insert(0, str(ROOT / "scripts"))

INDICATOR = ROOT / "scripts/gpu-indicator"
loader = importlib.machinery.SourceFileLoader("gpu_indicator", str(INDICATOR))
spec = importlib.util.spec_from_loader(loader.name, loader)
module = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = module
loader.exec_module(module)

import trayorder  # noqa: E402


class GpuIndicatorTest(unittest.TestCase):
    def test_layout_visual_colors_and_labels(self):
        self.assertEqual(module.layout_visual("nvidia", False), (module.NVIDIA_COLOR, "NV"))
        self.assertEqual(module.layout_visual("intel", False), (module.INTEL_COLOR, "INT"))
        self.assertEqual(module.layout_visual("intel", True), (module.FAULT_COLOR, "ERR"))
        self.assertEqual(module.layout_visual("nvidia", True), (module.FAULT_COLOR, "ERR"))
        self.assertEqual(module.layout_visual("unknown", False), (module.UNKNOWN_COLOR, "--"))

    def test_read_dgpu_pm_reads_sysfs_without_waking(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            nv = root / "0000:01:00.0"
            (nv / "power").mkdir(parents=True, exist_ok=True)
            (nv / "vendor").write_text("0x10de\n", encoding="utf-8")
            (nv / "class").write_text("0x030000\n", encoding="utf-8")
            (nv / "power" / "runtime_status").write_text("suspended\n", encoding="utf-8")
            (nv / "power" / "control").write_text("auto\n", encoding="utf-8")
            self.assertEqual(module.read_dgpu_pm(pci_root=root), ("suspended", "auto"))

    def test_format_tooltip_covers_intel_nvidia_and_fault(self):
        dctl = module._load_sibling("displayctl")
        ok = dctl.NvidiaHealth(status="ok")
        fault = dctl.NvidiaHealth(status="faulted", reason="Xid 79: GPU has fallen off the bus")

        tip_intel = module.format_tooltip("intel", "suspended", "auto", ok)
        self.assertIn("Intel Primary (Reverse PRIME)", tip_intel)
        self.assertIn("suspended (D3cold)", tip_intel)
        self.assertIn("Super+Delete  switch to NVIDIA Primary", tip_intel)

        tip_nvidia = module.format_tooltip("nvidia", "active", "auto", ok)
        self.assertIn("NVIDIA Primary", tip_nvidia)
        self.assertIn("Super+Delete  switch to Intel Primary", tip_nvidia)

        tip_fault = module.format_tooltip("intel", "suspended", "auto", fault)
        self.assertIn("FAULTED (Xid 79", tip_fault)

    def test_status_icon_renders_valid_pixbuf_for_all_states(self):
        ind = object.__new__(module.GpuIndicator)
        for layout, rstat, faulted in [
            ("intel", "suspended", False),
            ("intel", "active", False),
            ("nvidia", "active", False),
            ("intel", "suspended", True),
            ("unknown", None, False),
        ]:
            pixbuf = ind.status_icon(layout, rstat, faulted, 96)
            self.assertEqual(pixbuf.get_width(), 96)
            self.assertEqual(pixbuf.get_height(), 96)

    def test_service_startup_restore_and_trayorder_contracts(self):
        self.assertIn("gpu-indicator", trayorder.ORDER)
        self.assertEqual(trayorder.SLOTS["gpu-indicator"], 1)

        startup = (ROOT / "scripts/startup").read_text(encoding="utf-8")
        self.assertIn(
            'run "gpu-indicator" systemctl --user start gpu-indicator.service',
            startup,
        )

        unit = (ROOT / "systemd/gpu-indicator.service").read_text(encoding="utf-8")
        self.assertIn("ExecStart=/home/amos/scripts/gpu-indicator", unit)
        self.assertIn("GDK_SCALE=2", unit)
        self.assertIn("Restart=always", unit)

        restore = (ROOT / "restore.sh").read_text(encoding="utf-8")
        self.assertIn('install -Dm644 "$DIR/systemd/gpu-indicator.service"', restore)


if __name__ == "__main__":
    unittest.main()
