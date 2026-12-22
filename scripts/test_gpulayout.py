#!/usr/bin/env python3

import importlib.machinery
import importlib.util
import pathlib
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

ROOT = pathlib.Path(__file__).parents[1]
GPULAYOUT = ROOT / "scripts/gpulayout"

loader = importlib.machinery.SourceFileLoader("gpulayout", str(GPULAYOUT))
spec = importlib.util.spec_from_loader(loader.name, loader)
module = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = module
loader.exec_module(module)

PROVIDERS_INTEL_PRIMARY = """\
Providers: number : 2
Provider 0: id: 0x42 cap: 0xf, Source Output, Sink Output, Source Offload, Sink Offload crtcs: 3 outputs: 1 associated providers: 1 name:modesetting
Provider 1: id: 0x253 cap: 0x2, Sink Output crtcs: 4 outputs: 3 associated providers: 1 name:NVIDIA-G0
"""

PROVIDERS_NVIDIA_PRIMARY = """\
Providers: number : 2
Provider 0: id: 0x1b7 cap: 0x1, Source Output crtcs: 4 outputs: 3 associated providers: 1 name:NVIDIA-0
Provider 1: id: 0x42 cap: 0xf, Source Output, Sink Output, Source Offload, Sink Offload crtcs: 3 outputs: 1 associated providers: 1 name:modesetting
"""

SAMPLE_EDID_256 = (
    "\t\t00ffffffffffff00410c49091a050000\n"
    "\t\t241f0104c53c22783a67a5a5554da227\n"
    "\t\t0e5054bfef00d1c0b300950081808140\n"
    "\t\t81c0010101014dd000a0f0703e803020\n"
    "\t\t350055502100001a000000fd00174b1e\n"
    "\t\t8c3c000a202020202020000000fc0050\n"
    "\t\t484c2032373842310a202020000000ff\n"
    "\t\t00554b38323133363030313330360134\n"
)

XRANDR_EXT_WITH_EDID_PROPS = (
    "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
    "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
    "\tEDID: \n"
    + SAMPLE_EDID_256
    + "\tnon-desktop: 0 \n"
    "   3840x2160     60.00*+\n"
    "DP-1-0 connected (normal)\n"
    "\tEDID: \n"
    + SAMPLE_EDID_256
    + "\tnon-desktop: 0 \n"
    "   3840x2160     60.00 +\n"
)

XRANDR_ONLY_INTERNAL = """\
Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384
eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm
   3840x2160     60.00*+
DP-1-0 disconnected (normal)
"""


def _make_drm_with_vendors(base: pathlib.Path, *, nv_dp_status: str = "disconnected") -> pathlib.Path:
    (base / "card0" / "device").mkdir(parents=True, exist_ok=True)
    (base / "card0" / "device" / "vendor").write_text("0x10de\n", encoding="utf-8")
    (base / "card0-DP-1").mkdir(parents=True, exist_ok=True)
    (base / "card0-DP-1" / "status").write_text(nv_dp_status + "\n", encoding="utf-8")

    (base / "card1" / "device").mkdir(parents=True, exist_ok=True)
    (base / "card1" / "device" / "vendor").write_text("0x8086\n", encoding="utf-8")
    (base / "card1-eDP-1").mkdir(parents=True, exist_ok=True)
    (base / "card1-eDP-1" / "status").write_text("connected\n", encoding="utf-8")
    return base


def _make_pci_tree(base: pathlib.Path) -> pathlib.Path:
    nv = base / "0000:01:00.0"
    (nv / "power").mkdir(parents=True, exist_ok=True)
    (nv / "vendor").write_text("0x10de\n", encoding="utf-8")
    (nv / "class").write_text("0x030000\n", encoding="utf-8")
    (nv / "power" / "control").write_text("auto\n", encoding="utf-8")
    (nv / "power" / "runtime_status").write_text("active\n", encoding="utf-8")
    return base


def _make_xorg_conf_dir(base: pathlib.Path, *, dual: bool = True) -> pathlib.Path:
    base.mkdir(parents=True, exist_ok=True)
    if dual:
        (base / "10-nvidia-prime.conf").write_text(
            (ROOT / "xorg/10-nvidia-prime.conf").read_text(encoding="utf-8"),
            encoding="utf-8",
        )
    else:
        (base / "10-nvidia-prime.conf").write_text(
            'Section "ServerLayout"\n    Identifier "layout"\n    Screen 0 "intel"\nEndSection\n',
            encoding="utf-8",
        )
    return base


class GpuLayoutTest(unittest.TestCase):
    def setUp(self) -> None:
        self._pci_tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._pci_tmp.cleanup)
        self.pci_root = _make_pci_tree(pathlib.Path(self._pci_tmp.name))
        self.xorg_dual = _make_xorg_conf_dir(pathlib.Path(self._pci_tmp.name) / "xorg_dual", dual=True)
        self.xorg_legacy = _make_xorg_conf_dir(pathlib.Path(self._pci_tmp.name) / "xorg_legacy", dual=False)

        real_find = module.displayctl.find_nvidia_gpu_pci_devices
        live_pci = pathlib.Path("/sys/bus/pci/devices")

        def guarded_find(pci_root: pathlib.Path = live_pci):
            if pci_root == live_pci:
                raise AssertionError("offline test touched live /sys/bus/pci/devices")
            return real_find(pci_root)

        patcher = mock.patch.object(
            module.displayctl, "find_nvidia_gpu_pci_devices", side_effect=guarded_find
        )
        patcher.start()
        self.addCleanup(patcher.stop)

    def test_detect_layout_from_providers(self):
        self.assertEqual(module.detect_layout_from_providers(PROVIDERS_INTEL_PRIMARY), "intel")
        self.assertEqual(module.detect_layout_from_providers(PROVIDERS_NVIDIA_PRIMARY), "nvidia")
        self.assertEqual(module.detect_layout_from_providers(""), "unknown")

    def test_select_start_layout_cold_boot_and_pending_switch(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_dir = root / "state"
            drm_connected = _make_drm_with_vendors(root / "drm_conn", nv_dp_status="connected")
            drm_unplugged = _make_drm_with_vendors(root / "drm_disc", nv_dp_status="disconnected")

            healthy_runner = lambda argv, **kw: subprocess.CompletedProcess(argv, 1, "", "")
            xid79_runner = lambda argv, **kw: subprocess.CompletedProcess(
                argv,
                0,
                "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, GPU has fallen off the bus.\n",
                "",
            )

            # Cold boot with external connected -> nvidia.
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_connected,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    runner=healthy_runner,
                ),
                "nvidia",
            )
            # Cold boot with no external -> intel.
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_unplugged,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    runner=healthy_runner,
                ),
                "intel",
            )
            # Legacy on-disk config defining only "layout" -> returns "" so X uses default layout.
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_connected,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_legacy,
                    state_dir=state_dir,
                    runner=healthy_runner,
                ),
                "",
            )
            # Cold boot with faulted GPU -> always intel even if external connected.
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_connected,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    runner=xid79_runner,
                ),
                "intel",
            )

            # Pending manual switch to intel overrides connected external once, then clears.
            module._write_next_layout("intel", state_dir=state_dir, now=1000.0)
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_connected,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    now=1005.0,
                    runner=healthy_runner,
                ),
                "intel",
            )
            self.assertFalse(module.next_layout_path(state_dir).exists())

            # Verified pending switch to nvidia honored even when nvidia-drm sysfs is stale.
            module._write_next_layout("nvidia", state_dir=state_dir, now=2000.0, verified=True)
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_unplugged,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    now=2002.0,
                    runner=healthy_runner,
                ),
                "nvidia",
            )

            # Unverified & unforced pending switch to nvidia falls back to intel when unplugged.
            module._write_next_layout("nvidia", state_dir=state_dir, now=2500.0, verified=False)
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_unplugged,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    now=2502.0,
                    runner=healthy_runner,
                ),
                "intel",
            )

            # Expired pending switch (>20s) is ignored and falls back to cold-boot detection.
            module._write_next_layout("nvidia", state_dir=state_dir, now=3000.0, verified=True)
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_unplugged,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    now=3030.0,
                    runner=healthy_runner,
                ),
                "intel",
            )

    def test_select_start_layout_syncs_rtd3_hold_before_xorg_launch(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_dir = root / "state"
            drm_connected = _make_drm_with_vendors(root / "drm_conn", nv_dp_status="connected")
            drm_unplugged = _make_drm_with_vendors(root / "drm_disc", nv_dp_status="disconnected")
            ctrl_file = self.pci_root / "0000:01:00.0" / "power" / "control"

            healthy_runner = lambda argv, **kw: subprocess.CompletedProcess(argv, 1, "", "")
            xid79_runner = lambda argv, **kw: subprocess.CompletedProcess(
                argv,
                0,
                "Dec 23 05:28:06 host kernel: NVRM: Xid (PCI:0000:01:00): 79, GPU has fallen off the bus.\n",
                "",
            )

            # 1. Selecting nvidia pins power/control='on' before Xorg starts.
            ctrl_file.write_text("auto\n", encoding="utf-8")
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_connected,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    runner=healthy_runner,
                ),
                "nvidia",
            )
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")

            # 2. Switching back to intel with no external attached releases 'auto'.
            module._write_next_layout("intel", state_dir=state_dir, now=1000.0)
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_unplugged,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    now=1001.0,
                    runner=healthy_runner,
                ),
                "intel",
            )
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "auto")

            # 3. Switching to intel while external is still attached keeps 'on'.
            module._write_next_layout("intel", state_dir=state_dir, now=2000.0)
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_connected,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    now=2001.0,
                    runner=healthy_runner,
                ),
                "intel",
            )
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")

            # 4. Faulted GPU (Xid 79) must never touch power/control.
            ctrl_file.write_text("auto\n", encoding="utf-8")
            self.assertEqual(
                module.select_start_layout(
                    drm_root=drm_connected,
                    pci_root=self.pci_root,
                    xorg_conf_dir=self.xorg_dual,
                    state_dir=state_dir,
                    runner=xid79_runner,
                ),
                "intel",
            )
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "auto")

    def test_request_switch_guards_unplugged_and_xid79_and_writes_restart_markers(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_dir = root / "state"
            drm_unplugged = _make_drm_with_vendors(root / "drm_disc", nv_dp_status="disconnected")

            # 1. Refuses switching to nvidia when no external display is connected.
            calls: list[list[str]] = []

            def no_ext_runner(argv, **kw):
                argv = list(argv)
                calls.append(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_INTEL_PRIMARY, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_ONLY_INTERNAL, "")
                return subprocess.CompletedProcess(argv, 1, "", "")

            # 0. Refuses switching when dual layouts are not installed in /etc/X11/xorg.conf.d.
            rc_legacy = module.request_switch(
                "nvidia",
                drm_root=drm_unplugged,
                pci_root=self.pci_root,
                xorg_conf_dir=self.xorg_legacy,
                state_dir=state_dir,
                which=lambda _n: None,
                runner=no_ext_runner,
            )
            self.assertEqual(rc_legacy, 1)
            self.assertFalse(module.restart_marker_path(state_dir).exists())

            rc = module.request_switch(
                "nvidia",
                drm_root=drm_unplugged,
                pci_root=self.pci_root,
                xorg_conf_dir=self.xorg_dual,
                state_dir=state_dir,
                which=lambda _n: None,
                runner=no_ext_runner,
            )
            self.assertEqual(rc, 1)
            self.assertFalse(module.restart_marker_path(state_dir).exists())

            # 2. Refuses switching to nvidia when GPU is faulted (Xid 79).
            def xid79_runner(argv, **kw):
                argv = list(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_INTEL_PRIMARY, "")
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(
                        argv,
                        0,
                        "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, GPU has fallen off the bus.\n",
                        "",
                    )
                return subprocess.CompletedProcess(argv, 0, "", "")

            rc_fault = module.request_switch(
                "nvidia",
                drm_root=drm_unplugged,
                pci_root=self.pci_root,
                xorg_conf_dir=self.xorg_dual,
                state_dir=state_dir,
                which=lambda _n: None,
                runner=xid79_runner,
            )
            self.assertEqual(rc_fault, 2)
            self.assertFalse(module.restart_marker_path(state_dir).exists())

            # 3. Succeeds when RandR detects a real EDID external monitor even if DRM sysfs is stale.
            ok_calls: list[list[str]] = []

            def edid_ext_runner(argv, **kw):
                argv = list(argv)
                ok_calls.append(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_INTEL_PRIMARY, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_EXT_WITH_EDID_PROPS, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_EXT_WITH_EDID_PROPS, "")
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 1, "", "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            rc_ok = module.request_switch(
                "nvidia",
                drm_root=drm_unplugged,
                pci_root=self.pci_root,
                xorg_conf_dir=self.xorg_dual,
                state_dir=state_dir,
                now=5000.0,
                which=lambda name: "/usr/bin/qtile" if name == "qtile" else None,
                runner=edid_ext_runner,
            )
            self.assertEqual(rc_ok, 0)
            self.assertTrue(module.restart_marker_path(state_dir).exists())
            self.assertTrue(module.next_layout_path(state_dir).exists())
            self.assertIn(
                ["/usr/bin/qtile", "cmd-obj", "-o", "cmd", "-f", "shutdown"],
                ok_calls,
            )

            # 4. If qtile shutdown fails or times out, markers are cleaned up.
            def timeout_shutdown_runner(argv, **kw):
                argv = list(argv)
                if argv[0].endswith("qtile"):
                    raise subprocess.TimeoutExpired(argv, 5.0)
                return edid_ext_runner(argv, **kw)

            rc_fail = module.request_switch(
                "nvidia",
                drm_root=drm_unplugged,
                pci_root=self.pci_root,
                xorg_conf_dir=self.xorg_dual,
                state_dir=state_dir,
                now=5000.0,
                which=lambda name: "/usr/bin/qtile" if name == "qtile" else None,
                runner=timeout_shutdown_runner,
            )
            self.assertEqual(rc_fail, 1)
            self.assertFalse(module.restart_marker_path(state_dir).exists())
            self.assertFalse(module.next_layout_path(state_dir).exists())

    def test_repo_wiring_xserverrc_bash_profile_and_qtile_binding(self):
        xserverrc = (ROOT / ".xserverrc").read_text(encoding="utf-8")
        self.assertIn("gpulayout", xserverrc)
        self.assertIn("-layout", xserverrc)
        res = subprocess.run(["sh", "-n", str(ROOT / ".xserverrc")], capture_output=True, text=True)
        self.assertEqual(res.returncode, 0, res.stderr)

        bash_profile = (ROOT / ".bash_profile").read_text(encoding="utf-8")
        self.assertIn("displayctl/restart-x", bash_profile)
        self.assertIn("/usr/bin/startx", bash_profile)
        res2 = subprocess.run(["bash", "-n", str(ROOT / ".bash_profile")], capture_output=True, text=True)
        self.assertEqual(res2.returncode, 0, res2.stderr)

        bindings = (ROOT / ".config/qtile/amos_qtile/bindings.py").read_text(encoding="utf-8")
        self.assertIn('Key([super_l], "Delete", lazy.spawn("gpulayout toggle"))', bindings)


if __name__ == "__main__":
    unittest.main()
