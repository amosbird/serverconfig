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
DISPLAYCTL = ROOT / "scripts/displayctl"

loader = importlib.machinery.SourceFileLoader("displayctl", str(DISPLAYCTL))
spec = importlib.util.spec_from_loader(loader.name, loader)
module = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = module
loader.exec_module(module)


PROVIDERS_REVERSE_PRIME_UNBOUND = """\
Providers: number : 2
Provider 0: id: 0x45 cap: 0xf, Source Output, Sink Output, Source Offload, Sink Offload crtcs: 3 outputs: 1 associated providers: 0 name:modesetting
Provider 1: id: 0x1b7 cap: 0x2, Sink Output crtcs: 4 outputs: 3 associated providers: 0 name:NVIDIA-G0
"""

PROVIDERS_ALREADY_BOUND = """\
Providers: number : 2
Provider 0: id: 0x45 cap: 0xf, Source Output, Sink Output, Source Offload, Sink Offload crtcs: 3 outputs: 1 associated providers: 1 name:modesetting
Provider 1: id: 0x1b7 cap: 0x2, Sink Output crtcs: 4 outputs: 3 associated providers: 1 name:NVIDIA-G0
"""

XRANDR_GHOST_OVERLAP = """\
Screen 0: minimum 8 x 8, current 3840 x 2160, maximum 32767 x 32767
DP-0 connected 1024x768+0+0 (normal left inverted right x axis y axis) 0mm x 0mm
   1024x768      60.00*+
   1600x900      59.82
DP-1 disconnected (normal left inverted right x axis y axis)
HDMI-0 disconnected (normal left inverted right x axis y axis)
eDP-1-1 connected primary 3840x2160+0+0 (normal left inverted right x axis y axis) 344mm x 194mm
   3840x2160     60.00*+  59.98
   1920x1080     60.01
  1600x900 (0x1be) 97.500MHz +HSync -VSync
        h: width  1600 start 1648 end 1680 total 1760 skew    0 clock  55.40KHz
        v: height  900 start  903 end  908 total  926           clock  59.82Hz
"""

XRANDR_REVERSE_PRIME_HDMI_1080P = """\
Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384
eDP-1 connected primary 3840x2160+0+0 (normal left inverted right x axis y axis) 344mm x 194mm
   3840x2160     60.00*+  59.98
   1920x1080     60.00
HDMI-1-0 connected (normal left inverted right x axis y axis) 527mm x 296mm
   1920x1080i    60.00
   1920x1080     60.00 +  50.00
   1280x720      60.00
DP-1-0 disconnected (normal left inverted right x axis y axis)
"""

XRANDR_STALE_DISCONNECTED_CRTC = """\
Screen 0: minimum 320 x 200, current 5760 x 2160, maximum 16384 x 16384
eDP-1 connected primary 3840x2160+0+0 (normal left inverted right x axis y axis) 344mm x 194mm
   3840x2160     60.00*+
HDMI-1-0 disconnected 1920x1080+3840+0 (normal left inverted right x axis y axis) 0mm x 0mm
DP-1-0 disconnected (normal left inverted right x axis y axis)
"""

XRANDR_NVIDIA_DP_NO_MM_QUERY = """\
Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384
eDP-1 connected primary 3840x2160+0+0 (normal left inverted right x axis y axis) 344mm x 194mm
   3840x2160     60.00*+  59.98
DP-1-0 connected (normal left inverted right x axis y axis)
   3840x2160     60.00 +  59.94    50.00
   1920x1080     60.00
DP-1-1 disconnected (normal left inverted right x axis y axis)
HDMI-1-0 disconnected (normal left inverted right x axis y axis)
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

XRANDR_NVIDIA_DP_WITH_EDID_PROPS = (
    "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
    "eDP-1 connected primary 3840x2160+0+0 (normal left inverted right x axis y axis) 344mm x 194mm\n"
    "\tEDID: \n"
    + SAMPLE_EDID_256
    + "\tnon-desktop: 0 \n"
    "   3840x2160     60.00*+  59.98\n"
    "DP-1-0 connected (normal left inverted right x axis y axis)\n"
    "\tEDID: \n"
    + SAMPLE_EDID_256
    + "\tPRIME Synchronization: 1 \n"
    "\t\tsupported: 0, 1\n"
    "\tCTM: \t1.000000 0.000000 0.000000\n"
    "\t\t0.000000 1.000000 0.000000\n"
    "\tnon-desktop: 0 \n"
    "\t\tsupported: 0, 1\n"
    "   3840x2160     60.00 +  59.94    50.00\n"
    "   1920x1080     60.00\n"
    "DP-1-1 disconnected (normal left inverted right x axis y axis)\n"
    "\tnon-desktop: 0 \n"
    "HDMI-1-0 disconnected (normal left inverted right x axis y axis)\n"
    "\tnon-desktop: 0 \n"
)


def _make_drm_tree(base: pathlib.Path, connectors: dict[str, str]) -> pathlib.Path:
    for name, status in connectors.items():
        cdir = base / name
        cdir.mkdir(parents=True, exist_ok=True)
        (cdir / "status").write_text(status + "\n", encoding="utf-8")
    return base


def _make_pci_tree(
    base: pathlib.Path,
    *,
    nvidia_control: str = "auto",
    nvidia_status: str = "active",
) -> pathlib.Path:
    intel = base / "0000:00:02.0"
    (intel / "power").mkdir(parents=True, exist_ok=True)
    (intel / "vendor").write_text("0x8086\n", encoding="utf-8")
    (intel / "class").write_text("0x030000\n", encoding="utf-8")
    (intel / "power" / "control").write_text("auto\n", encoding="utf-8")

    nv_gpu = base / "0000:01:00.0"
    (nv_gpu / "power").mkdir(parents=True, exist_ok=True)
    (nv_gpu / "vendor").write_text("0x10de\n", encoding="utf-8")
    (nv_gpu / "class").write_text("0x030000\n", encoding="utf-8")
    (nv_gpu / "power" / "control").write_text(nvidia_control + "\n", encoding="utf-8")
    (nv_gpu / "power" / "runtime_status").write_text(nvidia_status + "\n", encoding="utf-8")

    nv_audio = base / "0000:01:00.1"
    (nv_audio / "power").mkdir(parents=True, exist_ok=True)
    (nv_audio / "vendor").write_text("0x10de\n", encoding="utf-8")
    (nv_audio / "class").write_text("0x040300\n", encoding="utf-8")
    (nv_audio / "power" / "control").write_text("auto\n", encoding="utf-8")
    return base


class DisplayCtlTest(unittest.TestCase):
    def setUp(self) -> None:
        self._pci_tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self._pci_tmp.cleanup)
        self.empty_pci_root = pathlib.Path(self._pci_tmp.name)

        real_find = module.find_nvidia_gpu_pci_devices
        live_pci = pathlib.Path("/sys/bus/pci/devices")

        def guarded_find(pci_root: pathlib.Path = live_pci):
            if pci_root == live_pci:
                raise AssertionError(
                    "offline test attempted to touch live /sys/bus/pci/devices; pass pci_root="
                )
            return real_find(pci_root)

        patcher = mock.patch.object(module, "find_nvidia_gpu_pci_devices", side_effect=guarded_find)
        patcher.start()
        self.addCleanup(patcher.stop)

    def test_provider_binding_detects_unbound_reverse_prime(self):
        unbound = module.parse_providers(PROVIDERS_REVERSE_PRIME_UNBOUND)
        self.assertEqual(
            module.planned_provider_bindings(unbound),
            [("NVIDIA-G0", "modesetting")],
        )

        bound = module.parse_providers(PROVIDERS_ALREADY_BOUND)
        self.assertEqual(module.planned_provider_bindings(bound), [])

    def test_parse_xrandr_ignores_orphan_modelines_and_detects_stale_crtc(self):
        outputs = module.parse_xrandr_query(XRANDR_GHOST_OVERLAP)
        by_name = {o.name: o for o in outputs}
        self.assertEqual(set(by_name), {"DP-0", "DP-1", "HDMI-0", "eDP-1-1"})
        self.assertTrue(by_name["DP-0"].active)
        self.assertEqual(by_name["DP-0"].geometry, (1024, 768, 0, 0))
        self.assertEqual(by_name["DP-0"].phys_mm, (0, 0))
        # Orphan 1600x900 modeline after eDP-1-1 must not be attached to eDP-1-1.
        self.assertEqual(
            [m.name for m in by_name["eDP-1-1"].modes],
            ["3840x2160", "1920x1080"],
        )

        stale = {o.name: o for o in module.parse_xrandr_query(XRANDR_STALE_DISCONNECTED_CRTC)}
        self.assertFalse(stale["HDMI-1-0"].connected)
        self.assertTrue(stale["HDMI-1-0"].active)
        self.assertEqual(stale["HDMI-1-0"].geometry, (1920, 1080, 3840, 0))

    def test_ghost_dp0_is_filtered_and_turned_off(self):
        outputs = module.parse_xrandr_query(XRANDR_GHOST_OVERLAP)
        with tempfile.TemporaryDirectory() as tmp:
            drm = _make_drm_tree(
                pathlib.Path(tmp),
                {
                    "card1-eDP-1": "connected",
                    "card0-DP-1": "disconnected",
                    "card0-DP-2": "disconnected",
                    "card0-HDMI-A-1": "disconnected",
                },
            )
            drm_ext = module.read_drm_external_connected(drm)
            self.assertEqual(drm_ext, (True, 0))

            # Even asking for 'external' must filter ghost DP-0 and fall back to laptop.
            plan = module.build_layout_plan("external", outputs, drm_ext)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(plan.ghosts, ("DP-0",))
            self.assertEqual([t.name for t in plan.enabled], ["eDP-1-1"])
            self.assertEqual(plan.disabled, ("DP-0",))
            self.assertFalse(module.layout_matches_current(plan, outputs))
            self.assertEqual(
                module.build_xrandr_args(plan),
                [
                    "xrandr",
                    "--output", "DP-0", "--off",
                    "--output", "eDP-1-1", "--primary", "--mode", "3840x2160",
                    "--rate", "60.00", "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
                ],
            )

    def test_extend_places_external_above_internal_and_skips_interlaced(self):
        outputs = module.parse_xrandr_query(XRANDR_REVERSE_PRIME_HDMI_1080P)
        plan = module.build_layout_plan("extend", outputs, (True, 1))
        self.assertEqual(plan.effective_mode, "extend")
        self.assertEqual(len(plan.enabled), 2)
        self.assertEqual(plan.enabled[0].name, "eDP-1")
        self.assertEqual(plan.enabled[0].mode.name, "3840x2160")
        self.assertEqual((plan.enabled[0].x, plan.enabled[0].y), (0, 1080))
        self.assertTrue(plan.enabled[0].primary)

        self.assertEqual(plan.enabled[1].name, "HDMI-1-0")
        self.assertEqual(plan.enabled[1].mode.name, "1920x1080")
        self.assertEqual((plan.enabled[1].x, plan.enabled[1].y), (960, 0))
        self.assertFalse(plan.enabled[1].primary)

    def test_extend_with_4k_and_multi_externals_aligns_bottom_edges_above_internal(self):
        xrandr_multi = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "DP-1-0 connected (normal) 600mm x 340mm\n"
            "   2560x1440     60.00 +\n"
            "HDMI-1-0 connected (normal) 527mm x 296mm\n"
            "   1920x1080     60.00 +\n"
        )
        outputs = module.parse_xrandr_query(xrandr_multi)
        plan = module.build_layout_plan("extend", outputs, (True, 2))
        by_name = {t.name: t for t in plan.enabled}
        # External row width = 2560 + 1920 = 4480, top_row_h = 1440.
        self.assertEqual((by_name["DP-1-0"].x, by_name["DP-1-0"].y), (0, 0))
        self.assertEqual((by_name["HDMI-1-0"].x, by_name["HDMI-1-0"].y), (2560, 360))
        self.assertEqual((by_name["eDP-1"].x, by_name["eDP-1"].y), (320, 1440))
        self.assertTrue(by_name["eDP-1"].primary)

    def test_unplug_cleans_up_stale_disconnected_crtc(self):
        outputs = module.parse_xrandr_query(XRANDR_STALE_DISCONNECTED_CRTC)
        plan = module.build_layout_plan("laptop", outputs, (True, 0))
        self.assertEqual(plan.disabled, ("HDMI-1-0",))
        self.assertFalse(module.layout_matches_current(plan, outputs))
        args = module.build_xrandr_args(plan)
        self.assertIn("--off", args)
        self.assertIn("HDMI-1-0", args)

    def test_auto_hotplug_respects_manual_override_until_topology_changes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_1ext = _make_drm_tree(
                root / "drm_1ext",
                {"card1-eDP-1": "connected", "card0-HDMI-A-1": "connected"},
            )
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {"card1-eDP-1": "connected", "card0-HDMI-A-1": "disconnected"},
            )

            commands: list[list[str]] = []
            current_query = [XRANDR_REVERSE_PRIME_HDMI_1080P]
            current_providers = [PROVIDERS_REVERSE_PRIME_UNBOUND]

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv in (["xrandr", "--listproviders"], ["xrandr", "--current", "--listproviders"]):
                    return subprocess.CompletedProcess(argv, 0, current_providers[0], "")
                if "--setprovideroutputsource" in argv:
                    current_providers[0] = PROVIDERS_ALREADY_BOUND
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv in (["xrandr", "--query"], ["xrandr", "--current", "--query"]):
                    return subprocess.CompletedProcess(argv, 0, current_query[0], "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            # 1. Plugging in HDMI-1-0 binds Reverse PRIME and auto-duplicates.
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_1ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "duplicate")
            self.assertIn(
                ["xrandr", "--current", "--setprovideroutputsource", "NVIDIA-G0", "modesetting"],
                commands,
            )
            # Newly bound Reverse PRIME provider must refresh modes via hardware query.
            self.assertIn(["xrandr", "--query"], commands)

            # 2. User manually chooses 'external' (Super+End).
            plan, changed = module.execute_action(
                "external",
                skip_hooks=True,
                drm_root=drm_1ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "external")

            # 3. Wake / spurious RandR event with same topology keeps manual 'external'.
            current_query[0] = (
                "Screen 0: minimum 320 x 200, current 1920 x 1080, maximum 16384 x 16384\n"
                "eDP-1 connected (normal left inverted right x axis y axis) 344mm x 194mm\n"
                "   3840x2160     60.00 +\n"
                "HDMI-1-0 connected primary 1920x1080+0+0 (normal) 527mm x 296mm\n"
                "   1920x1080     60.00*+\n"
            )
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_1ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertFalse(changed)
            self.assertEqual(plan.effective_mode, "external")

            # 4. Unplugging HDMI-1-0 reverts to laptop and shuts off stale CRTC.
            current_query[0] = XRANDR_STALE_DISCONNECTED_CRTC
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(plan.disabled, ("HDMI-1-0",))

            # 5. Re-plugging HDMI-1-0 changes topology and auto-duplicates again.
            current_query[0] = XRANDR_REVERSE_PRIME_HDMI_1080P
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_1ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "duplicate")

    def test_two_step_fallback_when_single_xrandr_transaction_fails(self):
        outputs = module.parse_xrandr_query(XRANDR_GHOST_OVERLAP)
        plan = module.build_layout_plan("laptop", outputs, (True, 0))
        calls: list[list[str]] = []

        def flaky_runner(argv, *, timeout=10.0, check=True):
            argv = list(argv)
            calls.append(argv)
            if len(calls) == 1:
                return subprocess.CompletedProcess(argv, 1, "", "Configure crtc 0 failed")
            return subprocess.CompletedProcess(argv, 0, "", "")

        changed = module.apply_layout_plan(plan, outputs, runner=flaky_runner)
        self.assertTrue(changed)
        self.assertEqual(len(calls), 3)
        self.assertEqual(calls[1], ["xrandr", "--output", "DP-0", "--off"])
        self.assertEqual(calls[0], calls[2])

    def test_cli_accepts_flags_before_and_after_subcommand(self):
        parser = module.build_parser()
        a1 = parser.parse_args(["--dry-run", "--no-hooks", "init"])
        self.assertTrue(a1.dry_run)
        self.assertTrue(a1.no_hooks)
        self.assertEqual(a1.command, "init")

        a2 = parser.parse_args(["init", "--dry-run", "--no-hooks"])
        self.assertTrue(a2.dry_run)
        self.assertTrue(a2.no_hooks)
        self.assertEqual(a2.command, "init")

    def test_redshift_always_enforced_even_on_noop_layout_and_minimal_path(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {"card1-eDP-1": "connected", "card0-HDMI-A-1": "disconnected"},
            )
            xrandr_clean = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
            )
            commands: list[list[str]] = []

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv in (["xrandr", "--listproviders"], ["xrandr", "--current", "--listproviders"]):
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_ALREADY_BOUND, "")
                if argv in (["xrandr", "--query"], ["xrandr", "--current", "--query"]):
                    return subprocess.CompletedProcess(argv, 0, xrandr_clean, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            # Layout already matches (changed == False), yet redshiftctl on MUST still run
            # without needlessly redrawing wallpaper or waking the dGPU via hardware probe.
            plan, changed = module.execute_action(
                "laptop",
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertFalse(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertTrue(
                any(cmd[-1] == "on" and cmd[0].endswith("redshiftctl") for cmd in commands),
                f"expected redshiftctl on in {commands}",
            )
            self.assertFalse(any(cmd[0] == "feh" for cmd in commands))
            self.assertNotIn(["xrandr", "--listproviders"], commands)
            self.assertNotIn(["xrandr", "--query"], commands)

    def test_auto_with_no_drm_externals_never_probes_dgpu_and_skips_hooks_on_randr_noop(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {
                    "card1-eDP-1": "connected",
                    "card0-DP-1": "disconnected",
                    "card0-DP-2": "disconnected",
                    "card0-HDMI-A-1": "disconnected",
                },
            )
            xrandr_clean = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
            )
            commands: list[list[str]] = []

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, xrandr_clean, "")
                raise AssertionError(f"unexpected dGPU-waking or hook command: {argv}")

            # Simulates displayctl watch (randr) on a spurious RandR event with 0 externals:
            # must only query cached --current state, never probe NVIDIA, never spawn redshift.
            plan, changed = module.execute_action(
                "auto",
                force_hooks=False,
                probe=False,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertFalse(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(commands, [["xrandr", "--current", "--query"]])

            # Simulates displayctl watch (resume) with 0 externals: even with probe=True,
            # DRM sysfs confirms 0 physical external connectors so NVIDIA must NOT be probed.
            commands.clear()
            resume_cmds: list[list[str]] = []

            def resume_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                resume_cmds.append(argv)
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, xrandr_clean, "")
                if argv[-1] == "on" and argv[0].endswith("redshiftctl"):
                    return subprocess.CompletedProcess(argv, 0, "", "")
                raise AssertionError(f"unexpected resume command: {argv}")

            plan, changed = module.execute_action(
                "auto",
                force_hooks=True,
                probe=True,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=resume_runner,
            )
            self.assertFalse(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(resume_cmds[0], ["xrandr", "--current", "--query"])
            self.assertTrue(
                any(cmd[-1] == "on" and cmd[0].endswith("redshiftctl") for cmd in resume_cmds)
            )
            self.assertNotIn(["xrandr", "--listproviders"], resume_cmds)
            self.assertNotIn(["xrandr", "--query"], resume_cmds)

    def test_redshift_cmd_resolution_with_minimal_path(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            # Sibling resolution works even when PATH doesn't contain ~/scripts (systemd --user).
            cmd = module.resolve_redshift_cmd(
                script_dir=ROOT / "scripts",
                which=lambda _name: None,
            )
            self.assertEqual(cmd, [str((ROOT / "scripts/redshiftctl").resolve()), "on"])

            # Fallback to bare redshift binary if sibling/redshiftctl are missing.
            cmd_fallback = module.resolve_redshift_cmd(
                script_dir=root,
                which=lambda name: "/usr/bin/redshift" if name == "redshift" else None,
            )
            self.assertEqual(cmd_fallback, ["/usr/bin/redshift", "-P", "-O", "4500"])

    def test_dbus_monitor_parser_handles_sleep_vt_and_unlock(self):
        parser = module.DbusMonitorParser()
        sample = [
            "signal time=1.0 sender=:1.0 -> destination=(null) serial=1 path=/org/freedesktop/login1; interface=org.freedesktop.login1.Manager; member=PrepareForSleep",
            "   boolean true",
            "signal time=2.0 sender=:1.0 -> destination=(null) serial=2 path=/org/freedesktop/login1; interface=org.freedesktop.login1.Manager; member=PrepareForSleep",
            "   boolean false",
            "signal time=3.0 sender=:1.0 -> destination=(null) serial=3 path=/org/freedesktop/login1/session/_31; interface=org.freedesktop.DBus.Properties; member=PropertiesChanged",
            '   string "org.freedesktop.login1.Session"',
            "   array [",
            "      dict entry(",
            '         string "Active"',
            "         variant             boolean false",
            "      )",
            "   ]",
            "signal time=4.0 sender=:1.0 -> destination=(null) serial=4 path=/org/freedesktop/login1/session/_31; interface=org.freedesktop.DBus.Properties; member=PropertiesChanged",
            '   string "org.freedesktop.login1.Session"',
            "   array [",
            "      dict entry(",
            '         string "Active"',
            "         variant             boolean true",
            "      )",
            "   ]",
            "signal time=5.0 sender=:1.0 -> destination=(null) serial=5 path=/org/freedesktop/login1/session/_31; interface=org.freedesktop.DBus.Properties; member=PropertiesChanged",
            '   string "org.freedesktop.login1.Session"',
            "   array [",
            "      dict entry(",
            '         string "LockedHint"',
            "         variant             boolean false",
            "      )",
            "   ]",
        ]
        events = [ev for line in sample if (ev := parser.feed(line)) is not None]
        self.assertEqual(events, ["resume", "vt-active", "unlock"])

    def test_repo_gpu_prime_rtd3_and_service_contracts(self):
        self.assertFalse((ROOT / "gpu-switch").exists())

        prime_conf = (ROOT / "xorg/10-nvidia-prime.conf").read_text(encoding="utf-8")
        active_lines = "\n".join(
            line for line in prime_conf.splitlines() if not line.lstrip().startswith("#")
        )
        self.assertNotIn("ConnectedMonitor", active_lines)
        self.assertIn('Identifier "intel"', active_lines)
        self.assertIn('Identifier "nvidia"', active_lines)
        self.assertIn('Screen 0 "intel"', active_lines)
        self.assertIn('Inactive "nvidia"', active_lines)
        self.assertIn('Screen 0 "nvidia"', active_lines)
        self.assertIn('Inactive "intel"', active_lines)
        self.assertIn('Option "AllowNVIDIAGPUScreens"', active_lines)
        self.assertIn('Option "HardDPMS" "true"', active_lines)

        rtd3_conf = (ROOT / "modprobe.d/nvidia-rtd3.conf").read_text(encoding="utf-8")
        rtd3_active = "\n".join(
            line for line in rtd3_conf.splitlines() if not line.lstrip().startswith("#")
        )
        self.assertIn("NVreg_DynamicPowerManagement=0x02", rtd3_active)
        self.assertIn("NVreg_DynamicPowerManagementVideoMemoryThreshold=0", rtd3_active)
        self.assertIn("NVreg_EnableGpuFirmware=0", rtd3_active)
        self.assertIn("fbdev=0", rtd3_active)

        rtd3_open_conf = (ROOT / "modprobe.d/nvidia-rtd3-open.conf").read_text(encoding="utf-8")
        rtd3_open_active = "\n".join(
            line for line in rtd3_open_conf.splitlines() if not line.lstrip().startswith("#")
        )
        self.assertIn("NVreg_DynamicPowerManagement=0x02", rtd3_open_active)
        self.assertIn("NVreg_DynamicPowerManagementVideoMemoryThreshold=0", rtd3_open_active)
        self.assertIn("NVreg_EnableS0ixPowerManagement=1", rtd3_open_active)
        self.assertNotIn("NVreg_EnableGpuFirmware=0", rtd3_open_active)
        self.assertIn("fbdev=0", rtd3_open_active)

        pm_rules = (ROOT / "udev/rules.d/80-nvidia-pm.rules").read_text(encoding="utf-8")
        self.assertIn('KERNEL=="0000:00:01.0"', pm_rules)
        self.assertIn('ATTR{vendor}=="0x10de"', pm_rules)
        self.assertIn('ATTR{power/control}="auto"', pm_rules)
        self.assertIn('ACTION=="unbind"', pm_rules)
        self.assertIn('ATTR{power/control}="on"', pm_rules)
        self.assertIn("chgrp wheel /sys$devpath/power/control", pm_rules)
        self.assertIn("chmod 0664 /sys$devpath/power/control", pm_rules)
        self.assertIn('ATTR{vendor}=="0x8086", ATTR{device}=="0x15ec"', pm_rules)
        self.assertIn('ATTR{d3cold_allowed}="0"', pm_rules)

        tlp_conf = (ROOT / "tlp/tlp.conf").read_text(encoding="utf-8")
        tlp_active = "\n".join(
            line for line in tlp_conf.splitlines() if not line.lstrip().startswith("#")
        )
        self.assertIn('RUNTIME_PM_DENYLIST="00:01.0 01:00.0 01:00.1 2c:00.0"', tlp_active)
        self.assertNotIn("RUNTIME_PM_ENABLE", tlp_active)
        self.assertNotIn("PCIE_ASPM_ON_BAT=powersupersave", tlp_active)

        unit = (ROOT / "systemd/display-watcher.service").read_text(encoding="utf-8")
        self.assertIn("/home/amos/scripts/displayctl watch", unit)
        self.assertIn("PATH=/home/amos/scripts:", unit)

        restore = (ROOT / "restore.sh").read_text(encoding="utf-8")
        self.assertIn("display-watcher.service", restore)
        self.assertIn("xorg/10-nvidia-prime.conf", restore)
        self.assertIn("modprobe.d/nvidia-rtd3.conf", restore)
        self.assertIn("modprobe.d/nvidia-rtd3-open.conf", restore)
        self.assertIn("udev/rules.d/80-nvidia-pm.rules", restore)
        self.assertIn("nvidia-persistenced.service", restore)

        startup = (ROOT / "scripts/startup").read_text(encoding="utf-8")
        self.assertIn("display-watcher.service", startup)
        self.assertIn("redshiftctl on", startup)

        xsetup = (ROOT / "scripts/Xsetup").read_text(encoding="utf-8")
        self.assertIn("redshiftctl on", xsetup)

        for script_name, subcmd in [
            ("scripts/Xsetup", "displayctl init"),
            ("scripts/movehome", "displayctl laptop"),
            ("scripts/moveend", "displayctl external"),
            ("scripts/moveinsert", "displayctl duplicate"),
        ]:
            body = (ROOT / script_name).read_text(encoding="utf-8")
            self.assertIn(subcmd, body)

    def test_nvidia_ddx_external_with_edid_works_even_when_drm_sysfs_reports_disconnected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {
                    "card1-eDP-1": "connected",
                    "card0-DP-1": "disconnected",
                    "card0-DP-2": "disconnected",
                    "card0-HDMI-A-1": "disconnected",
                },
            )
            commands: list[list[str]] = []
            current_providers = [PROVIDERS_ALREADY_BOUND]

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, current_providers[0], "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_WITH_EDID_PROPS, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            plan, changed = module.execute_action(
                "external",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "external")
            self.assertEqual(plan.ghosts, ())
            self.assertEqual([t.name for t in plan.enabled], ["DP-1-0"])
            self.assertEqual(plan.enabled[0].mode.name, "3840x2160")
            self.assertEqual(plan.disabled, ("eDP-1",))
            self.assertIn(["xrandr", "--current", "--props"], commands)
            # Cached props already have EDID and modes; no redundant hardware probe needed.
            self.assertNotIn(["xrandr", "--query"], commands)

    def test_auto_hotplug_binds_provider_when_nvidia_drm_sysfs_is_disconnected(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            commands: list[list[str]] = []
            current_providers = [PROVIDERS_REVERSE_PRIME_UNBOUND]

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, current_providers[0], "")
                if "--setprovideroutputsource" in argv:
                    current_providers[0] = PROVIDERS_ALREADY_BOUND
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv in (["xrandr", "--current", "--query"], ["xrandr", "--query"]):
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_WITH_EDID_PROPS, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "duplicate")
            self.assertIn(
                ["xrandr", "--current", "--setprovideroutputsource", "NVIDIA-G0", "modesetting"],
                commands,
            )
            # Newly bound provider triggers a hardware probe even with drm_ext_count == 0.
            self.assertIn(["xrandr", "--query"], commands)

    def test_edid_external_kept_while_synthetic_ghost_filtered_simultaneously(self):
        props_mixed = (
            XRANDR_NVIDIA_DP_WITH_EDID_PROPS
            + "DP-0 connected 1024x768+0+0 (normal) 0mm x 0mm\n"
            "\tnon-desktop: 0 \n"
            "   1024x768      60.00*+\n"
        )
        outputs = module.parse_xrandr_query(props_mixed)
        by_name = {o.name: o for o in outputs}
        self.assertTrue(by_name["DP-1-0"].has_edid)
        self.assertFalse(by_name["DP-0"].has_edid)

        plan = module.build_layout_plan("external", outputs, (True, 0))
        self.assertEqual(plan.effective_mode, "external")
        self.assertEqual([t.name for t in plan.enabled], ["DP-1-0"])
        self.assertEqual(plan.ghosts, ("DP-0",))
        self.assertEqual(plan.disabled, ("DP-0", "eDP-1"))

    def test_non_desktop_vr_headset_is_ignored_and_not_turned_off(self):
        props_vr = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "\tnon-desktop: 0 \n"
            "   3840x2160     60.00*+\n"
            "DP-1-0 connected (normal)\n"
            "\tEDID: \n"
            + SAMPLE_EDID_256
            + "\tnon-desktop: 1 \n"
            "   2880x1600     90.00 +\n"
        )
        outputs = module.parse_xrandr_query(props_vr)
        by_name = {o.name: o for o in outputs}
        self.assertTrue(by_name["DP-1-0"].non_desktop)

        plan = module.build_layout_plan("external", outputs, (True, 0))
        self.assertEqual(plan.effective_mode, "laptop")
        self.assertEqual([t.name for t in plan.enabled], ["eDP-1"])
        self.assertEqual(plan.disabled, ())
        self.assertEqual(plan.ghosts, ())

    def test_manual_external_probes_hardware_when_cache_has_no_externals(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            cached_only_laptop = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
                "DP-1-0 disconnected (normal)\n"
            )
            commands: list[list[str]] = []

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_ALREADY_BOUND, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, cached_only_laptop, "")
                if argv == ["xrandr", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_WITH_EDID_PROPS, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            plan, changed = module.execute_action(
                "external",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "external")
            self.assertIn(["xrandr", "--query"], commands)

    def test_resume_probes_when_external_was_active_and_recovers_after_unplug(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            stale_connected_cache = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected (normal) 344mm x 194mm\n"
                "   3840x2160     60.00 +\n"
                "DP-1-0 connected primary 3840x2160+0+0 (normal) 600mm x 340mm\n"
                "   3840x2160     60.00*+\n"
            )
            after_probe_unplugged = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected (normal) 344mm x 194mm\n"
                "   3840x2160     60.00 +\n"
                "DP-1-0 disconnected primary 3840x2160+0+0 (normal) 0mm x 0mm\n"
            )
            commands: list[list[str]] = []

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_ALREADY_BOUND, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, stale_connected_cache, "")
                if argv == ["xrandr", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, after_probe_unplugged, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                probe=True,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(plan.disabled, ("DP-1-0",))
            self.assertIn(["xrandr", "--query"], commands)

    def test_failed_two_step_fallback_restores_previous_active_screen(self):
        outputs = module.parse_xrandr_query(XRANDR_NVIDIA_DP_WITH_EDID_PROPS)
        plan = module.build_layout_plan("external", outputs, (True, 0))
        calls: list[list[str]] = []

        def failing_runner(argv, *, timeout=10.0, check=True):
            argv = list(argv)
            calls.append(argv)
            # Initial transaction and retries fail; teardown --off and recovery succeed.
            if "--output" in argv and "DP-1-0" in argv and "--mode" in argv:
                return subprocess.CompletedProcess(argv, 1, "", "Configure crtc 1 failed")
            return subprocess.CompletedProcess(argv, 0, "", "")

        with self.assertRaises(RuntimeError):
            module.apply_layout_plan(plan, outputs, runner=failing_runner)

        # Attempt 1: single transaction fails.
        # Step 1: external-only teardown (DP-1-0 --off, keeping eDP-1 lit) + retry fails.
        # Step 2: full disabled teardown (eDP-1 --off) + retry fails.
        # Recovery re-enables eDP-1 so the user is never left with all displays off.
        self.assertEqual(len(calls), 6)
        self.assertEqual(calls[1], ["xrandr", "--output", "DP-1-0", "--off"])
        self.assertEqual(calls[3], ["xrandr", "--output", "eDP-1", "--off"])
        self.assertEqual(
            calls[5],
            [
                "xrandr",
                "--output", "eDP-1", "--primary", "--mode", "3840x2160",
                "--rate", "60.00", "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
            ],
        )

    def test_watch_scheduler_preserves_higher_priority_reason_and_hooks(self):
        sched = module.WatchScheduler()
        # Resume scheduled at t=10 with 2.0s delay -> deadline 12.0.
        sched.schedule("reconcile", "resume", 2.0, 10.0, force_hooks=True, probe=True)
        # Spurious RandR event at t=10.2 must NOT downgrade resume to randr or clear hooks/probe.
        sched.schedule("reconcile", "randr", 0.6, 10.2, force_hooks=False, probe=False)
        self.assertIsNone(sched.pop_due(11.9))
        task = sched.pop_due(12.0)
        self.assertIsNotNone(task)
        self.assertEqual(task.kind, "reconcile")
        self.assertEqual(task.reason, "resume")
        self.assertTrue(task.force_hooks)
        self.assertTrue(task.probe)

        # VT-active redshift followed by RandR upgrades to reconcile while keeping force_hooks.
        sched.schedule("redshift", "vt-active", 0.5, 20.0, force_hooks=True, probe=False)
        sched.schedule("reconcile", "randr", 0.6, 20.1, force_hooks=False, probe=False)
        task2 = sched.pop_due(20.75)
        self.assertIsNotNone(task2)
        self.assertEqual(task2.kind, "reconcile")
        self.assertEqual(task2.reason, "randr")
        self.assertTrue(task2.force_hooks)
        self.assertFalse(task2.probe)

        # Reconcile followed by VT-active keeps reconcile and enables force_hooks.
        sched.schedule("reconcile", "randr", 0.6, 30.0, force_hooks=False, probe=False)
        sched.schedule("redshift", "vt-active", 0.5, 30.1, force_hooks=True, probe=False)
        task3 = sched.pop_due(30.65)
        self.assertIsNotNone(task3)
        self.assertEqual(task3.kind, "reconcile")
        self.assertEqual(task3.reason, "randr")
        self.assertTrue(task3.force_hooks)

        # Continuous event stream cannot indefinitely postpone execution past max_defer_sec.
        bounded = module.WatchScheduler(max_defer_sec=2.0)
        bounded.schedule("reconcile", "resume", 1.0, 100.0, force_hooks=True, probe=True)
        for step in range(1, 10):
            bounded.schedule(
                "reconcile", "randr", 0.6, 100.0 + step * 0.3, force_hooks=False, probe=False
            )
        self.assertIsNone(bounded.pop_due(101.9))
        due = bounded.pop_due(102.0)
        self.assertIsNotNone(due)
        self.assertEqual(due.reason, "resume")
        self.assertTrue(due.force_hooks)
        self.assertTrue(due.probe)

    def test_watch_default_debounce_coalesces_transient_dp_monitor_reset(self):
        parsed = module.build_parser().parse_args(["watch"])
        self.assertEqual(parsed.debounce, 2.5)
        sched = module.WatchScheduler()
        # Simulate DP monitor OSD reset: disconnect at t=0.0, reconnect at t=2.0.
        sched.schedule("reconcile", "randr", parsed.debounce, 0.0, force_hooks=False, probe=False)
        self.assertIsNone(sched.pop_due(2.0))
        sched.schedule("reconcile", "randr", parsed.debounce, 2.0, force_hooks=False, probe=False)
        self.assertIsNone(sched.pop_due(4.4))
        due = sched.pop_due(4.5)
        self.assertIsNotNone(due)
        self.assertEqual(due.reason, "randr")

    def test_edid_validation_rejects_malformed_zero_and_bad_checksum(self):
        valid_hex = SAMPLE_EDID_256.replace("\t", "").replace("\n", "")
        self.assertTrue(module._is_valid_edid_hex([valid_hex]))
        # Flip last byte to break base-block checksum.
        bad_checksum = valid_hex[:-2] + "35"
        self.assertFalse(module._is_valid_edid_hex([bad_checksum]))
        # Wrong 8-byte header even with valid checksum.
        bad_header = "11" + valid_hex[2:-2] + "23"
        self.assertFalse(module._is_valid_edid_hex([bad_header]))
        # All zeros and truncated data must be rejected.
        self.assertFalse(module._is_valid_edid_hex(["00" * 128]))
        self.assertFalse(module._is_valid_edid_hex([valid_hex[:128]]))

    def test_fallback_recovers_on_retry_timeout_and_reports_recovery_failure(self):
        outputs = module.parse_xrandr_query(XRANDR_NVIDIA_DP_WITH_EDID_PROPS)
        plan = module.build_layout_plan("external", outputs, (True, 0))
        calls: list[list[str]] = []

        def timeout_runner(argv, *, timeout=10.0, check=True):
            argv = list(argv)
            calls.append(argv)
            if len(calls) == 1:
                return subprocess.CompletedProcess(argv, 1, "", "Configure crtc failed")
            if len(calls) == 2:
                return subprocess.CompletedProcess(argv, 0, "", "")
            if len(calls) == 3:
                raise subprocess.TimeoutExpired(argv, timeout)
            return subprocess.CompletedProcess(argv, 1, "", "recovery failed stderr")

        with self.assertRaises(module.LayoutApplyError) as ctx:
            module.apply_layout_plan(plan, outputs, runner=timeout_runner)

        self.assertTrue(ctx.exception.mutated)
        self.assertEqual(len(calls), 4)
        # Step 1 tears down the external output first before ever turning off eDP-1.
        self.assertEqual(calls[1], ["xrandr", "--output", "DP-1-0", "--off"])
        self.assertIn("eDP-1", calls[3])
        self.assertIn("recovery failed", str(ctx.exception))

    def test_resume_does_not_probe_dgpu_for_inactive_ghost_only(self):
        ghost_inactive = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "DP-0 connected (normal) 0mm x 0mm\n"
            "   1024x768      60.00 +\n"
        )
        outputs = module.parse_xrandr_query(ghost_inactive)
        self.assertFalse(
            module._needs_hardware_probe("auto", outputs, (True, 0), probe=True)
        )

    def test_non_desktop_headset_and_zero_enabled_never_produce_off_only_plan(self):
        # RandR-only VR headset alongside an active unverified desktop monitor (1 DRM slot).
        props_with_drm_slot = (
            "Screen 0: minimum 320 x 200, current 1920 x 1080, maximum 16384 x 16384\n"
            "DP-1-0 connected (normal) 100mm x 60mm\n"
            "\tEDID: \n"
            + SAMPLE_EDID_256
            + "\tnon-desktop: 1 \n"
            "   2880x1600     90.00 +\n"
            "DP-2 connected primary 1920x1080+0+0 (normal) 0mm x 0mm\n"
            "\tnon-desktop: 0 \n"
            "   1920x1080     60.00*+\n"
        )
        outputs = module.parse_xrandr_query(props_with_drm_slot)
        plan = module.build_layout_plan("external", outputs, (True, 1))
        self.assertEqual([t.name for t in plan.enabled], ["DP-2"])
        self.assertEqual(plan.disabled, ())

        # Even if DRM reports 0 and no internal panel exists, never emit an off-only plan.
        plan_zero = module.build_layout_plan("external", outputs, (True, 0))
        self.assertEqual(plan_zero.enabled, ())
        self.assertEqual(plan_zero.disabled, ())

    def test_ensure_providers_binds_hidden_reverse_prime_on_startup(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm_0ext",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            before_bind = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
            )
            commands: list[list[str]] = []
            bound_state = [False]

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv == ["xrandr", "--current", "--listproviders"]:
                    out = PROVIDERS_ALREADY_BOUND if bound_state[0] else PROVIDERS_REVERSE_PRIME_UNBOUND
                    return subprocess.CompletedProcess(argv, 0, out, "")
                if "--setprovideroutputsource" in argv:
                    bound_state[0] = True
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv == ["xrandr", "--current", "--query"]:
                    out = XRANDR_NVIDIA_DP_NO_MM_QUERY if bound_state[0] else before_bind
                    return subprocess.CompletedProcess(argv, 0, out, "")
                if argv == ["xrandr", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_WITH_EDID_PROPS, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                ensure_providers=True,
                drm_root=drm_0ext,
                pci_root=self.empty_pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "duplicate")
            self.assertIn(
                ["xrandr", "--current", "--setprovideroutputsource", "NVIDIA-G0", "modesetting"],
                commands,
            )
            self.assertIn(["xrandr", "--query"], commands)

    def test_decide_auto_mode_defaults_to_duplicate_and_preserves_manual_choices(self):
        outputs = module.parse_xrandr_query(XRANDR_REVERSE_PRIME_HDMI_1080P)
        topo = ("eDP-1", "HDMI-1-0")
        self.assertEqual(
            module.decide_auto_mode(outputs, (True, 1), None, is_init=True),
            ("duplicate", "auto"),
        )
        self.assertEqual(
            module.decide_auto_mode(
                outputs, (True, 1), module.SavedState(("eDP-1",), "laptop", "auto")
            ),
            ("duplicate", "auto"),
        )
        # Legacy auto-saved extend migrates to duplicate; explicit manual modes stay intact.
        self.assertEqual(
            module.decide_auto_mode(
                outputs, (True, 1), module.SavedState(topo, "extend", "auto")
            ),
            ("duplicate", "auto"),
        )
        for manual_mode in ("external", "laptop", "duplicate", "extend"):
            self.assertEqual(
                module.decide_auto_mode(
                    outputs, (True, 1), module.SavedState(topo, manual_mode, "manual")
                ),
                (manual_mode, "manual"),
            )

    def test_nvidia_journal_health_parser_detects_xid79_and_driver_reload_reset(self):
        ok_log = "Dec 14 10:21:02 host kernel: NVRM: loading NVIDIA UNIX x86_64 Kernel Module 580.196.07\n"
        self.assertTrue(module.parse_nvidia_journal_health(ok_log).healthy)

        xid79_log = (
            ok_log
            + "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, pid=1042, "
            "name=nvidia-modeset/, GPU has fallen off the bus.\n"
            + "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 154, "
            "GPU recovery action changed from 0x0 (None) to 0x1 (GPU Reset Required)\n"
        )
        faulted = module.parse_nvidia_journal_health(xid79_log)
        self.assertFalse(faulted.healthy)
        self.assertIn("Xid 79", faulted.reason)

        modeset_hang_log = (
            ok_log
            + "Dec 14 10:16:04 host kernel: nvidia-modeset: ERROR: GPU:0: "
            "Error while waiting for GPU progress: 0x0000c57d:0 2:0:4048:4040\n"
        )
        self.assertFalse(module.parse_nvidia_journal_health(modeset_hang_log).healthy)

        # A subsequent NVRM module load clears prior fault state.
        reloaded_log = xid79_log + ok_log
        self.assertTrue(module.parse_nvidia_journal_health(reloaded_log).healthy)

    def test_gpu_fault_circuit_breaker_blocks_nvidia_modeset_and_rescues_internal_panel(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            pci_root = _make_pci_tree(root / "pci", nvidia_control="auto")
            xid79_stdout = (
                "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, "
                "GPU has fallen off the bus.\n"
            )
            commands: list[list[str]] = []

            def fault_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 0, xid79_stdout, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_WITH_EDID_PROPS, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            # Manual 'external' raises GpuFaultError and never runs props, hardware probe, or modeset.
            with self.assertRaises(module.GpuFaultError):
                module.execute_action(
                    "external",
                    skip_hooks=True,
                    drm_root=drm_0ext,
                    pci_root=pci_root,
                    state_path=state_path,
                    runner=fault_runner,
                )
            self.assertNotIn(["xrandr", "--query"], commands)
            self.assertNotIn(["xrandr", "--current", "--props"], commands)
            self.assertFalse(any("--setprovideroutputsource" in c for c in commands))
            self.assertFalse(any("--output" in c and "DP-1-0" in c for c in commands))

            # If user was on external-only (eDP-1 off) when GPU faulted, 'laptop' rescues eDP-1
            # using --current (no XRRGetScreenResources probe) and never touches DP-1-0.
            external_only_cache = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected (normal) 344mm x 194mm\n"
                "   3840x2160     60.00 +\n"
                "DP-1-0 connected primary 3840x2160+0+0 (normal) 597mm x 336mm\n"
                "   3840x2160     60.00*+\n"
            )
            rescue_cmds: list[list[str]] = []

            def rescue_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                rescue_cmds.append(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 0, xid79_stdout, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, external_only_cache, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            plan, changed = module.execute_action(
                "laptop",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=rescue_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(plan.disabled, ())
            self.assertIn(
                [
                    "xrandr",
                    "--current",
                    "--output", "eDP-1", "--primary", "--mode", "3840x2160",
                    "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
                ],
                rescue_cmds,
            )
            self.assertNotIn(["xrandr", "--current", "--props"], rescue_cmds)
            self.assertFalse(any("--output" in c and "DP-1-0" in c for c in rescue_cmds))
            # Never touch power/control on a faulted GPU.
            self.assertEqual(
                (pci_root / "0000:01:00.0" / "power" / "control").read_text(encoding="utf-8").strip(),
                "auto",
            )

            # status --probe also refuses hardware probe and --props when GPU is faulted.
            status_cmds: list[list[str]] = []

            def status_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                status_cmds.append(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 0, xid79_stdout, "")
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_ALREADY_BOUND, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, external_only_cache, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            rc = module.cmd_status(
                probe=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=status_runner,
            )
            self.assertEqual(rc, 0)
            self.assertNotIn(["xrandr", "--query"], status_cmds)
            self.assertNotIn(["xrandr", "--listproviders"], status_cmds)
            self.assertNotIn(["xrandr", "--current", "--props"], status_cmds)

    def test_rtd3_hold_prevents_pme_thrashing_when_external_connected_but_disabled(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            pci_root = _make_pci_tree(root / "pci", nvidia_control="auto")
            ctrl_file = pci_root / "0000:01:00.0" / "power" / "control"
            audio_ctrl = pci_root / "0000:01:00.1" / "power" / "control"
            observed_ctrl_at_xrandr: list[str] = []

            extended_active = (
                "Screen 0: minimum 320 x 200, current 3840 x 4320, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+2160 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
                "DP-1-0 connected 3840x2160+0+0 (normal) 597mm x 336mm\n"
                "   3840x2160     60.00*+\n"
            )
            unplugged_laptop = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
                "DP-1-0 disconnected (normal)\n"
            )
            current_query = [extended_active]

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 1, "", "")
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_ALREADY_BOUND, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, current_query[0], "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv[0] == "xrandr" and "--output" in argv:
                    observed_ctrl_at_xrandr.append(ctrl_file.read_text(encoding="utf-8").strip())
                return subprocess.CompletedProcess(argv, 0, "", "")

            # 1. Switching to 'laptop' while DP-1-0 stays connected pins GPU power/control='on'
            #    BEFORE turning DP-1-0 off to prevent D3cold<->PME thrashing.
            plan, changed = module.execute_action(
                "laptop",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(observed_ctrl_at_xrandr, ["on"])
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")
            self.assertEqual(audio_ctrl.read_text(encoding="utf-8").strip(), "auto")

            # 2. Switching back to 'external' keeps power/control='on' while DP-1-0 is physically
            #    attached so DPMS / Thunderbolt reset / unplug races never drop the dGPU to D3cold.
            current_query[0] = XRANDR_NVIDIA_DP_NO_MM_QUERY
            def ext_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_WITH_EDID_PROPS, "")
                return fake_runner(argv, timeout=timeout, check=check)

            plan, changed = module.execute_action(
                "external",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=ext_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")

            # 3. Unplugging DP-1-0 in intel layout releases power/control back to 'auto' (~0W D3cold).
            current_query[0] = unplugged_laptop
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertFalse(changed)
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "auto")

    def test_rtd3_hold_stays_on_when_modeset_fails_with_attached_external(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            pci_root = _make_pci_tree(root / "pci", nvidia_control="auto")
            ctrl_file = pci_root / "0000:01:00.0" / "power" / "control"
            extended_active = (
                "Screen 0: minimum 320 x 200, current 3840 x 4320, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+2160 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
                "DP-1-0 connected 3840x2160+0+0 (normal) 597mm x 336mm\n"
                "   3840x2160     60.00*+\n"
            )

            def failing_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 1, "", "")
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_ALREADY_BOUND, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, extended_active, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv[0] == "xrandr" and "--output" in argv:
                    return subprocess.CompletedProcess(argv, 1, "", "Configure crtc failed")
                return subprocess.CompletedProcess(argv, 0, "", "")

            with self.assertRaises(module.LayoutApplyError):
                module.execute_action(
                    "laptop",
                    skip_hooks=True,
                    drm_root=drm_0ext,
                    pci_root=pci_root,
                    state_path=state_path,
                    runner=failing_runner,
                )
            # Failed transition with an external monitor still attached (and possibly torn
            # down during retry) must keep power/control='on' to avoid D3cold/PME thrashing.
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")

    def test_rtd3_hold_stays_on_in_nvidia_primary_layout_even_when_unplugged(self):
        providers_nvidia_primary = (
            "Providers: number : 2\n"
            "Provider 0: id: 0x1b7 cap: 0x1, Source Output crtcs: 4 outputs: 3 "
            "associated providers: 1 name:NVIDIA-0\n"
            "Provider 1: id: 0x42 cap: 0xf, Source Output, Sink Output, Source Offload, "
            "Sink Offload crtcs: 3 outputs: 1 associated providers: 1 name:modesetting\n"
        )
        nv_duplicate = (
            "Screen 0: minimum 8 x 8, current 3840 x 2160, maximum 32767 x 32767\n"
            "DP-1 connected primary 3840x2160+0+0 (normal) 697mm x 392mm\n"
            "   3840x2160     60.00*+\n"
            "eDP-1-1 connected 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
        )
        nv_unplugged = (
            "Screen 0: minimum 8 x 8, current 3840 x 2160, maximum 32767 x 32767\n"
            "DP-1 disconnected (normal)\n"
            "eDP-1-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
        )

        self.assertTrue(
            module.detect_nvidia_primary_layout(
                module.parse_providers(providers_nvidia_primary), []
            )
        )
        self.assertFalse(
            module.detect_nvidia_primary_layout(
                module.parse_providers(PROVIDERS_ALREADY_BOUND), []
            )
        )
        self.assertTrue(
            module.detect_nvidia_primary_layout(
                None, module.parse_xrandr_query(nv_unplugged)
            )
        )

        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            pci_root = _make_pci_tree(root / "pci", nvidia_control="auto")
            ctrl_file = pci_root / "0000:01:00.0" / "power" / "control"
            current_query = [nv_duplicate]
            commands: list[list[str]] = []

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, providers_nvidia_primary, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, current_query[0], "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, "", "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            # 1. ServerLayout 'nvidia' with DP-1 active still pins power/control='on'.
            module.execute_action(
                "init",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")

            # 2. After unplugging DP-1, auto-reconcile in ServerLayout 'nvidia' (eDP-1-1)
            #    must KEEP power/control='on' without calling --listproviders.
            commands.clear()
            ctrl_file.write_text("auto\n", encoding="utf-8")
            current_query[0] = nv_unplugged
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertFalse(changed)
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")
            self.assertNotIn(["xrandr", "--current", "--listproviders"], commands)

            # 3. Even when FailureTracker short-circuits (should_skip=True), nvidia primary
            #    layout still pins power/control='on'.
            ctrl_file.write_text("auto\n", encoding="utf-8")
            module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                should_skip=lambda _topo: True,
                runner=fake_runner,
            )
            self.assertEqual(ctrl_file.read_text(encoding="utf-8").strip(), "on")

    def test_gpu_health_unknown_and_vanished_pci_with_loaded_module(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            pci_root = _make_pci_tree(root / "pci")
            fake_mod = root / "sys_module_nvidia"
            fake_mod.mkdir()

            # Unreadable journal reports unknown, not ok.
            unreadable = module.check_nvidia_gpu_health(
                pci_root=pci_root,
                nvidia_module_dir=fake_mod,
                runner=lambda argv, **kw: subprocess.CompletedProcess(
                    argv, 1, "", "No journal files were opened due to insufficient permissions."
                ),
                which=lambda name: "/usr/bin/journalctl" if name == "journalctl" else None,
            )
            self.assertEqual(unreadable.status, "unknown")
            self.assertTrue(unreadable.healthy)

            # Even if PCI device vanished from sysfs, loaded nvidia module still checks journalctl.
            xid79 = "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, GPU has fallen off the bus.\n"
            vanished = module.check_nvidia_gpu_health(
                pci_root=self.empty_pci_root,
                nvidia_module_dir=fake_mod,
                runner=lambda argv, **kw: subprocess.CompletedProcess(argv, 0, xid79, ""),
                which=lambda name: "/usr/bin/journalctl" if name == "journalctl" else None,
            )
            self.assertEqual(vanished.status, "faulted")
            self.assertFalse(vanished.healthy)

    def test_gpu_health_rechecks_after_hardware_probe_before_modeset(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            state_path = root / "state.json"
            drm_0ext = _make_drm_tree(
                root / "drm",
                {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"},
            )
            pci_root = _make_pci_tree(root / "pci")
            cached_only_laptop = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
                "   3840x2160     60.00*+\n"
                "DP-1-0 disconnected (normal)\n"
            )
            probed = [False]
            commands: list[list[str]] = []

            def probe_fault_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv[0] == "journalctl":
                    if probed[0]:
                        return subprocess.CompletedProcess(
                            argv,
                            0,
                            "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, GPU has fallen off the bus.\n",
                            "",
                        )
                    return subprocess.CompletedProcess(argv, 1, "", "")
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_ALREADY_BOUND, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, cached_only_laptop, "")
                if argv == ["xrandr", "--query"]:
                    probed[0] = True
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            with self.assertRaises(module.GpuFaultError):
                module.execute_action(
                    "external",
                    skip_hooks=True,
                    drm_root=drm_0ext,
                    pci_root=pci_root,
                    state_path=state_path,
                    runner=probe_fault_runner,
                )
            self.assertIn(["xrandr", "--query"], commands)
            # Xid 79 during probe was caught before --props and before modeset.
            self.assertNotIn(["xrandr", "--current", "--props"], commands)
            self.assertFalse(any("--output" in c and "DP-1-0" in c for c in commands))

            # Even if a probe faults the GPU and returns only eDP-1 (internal-only plan),
            # the post-probe health refresh still catches it and uses --current for eDP-1.
            e_off = (
                "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
                "eDP-1 connected (normal) 344mm x 194mm\n"
                "   3840x2160     60.00 +\n"
            )
            probed2 = [False]
            cmds2: list[list[str]] = []

            def probe_internal_only_fault(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                cmds2.append(argv)
                if argv[0] == "journalctl":
                    if probed2[0]:
                        return subprocess.CompletedProcess(
                            argv,
                            0,
                            "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, GPU has fallen off the bus.\n",
                            "",
                        )
                    return subprocess.CompletedProcess(argv, 1, "", "")
                if argv == ["xrandr", "--current", "--listproviders"]:
                    return subprocess.CompletedProcess(argv, 0, PROVIDERS_REVERSE_PRIME_UNBOUND, "")
                if "--setprovideroutputsource" in argv:
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, e_off, "")
                if argv == ["xrandr", "--query"]:
                    probed2[0] = True
                    return subprocess.CompletedProcess(argv, 0, e_off, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            plan2, changed2 = module.execute_action(
                "init",
                skip_hooks=True,
                drm_root=drm_0ext,
                pci_root=pci_root,
                state_path=state_path,
                runner=probe_internal_only_fault,
            )
            self.assertTrue(changed2)
            self.assertEqual(plan2.effective_mode, "laptop")
            self.assertIn(
                [
                    "xrandr",
                    "--current",
                    "--output", "eDP-1", "--primary", "--mode", "3840x2160",
                    "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
                ],
                cmds2,
            )

    def test_duplicate_same_resolution_mirrors_at_origin_without_scaling(self):
        outputs = module.parse_xrandr_query(XRANDR_NVIDIA_DP_WITH_EDID_PROPS)
        plan = module.build_layout_plan("duplicate", outputs, (True, 1))
        self.assertEqual(plan.effective_mode, "duplicate")
        self.assertEqual(len(plan.enabled), 2)
        self.assertEqual(plan.enabled[0].name, "eDP-1")
        self.assertEqual((plan.enabled[0].x, plan.enabled[0].y), (0, 0))
        self.assertTrue(plan.enabled[0].primary)
        self.assertIsNone(plan.enabled[0].scale_from)

        self.assertEqual(plan.enabled[1].name, "DP-1-0")
        self.assertEqual((plan.enabled[1].x, plan.enabled[1].y), (0, 0))
        self.assertFalse(plan.enabled[1].primary)
        self.assertIsNone(plan.enabled[1].scale_from)

        self.assertEqual(
            module.build_xrandr_args(plan),
            [
                "xrandr",
                "--output", "eDP-1", "--primary", "--mode", "3840x2160",
                "--rate", "60.00", "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
                "--output", "DP-1-0", "--mode", "3840x2160",
                "--rate", "60.00", "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
            ],
        )

    def test_duplicate_mismatched_resolution_uses_scale_from_and_resets_scale_on_exit(self):
        outputs = module.parse_xrandr_query(XRANDR_REVERSE_PRIME_HDMI_1080P)
        plan = module.build_layout_plan("duplicate", outputs, (True, 1))
        self.assertEqual(plan.effective_mode, "duplicate")
        by_name = {t.name: t for t in plan.enabled}
        self.assertEqual((by_name["eDP-1"].x, by_name["eDP-1"].y), (0, 0))
        self.assertIsNone(by_name["eDP-1"].scale_from)
        self.assertEqual((by_name["HDMI-1-0"].x, by_name["HDMI-1-0"].y), (0, 0))
        self.assertEqual(by_name["HDMI-1-0"].mode.name, "1920x1080")
        self.assertEqual(by_name["HDMI-1-0"].scale_from, (3840, 2160))
        self.assertEqual(
            module.build_xrandr_args(plan),
            [
                "xrandr",
                "--output", "eDP-1", "--primary", "--mode", "3840x2160",
                "--rate", "60.00", "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
                "--output", "HDMI-1-0", "--mode", "1920x1080",
                "--rate", "60.00", "--scale-from", "3840x2160",
                "--pos", "0x0", "--rotate", "normal",
            ],
        )

        # Once scaled to 3840x2160+0+0, layout_matches_current sees duplicate as already applied.
        mirrored_now = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "HDMI-1-0 connected 3840x2160+0+0 (normal) 527mm x 296mm\n"
            "   1920x1080     60.00*+\n"
        )
        cur_outputs = module.parse_xrandr_query(mirrored_now)
        self.assertTrue(module.layout_matches_current(plan, cur_outputs))

        # Switching away from scaled duplicate to native 'external' resets CRTC scale to 1x1.
        ext_plan = module.build_layout_plan("external", cur_outputs, (True, 1))
        self.assertFalse(module.layout_matches_current(ext_plan, cur_outputs))
        calls: list[list[str]] = []

        def fake_runner(argv, *, timeout=10.0, check=True):
            calls.append(list(argv))
            return subprocess.CompletedProcess(argv, 0, "", "")

        changed = module.apply_layout_plan(ext_plan, cur_outputs, runner=fake_runner)
        self.assertTrue(changed)
        self.assertEqual(
            calls[0],
            [
                "xrandr",
                "--output", "eDP-1", "--off",
                "--output", "HDMI-1-0", "--primary", "--mode", "1920x1080",
                "--scale", "1x1",
                "--pos", "0x0", "--rotate", "normal",
            ],
        )

    def test_duplicate_16_10_internal_with_16_9_4k_external_uses_shared_4k_mode_without_scaling(self):
        p1_gen6_dual = (
            "Screen 0: minimum 320 x 200, current 3840 x 2400, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2400+0+0 (normal) 344mm x 215mm\n"
            "   3840x2400     60.00*+\n"
            "   3840x2160     60.00\n"
            "   1920x1080     60.00\n"
            "DP-1-1 connected 3840x2400+0+0 (normal) 698mm x 393mm\n"
            "   3840x2160     60.00*+  29.98\n"
            "   1920x1080     60.00\n"
        )
        outputs = module.parse_xrandr_query(p1_gen6_dual)
        plan = module.build_layout_plan("duplicate", outputs, (True, 1))
        self.assertEqual(plan.effective_mode, "duplicate")
        by_name = {t.name: t for t in plan.enabled}
        self.assertEqual(by_name["eDP-1"].mode.name, "3840x2160")
        self.assertIsNone(by_name["eDP-1"].scale_from)
        self.assertEqual(by_name["DP-1-1"].mode.name, "3840x2160")
        self.assertIsNone(by_name["DP-1-1"].scale_from)
        # Current state has stale anisotropic 3840x2400 scaling on DP-1-1, so must re-apply.
        self.assertFalse(module.layout_matches_current(plan, outputs))
        self.assertEqual(
            module.build_xrandr_args(plan),
            [
                "xrandr",
                "--output", "eDP-1", "--primary", "--mode", "3840x2160",
                "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
                "--output", "DP-1-1", "--mode", "3840x2160",
                "--rate", "60.00", "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
            ],
        )

        # Once both run native 3840x2160+0+0, layout_matches_current reports converged.
        converged = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 215mm\n"
            "   3840x2400     60.00 +\n"
            "   3840x2160     60.00*\n"
            "DP-1-1 connected 3840x2160+0+0 (normal) 698mm x 393mm\n"
            "   3840x2160     60.00*+  29.98\n"
        )
        self.assertTrue(module.layout_matches_current(plan, module.parse_xrandr_query(converged)))

        # Switching back to laptop mode restores full native 3840x2400 on eDP-1.
        laptop_plan = module.build_layout_plan("laptop", module.parse_xrandr_query(converged), (True, 0))
        self.assertEqual(laptop_plan.enabled[0].name, "eDP-1")
        self.assertEqual(laptop_plan.enabled[0].mode.name, "3840x2400")

    def test_duplicate_falls_back_to_laptop_without_external_and_blocks_on_gpu_fault(self):
        only_internal = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
        )
        outputs = module.parse_xrandr_query(only_internal)
        plan = module.build_layout_plan("duplicate", outputs, (True, 0))
        self.assertEqual(plan.effective_mode, "laptop")
        self.assertEqual([t.name for t in plan.enabled], ["eDP-1"])

        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            drm = _make_drm_tree(root / "drm", {"card1-eDP-1": "connected", "card0-DP-1": "disconnected"})
            pci = _make_pci_tree(root / "pci")
            xid79 = "Dec 14 10:00:41 host kernel: NVRM: Xid (PCI:0000:01:00): 79, GPU has fallen off the bus.\n"

            def fault_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 0, xid79, "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            with self.assertRaises(module.GpuFaultError):
                module.execute_action(
                    "duplicate",
                    skip_hooks=True,
                    drm_root=drm,
                    pci_root=pci,
                    state_path=root / "state.json",
                    runner=fault_runner,
                )

    def test_swapping_monitor_on_same_port_changes_edid_topology_and_auto_duplicates(self):
        # Build two valid 128-byte EDIDs with distinct serial bytes and valid checksums.
        def make_edid_hex(serial_byte: int) -> str:
            block = bytearray(128)
            block[0:8] = bytes.fromhex("00ffffffffffff00")
            block[12] = serial_byte
            block[127] = (-sum(block[:127])) % 256
            return block.hex()

        edid_old = make_edid_hex(0x11)
        edid_new = make_edid_hex(0x22)
        props_old = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "DP-1-1 connected (normal)\n"
            "\tEDID: \n"
            f"\t\t{edid_old[:64]}\n\t\t{edid_old[64:128]}\n"
            f"\t\t{edid_old[128:192]}\n\t\t{edid_old[192:256]}\n"
            "\tnon-desktop: 0 \n"
            "   1920x1080     60.00 +\n"
        )
        props_new = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "DP-1-1 connected (normal)\n"
            "\tEDID: \n"
            f"\t\t{edid_new[:64]}\n\t\t{edid_new[64:128]}\n"
            f"\t\t{edid_new[128:192]}\n\t\t{edid_new[192:256]}\n"
            "\tnon-desktop: 0 \n"
            "   3840x2160     60.00 +\n"
        )
        out_old = module.parse_xrandr_query(props_old)
        out_new = module.parse_xrandr_query(props_new)
        topo_old = module.topology_signature(out_old, (True, 0))
        topo_new = module.topology_signature(out_new, (True, 0))
        self.assertNotEqual(topo_old, topo_new)
        self.assertEqual(topo_old[0], "eDP-1")
        self.assertTrue(topo_old[1].startswith("DP-1-1:"))
        self.assertTrue(topo_new[1].startswith("DP-1-1:"))

        saved_manual_laptop = module.SavedState(topo_old, "laptop", "manual")
        # Same physical monitor keeps manual laptop preference.
        self.assertEqual(
            module.decide_auto_mode(out_old, (True, 0), saved_manual_laptop),
            ("laptop", "manual"),
        )
        # Swapping to a different monitor on the SAME DP-1-1 port auto-duplicates.
        self.assertEqual(
            module.decide_auto_mode(out_new, (True, 0), saved_manual_laptop),
            ("duplicate", "auto"),
        )

    def test_duplicate_fallback_tears_down_external_crtc_without_blanking_internal(self):
        outputs = module.parse_xrandr_query(XRANDR_NVIDIA_DP_WITH_EDID_PROPS)
        plan = module.build_layout_plan("duplicate", outputs, (True, 0))
        self.assertEqual(plan.disabled, ())
        calls: list[list[str]] = []

        def flaky_runner(argv, *, timeout=10.0, check=True):
            argv = list(argv)
            calls.append(argv)
            if len(calls) == 1:
                return subprocess.CompletedProcess(argv, 1, "", "xrandr: Configure crtc 3 failed")
            return subprocess.CompletedProcess(argv, 0, "", "")

        changed = module.apply_layout_plan(plan, outputs, runner=flaky_runner)
        self.assertTrue(changed)
        self.assertEqual(len(calls), 3)
        self.assertIn("--scale", calls[0])
        # Step 1 tears down ONLY DP-1-0 (never eDP-1) before retrying duplicate.
        self.assertEqual(calls[1], ["xrandr", "--output", "DP-1-0", "--off"])
        self.assertEqual(calls[2], calls[0])

    def test_layout_matches_current_rejects_mismatched_active_mode_or_refresh_rate(self):
        # A 4K monitor currently running at 29.98Hz must not satisfy a 60Hz target.
        running_30hz = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "DP-1-1 connected 3840x2160+0+0 (normal) 698mm x 393mm\n"
            "   3840x2160     60.00 +  29.98*\n"
        )
        outputs = module.parse_xrandr_query(running_30hz)
        plan = module.build_layout_plan("duplicate", outputs, (True, 1))
        self.assertFalse(module.layout_matches_current(plan, outputs))
        argv = module.build_xrandr_args(plan)
        self.assertIn("--rate", argv)
        self.assertEqual(argv[argv.index("--rate") + 1], "60.00")

        # Matching 60Hz on a multi-rate line satisfies layout_matches_current.
        running_60hz = running_30hz.replace("60.00 +  29.98*", "60.00*+  29.98")
        self.assertTrue(
            module.layout_matches_current(plan, module.parse_xrandr_query(running_60hz))
        )

        # A 1080p mode scaled 2x to 3840x2160+0+0 must not satisfy a native 3840x2160 target.
        scaled_1080p = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "DP-1-1 connected 3840x2160+0+0 (normal) 698mm x 393mm\n"
            "   3840x2160     60.00 +\n"
            "   1920x1080     60.00*\n"
        )
        scaled_outputs = module.parse_xrandr_query(scaled_1080p)
        native_plan = module.build_layout_plan("duplicate", scaled_outputs, (True, 1))
        self.assertFalse(module.layout_matches_current(native_plan, scaled_outputs))

    def test_recovery_falls_back_to_internal_only_when_external_restore_fails(self):
        # Both eDP-1 and DP-1-1 were active; switching to 'external' fails AND restoring
        # both together fails because DP-1-1's CRTC is wedged -> must rescue eDP-1 alone.
        dual_active = (
            "Screen 0: minimum 320 x 200, current 3840 x 2160, maximum 16384 x 16384\n"
            "eDP-1 connected primary 3840x2160+0+0 (normal) 344mm x 194mm\n"
            "   3840x2160     60.00*+\n"
            "DP-1-1 connected 3840x2160+0+0 (normal) 698mm x 393mm\n"
            "   3840x2160     60.00*+\n"
        )
        outputs = module.parse_xrandr_query(dual_active)
        plan = module.build_layout_plan("external", outputs, (True, 1))
        calls: list[list[str]] = []

        def broken_dp_runner(argv, *, timeout=10.0, check=True):
            argv = list(argv)
            calls.append(argv)
            if "DP-1-1" in argv and "--mode" in argv:
                return subprocess.CompletedProcess(argv, 1, "", "Configure crtc 3 failed")
            return subprocess.CompletedProcess(argv, 0, "", "")

        with self.assertRaises(module.LayoutApplyError) as ctx:
            module.apply_layout_plan(plan, outputs, runner=broken_dp_runner)

        self.assertTrue(ctx.exception.mutated)
        self.assertIn("rescued internal panel", str(ctx.exception))
        # Final call must enable ONLY eDP-1 (never leaving all displays black).
        self.assertEqual(
            calls[-1],
            [
                "xrandr",
                "--output", "eDP-1", "--primary", "--mode", "3840x2160",
                "--scale", "1x1", "--pos", "0x0", "--rotate", "normal",
            ],
        )

    def test_execute_action_should_skip_short_circuits_before_provider_or_hardware_probe(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = pathlib.Path(tmp)
            drm = _make_drm_tree(root / "drm", {"card1-eDP-1": "connected", "card0-DP-1": "connected"})
            commands: list[list[str]] = []

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                commands.append(argv)
                if argv[0] == "journalctl":
                    return subprocess.CompletedProcess(argv, 0, "", "")
                if argv == ["xrandr", "--current", "--query"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_NO_MM_QUERY, "")
                if argv == ["xrandr", "--current", "--props"]:
                    return subprocess.CompletedProcess(argv, 0, XRANDR_NVIDIA_DP_WITH_EDID_PROPS, "")
                raise AssertionError(f"unexpected command after should_skip: {argv}")

            seen_topos: list[tuple[str, ...]] = []

            def skip_all(topo: tuple[str, ...]) -> bool:
                seen_topos.append(topo)
                return True

            _plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                ensure_providers=True,
                probe=True,
                drm_root=drm,
                pci_root=self.empty_pci_root,
                state_path=root / "state.json",
                should_skip=skip_all,
                runner=fake_runner,
            )
            self.assertFalse(changed)
            self.assertEqual(len(seen_topos), 1)
            self.assertTrue(seen_topos[0][1].startswith("DP-1-0:"))
            self.assertNotIn(["xrandr", "--current", "--listproviders"], commands)
            self.assertNotIn(["xrandr", "--query"], commands)

    def test_failure_tracker_backs_off_trips_and_resets_on_topology_change_or_resume(self):
        tracker = module.FailureTracker(backoff_secs=(5.0, 15.0))
        topo_a = ("eDP-1", "DP-1-1:aaaaaaaaaaaa")
        topo_b = ("eDP-1", "DP-1-1:bbbbbbbbbbbb")

        self.assertFalse(tracker.should_skip(topo_a, "randr", 10.0))
        # Failure 1 -> 5s backoff.
        self.assertFalse(tracker.record_failure(topo_a, 10.0))
        self.assertTrue(tracker.should_skip(topo_a, "randr", 12.0))
        self.assertFalse(tracker.should_skip(topo_a, "randr", 15.0))
        # Resume and topology change are never suppressed.
        self.assertFalse(tracker.should_skip(topo_a, "resume", 12.0))
        self.assertFalse(tracker.should_skip(topo_b, "randr", 12.0))

        # Failure 2 -> 15s backoff; Failure 3 -> circuit trips and returns True once.
        self.assertFalse(tracker.record_failure(topo_a, 15.0))
        self.assertTrue(tracker.record_failure(topo_a, 30.0))
        self.assertTrue(tracker.tripped)
        self.assertFalse(tracker.record_failure(topo_a, 100.0))
        self.assertTrue(tracker.should_skip(topo_a, "randr", 9999.0))
        self.assertFalse(tracker.should_skip(topo_b, "randr", 9999.0))
        self.assertFalse(tracker.should_skip(topo_a, "resume", 9999.0))

        # Success resets completely.
        tracker.record_success()
        self.assertFalse(tracker.tripped)
        self.assertFalse(tracker.should_skip(topo_a, "randr", 9999.0))

    def test_xorg_dbus_nudge_resolves_pid_and_emits_unicast_signal(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_dir = pathlib.Path(tmp)
            (tmp_dir / ".X0-lock").write_text("      1961\n", encoding="utf-8")
            self.assertEqual(module.read_xorg_lock_pid(":0", tmp_dir=tmp_dir), 1961)
            self.assertEqual(module.read_xorg_lock_pid(":0.0", tmp_dir=tmp_dir), 1961)
            self.assertIsNone(module.read_xorg_lock_pid(":9", tmp_dir=tmp_dir))
            self.assertIsNone(module.read_xorg_lock_pid("remote:0", tmp_dir=tmp_dir))

            busctl_list = (
                ":1.5                         1064 systemd-logind  root             :1.5          systemd-logind.service    -       -\n"
                ":1.28                        1961 Xorg            amos             :1.28         session-1.scope           1       -\n"
                ":1.99                        9999 Xorg            other            :1.99         session-2.scope           2       -\n"
                "org.freedesktop.login1       1064 systemd-logind  root             :1.5          systemd-logind.service    -       -\n"
            )
            self.assertEqual(
                module.parse_xorg_dbus_names(busctl_list, target_pid=1961),
                [":1.28"],
            )
            self.assertEqual(
                module.parse_xorg_dbus_names(busctl_list, target_pid=None, target_user="amos"),
                [":1.28"],
            )

            calls: list[list[str]] = []

            def fake_runner(argv, *, timeout=10.0, check=True):
                argv = list(argv)
                calls.append(argv)
                if "list" in argv:
                    return subprocess.CompletedProcess(argv, 0, busctl_list, "")
                return subprocess.CompletedProcess(argv, 0, "", "")

            nudged = module.nudge_xorg_dbus(
                display=":0",
                tmp_dir=tmp_dir,
                which=lambda name: "/usr/bin/busctl" if name == "busctl" else None,
                runner=fake_runner,
            )
            self.assertEqual(nudged, [":1.28"])
            self.assertEqual(
                calls[-1],
                [
                    "/usr/bin/busctl",
                    "--system",
                    "--destination=:1.28",
                    "emit",
                    "/",
                    "com.local.XorgResume",
                    "Wakeup",
                ],
            )

    def test_xorg_resume_nudger_schedule_and_stuck_vt_retry(self):
        nudger = module.XorgResumeNudger()
        self.assertIsNone(nudger.next_deadline)
        self.assertFalse(nudger.pop_due(100.0))

        nudger.arm("resume", 100.0)
        self.assertAlmostEqual(nudger.next_deadline, 100.3)
        self.assertFalse(nudger.pop_due(100.2))
        self.assertTrue(nudger.pop_due(100.3))
        self.assertAlmostEqual(nudger.next_deadline, 101.0)
        self.assertTrue(nudger.pop_due(102.0))
        self.assertIsNone(nudger.next_deadline)

        # If XFree86_has_VT is still 0 inside the retry window, schedule another nudge.
        nudger.record_result(0, 102.0)
        self.assertAlmostEqual(nudger.next_deadline, 103.0)
        self.assertTrue(nudger.pop_due(103.0))

        # Once XFree86_has_VT recovers to 1, stop retrying.
        nudger.record_result(1, 103.0)
        self.assertIsNone(nudger.next_deadline)

        # Past the retry window, stop even if still 0.
        nudger.record_result(0, 111.0)
        self.assertIsNone(nudger.next_deadline)


if __name__ == "__main__":
    unittest.main()
