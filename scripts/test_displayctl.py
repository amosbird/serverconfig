#!/usr/bin/env python3

import importlib.machinery
import importlib.util
import pathlib
import subprocess
import sys
import tempfile
import unittest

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


def _make_drm_tree(base: pathlib.Path, connectors: dict[str, str]) -> pathlib.Path:
    for name, status in connectors.items():
        cdir = base / name
        cdir.mkdir(parents=True, exist_ok=True)
        (cdir / "status").write_text(status + "\n", encoding="utf-8")
    return base


class DisplayCtlTest(unittest.TestCase):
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
                    "--pos", "0x0", "--rotate", "normal",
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

            # 1. Plugging in HDMI-1-0 binds Reverse PRIME and auto-extends.
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_1ext,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "extend")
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
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "laptop")
            self.assertEqual(plan.disabled, ("HDMI-1-0",))

            # 5. Re-plugging HDMI-1-0 changes topology and auto-extends again.
            current_query[0] = XRANDR_REVERSE_PRIME_HDMI_1080P
            plan, changed = module.execute_action(
                "auto",
                skip_hooks=True,
                drm_root=drm_1ext,
                state_path=state_path,
                runner=fake_runner,
            )
            self.assertTrue(changed)
            self.assertEqual(plan.effective_mode, "extend")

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
        self.assertIn('Screen 0 "intel"', active_lines)
        self.assertIn('Inactive "nvidia"', active_lines)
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

        pm_rules = (ROOT / "udev/rules.d/80-nvidia-pm.rules").read_text(encoding="utf-8")
        self.assertIn('KERNEL=="0000:00:01.0"', pm_rules)
        self.assertIn('ATTR{vendor}=="0x10de"', pm_rules)
        self.assertIn('ATTR{power/control}="auto"', pm_rules)
        self.assertIn('ACTION=="unbind"', pm_rules)
        self.assertIn('ATTR{power/control}="on"', pm_rules)

        tlp_conf = (ROOT / "tlp/tlp.conf").read_text(encoding="utf-8")
        tlp_active = "\n".join(
            line for line in tlp_conf.splitlines() if not line.lstrip().startswith("#")
        )
        self.assertIn('RUNTIME_PM_DENYLIST="00:01.0 01:00.0 01:00.1"', tlp_active)
        self.assertNotIn("RUNTIME_PM_ENABLE", tlp_active)
        self.assertNotIn("PCIE_ASPM_ON_BAT=powersupersave", tlp_active)

        unit = (ROOT / "systemd/display-watcher.service").read_text(encoding="utf-8")
        self.assertIn("/home/amos/scripts/displayctl watch", unit)
        self.assertIn("PATH=/home/amos/scripts:", unit)

        restore = (ROOT / "restore.sh").read_text(encoding="utf-8")
        self.assertIn("display-watcher.service", restore)
        self.assertIn("xorg/10-nvidia-prime.conf", restore)
        self.assertIn("modprobe.d/nvidia-rtd3.conf", restore)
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
            ("scripts/moveinsert", "displayctl extend"),
        ]:
            body = (ROOT / script_name).read_text(encoding="utf-8")
            self.assertIn(subcmd, body)


if __name__ == "__main__":
    unittest.main()
