#!/usr/bin/env python3
"""Offline unit tests for tools/fcitx5-popup-pos and scripts/fcitx5 wrapper."""

import os
import pathlib
import stat
import subprocess
import tempfile
import unittest


ROOT = pathlib.Path(__file__).resolve().parents[1]
TOOL_DIR = ROOT / "tools" / "fcitx5-popup-pos"
SRC_C = TOOL_DIR / "fcitx5_popup_pos.c"
WRAPPER = ROOT / "scripts" / "fcitx5"


C_TEST_HARNESS = r"""
#define FCITX5_POPUP_POS_UNIT_TEST
#include "fcitx5_popup_pos.c"
#include <assert.h>

static void expect_pos(
    const Fcitx5ScreenRect *screens,
    int screen_count,
    Fcitx5CursorRect cursor,
    int32_t popup_w,
    int32_t popup_h,
    Fcitx5PopupMargins margins,
    bool expect_ok,
    int32_t exp_x,
    int32_t exp_y
) {
    int32_t x = -99999, y = -99999;
    bool ok = fcitx5_compute_popup_pos(
        screens, screen_count, cursor, popup_w, popup_h, margins, &x, &y
    );
    assert(ok == expect_ok);
    if (expect_ok) {
        if (x != exp_x || y != exp_y) {
            fprintf(
                stderr,
                "FAIL cursor=(%d,%d,%d,%d) popup=%dx%d got=(%d,%d) expected=(%d,%d)\n",
                cursor.x1, cursor.y1, cursor.x2, cursor.y2,
                popup_w, popup_h, x, y, exp_x, exp_y
            );
            assert(x == exp_x && y == exp_y);
        }
    }
}

int main(void) {
    const Fcitx5PopupMargins auto_m = { -1, -1, -1 };
    const Fcitx5ScreenRect uhd = { 0, 0, 3840, 2160 };
    const Fcitx5ScreenRect fhd = { 0, 0, 1920, 1080 };

    /* 1. Empty cursor rect -> passthrough (false). */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){0, 0, 0, 0}, 480, 148, auto_m, false, 0, 0);

    /* 2. Invalid popup size or empty screens -> passthrough. */
    expect_pos(&uhd, 0, (Fcitx5CursorRect){100, 100, 102, 140}, 480, 148, auto_m, false, 0, 0);
    expect_pos(&uhd, 1, (Fcitx5CursorRect){100, 100, 102, 140}, 0, 148, auto_m, false, 0, 0);

    /* 3. Middle of 4K screen: stays directly below cursor, aligned to cursor.x1. */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){1200, 900, 1202, 940}, 480, 148, auto_m, true, 1200, 940);

    /* 4. 4K bottom boundary (dock=80 -> work_bottom=2080, bottom_margin=120 -> safe_bottom=1960):
     *    Exact threshold below_y + 148 == 1960 stays below. */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){1000, 1772, 1002, 1812}, 480, 148, auto_m, true, 1000, 1812);

    /* 5. 1px past threshold (below_y + 148 == 1961 > 1960) -> flips cleanly above cursor! */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){1000, 1773, 1002, 1813}, 480, 148, auto_m, true, 1000, 1773 - 148);

    /* 6. Very bottom line right above dock (y1=2030, y2=2070) -> flips right above cursor
     *    at y=1882 with zero gap and zero dock overlap. */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){1000, 2030, 1002, 2070}, 480, 148, auto_m, true, 1000, 1882);

    /* 7. 4K right boundary (right_margin=120 -> safe_right=3720):
     *    Exact threshold 3240 + 480 == 3720 stays at 3240. */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){3240, 500, 3242, 540}, 480, 148, auto_m, true, 3240, 540);

    /* 8. 1px past right threshold (3241 + 480 == 3721 > 3720) -> retreats left to 3240. */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){3241, 500, 3243, 540}, 480, 148, auto_m, true, 3240, 540);

    /* 9. Bottom-right corner: retreats BOTH up above cursor and left inside right margin. */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){3600, 1950, 3602, 1990}, 670, 148, auto_m, true, 3720 - 670, 1950 - 148);

    /* 10. 1080p screen (1x scale): dock=40 -> work_bottom=1040, bmargin=60 -> safe_bottom=980,
     *     rmargin=60 -> safe_right=1860. */
    expect_pos(&fhd, 1, (Fcitx5CursorRect){500, 880, 502, 900}, 300, 80, auto_m, true, 500, 900);
    expect_pos(&fhd, 1, (Fcitx5CursorRect){500, 881, 502, 901}, 300, 80, auto_m, true, 500, 881 - 80);
    expect_pos(&fhd, 1, (Fcitx5CursorRect){1600, 400, 1602, 420}, 300, 80, auto_m, true, 1860 - 300, 420);

    /* 11. Multi-monitor (4K left + 1080p right): picks nearest screen and scales per monitor. */
    const Fcitx5ScreenRect dual[2] = {
        { 0, 0, 3840, 2160 },
        { 3840, 0, 1920, 1080 },
    };
    expect_pos(dual, 2, (Fcitx5CursorRect){3840 + 1600, 900, 3840 + 1602, 920}, 300, 80, auto_m,
               true, 3840 + 1860 - 300, 900 - 80);

    /* 12. Zero-height XIM cursor (y1 == y2): uses 10*scale below / 40*scale above. */
    expect_pos(&uhd, 1, (Fcitx5CursorRect){800, 1000, 800, 1000}, 480, 148, auto_m, true, 800, 1020);
    expect_pos(&uhd, 1, (Fcitx5CursorRect){800, 1900, 800, 1900}, 480, 148, auto_m, true, 800, 1900 - 148 - 80);

    /* 13. Pathological tall popup near top of screen: does not cover top cursor when
     *     more space exists below than above (stays at below_y=50 since 50+960<=1040). */
    expect_pos(&fhd, 1, (Fcitx5CursorRect){200, 30, 202, 50}, 300, 960, auto_m, true, 200, 50);

    /* 14. Custom margin overrides respected (including 0). */
    const Fcitx5PopupMargins custom_m = { 0, 200, 300 };
    expect_pos(&uhd, 1, (Fcitx5CursorRect){3200, 1800, 3202, 1840}, 480, 148, custom_m,
               true, 3840 - 300 - 480, 1800 - 148);

    /* 15. Env parser accepts non-negative integers and rejects garbage. */
    setenv("FCITX5_POPUP_BOTTOM_MARGIN", "150", 1);
    setenv("FCITX5_POPUP_RIGHT_MARGIN", "0", 1);
    setenv("FCITX5_POPUP_DOCK_HEIGHT", "bad", 1);
    Fcitx5PopupMargins parsed = load_margins_from_env();
    assert(parsed.bottom_margin == 150);
    assert(parsed.right_margin == 0);
    assert(parsed.dock_height == -1);

    printf("ALL FCITX5 POPUP POS C UNIT TESTS PASSED\n");
    return 0;
}
"""


class Fcitx5PopupPosTests(unittest.TestCase):
    def test_c_positioning_logic(self):
        with tempfile.TemporaryDirectory() as tmp:
            harness_c = pathlib.Path(tmp) / "test_harness.c"
            harness_bin = pathlib.Path(tmp) / "test_harness"
            harness_c.write_text(C_TEST_HARNESS, encoding="utf-8")
            subprocess.run(
                [
                    "gcc", "-O2", "-Wall", "-Wextra", "-Werror",
                    f"-I{TOOL_DIR}",
                    str(harness_c), "-o", str(harness_bin),
                ],
                check=True,
                capture_output=True,
                text=True,
            )
            res = subprocess.run(
                [str(harness_bin)],
                check=True,
                capture_output=True,
                text=True,
            )
            self.assertIn("ALL FCITX5 POPUP POS C UNIT TESTS PASSED", res.stdout)

    def test_makefile_install_and_ld_preload_smoke(self):
        with tempfile.TemporaryDirectory() as tmp:
            libdir = pathlib.Path(tmp) / "lib"
            subprocess.run(
                ["make", "-s", "-C", str(TOOL_DIR), f"LIBDIR={libdir}", "install"],
                check=True,
                capture_output=True,
                text=True,
            )
            so_path = libdir / "libfcitx5_popup_pos.so"
            self.assertTrue(so_path.is_file())
            # Must preload cleanly into arbitrary non-fcitx5 binaries without extra deps.
            env = os.environ.copy()
            env["LD_PRELOAD"] = str(so_path)
            res = subprocess.run(["/usr/bin/true"], env=env, check=False)
            self.assertEqual(res.returncode, 0)

    def test_wrapper_script_syntax_and_preload_behavior(self):
        self.assertTrue(WRAPPER.is_file())
        self.assertTrue(bool(WRAPPER.stat().st_mode & stat.S_IXUSR))
        subprocess.run(["bash", "-n", str(WRAPPER)], check=True)

        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = pathlib.Path(tmp)
            fake_bin = tmp_path / "fake_fcitx5"
            fake_bin.write_text(
                "#!/usr/bin/env bash\nprintf 'PRELOAD=%s ARGS=%s\\n' \"${LD_PRELOAD:-}\" \"$*\"\n",
                encoding="utf-8",
            )
            fake_bin.chmod(0o755)
            fake_so = tmp_path / "libfcitx5_popup_pos.so"
            fake_so.write_bytes(b"placeholder")

            base_env = {
                "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
                "HOME": tmp,
                "FCITX5_REAL_BIN": str(fake_bin),
                "FCITX5_POPUP_POS_SO": str(fake_so),
                "FCITX5_POPUP_POS_DIR": str(tmp_path / "nonexistent"),
            }

            # Normal launch injects SO_PATH and forwards args.
            out = subprocess.check_output(
                [str(WRAPPER), "-d", "--replace"],
                env=base_env,
                stderr=subprocess.DEVNULL,
                text=True,
            )
            self.assertEqual(out.strip(), f"PRELOAD={fake_so} ARGS=-d --replace")

            # Deduplicates if already present in LD_PRELOAD.
            dup_env = dict(base_env, LD_PRELOAD=f"/other.so:{fake_so}")
            out = subprocess.check_output(
                [str(WRAPPER)], env=dup_env, stderr=subprocess.DEVNULL, text=True
            )
            self.assertEqual(out.strip(), f"PRELOAD=/other.so:{fake_so} ARGS=")

            # Prepends cleanly to existing LD_PRELOAD.
            pre_env = dict(base_env, LD_PRELOAD="/other.so")
            out = subprocess.check_output(
                [str(WRAPPER)], env=pre_env, stderr=subprocess.DEVNULL, text=True
            )
            self.assertEqual(out.strip(), f"PRELOAD={fake_so}:/other.so ARGS=")

            # Kill switch skips LD_PRELOAD injection.
            dis_env = dict(base_env, FCITX5_POPUP_POS_DISABLE="1")
            out = subprocess.check_output(
                [str(WRAPPER), "-d"], env=dis_env, stderr=subprocess.DEVNULL, text=True
            )
            self.assertEqual(out.strip(), "PRELOAD= ARGS=-d")


if __name__ == "__main__":
    unittest.main()
