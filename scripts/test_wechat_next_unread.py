"""Offline regression tests for WeChat & WeCom next-unread auto-repatch pipelines."""

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
WECHAT_DIR = ROOT / "tools" / "wechat-next-unread"
WECHAT_RESOLVER = WECHAT_DIR / "resolve_offsets.py"
WECHAT_REPATCH = WECHAT_DIR / "repatch"
WECHAT_C = WECHAT_DIR / "wechat_next_unread.c"
WECHAT_HOOK = ROOT / "wechat-next-unread.hook"

WECOM_DIR = ROOT / "tools" / "wecom-next-unread"
WECOM_RESOLVER = WECOM_DIR / "resolve_offsets.py"
WECOM_REPATCH = WECOM_DIR / "repatch"
WECOM_C = WECOM_DIR / "wecom_cursor_fix.c"
WECOM_HOOK = ROOT / "wecom-next-unread.hook"

RESTORE_SH = ROOT / "restore.sh"

SAMPLE_WECHAT_WRAPPER = """#!/usr/bin/env bash
set -euo pipefail
export QT_IM_MODULE="${QT_IM_MODULE:-fcitx}"
exec /opt/wechat/wechat "$@"
"""

SAMPLE_WECOM_WRAPPER = """#!/usr/bin/env bash
set -euo pipefail
export QT_IM_MODULE="${QT_IM_MODULE:-fcitx}"
exec /opt/UniWecom/WeCom "$@"
"""

WECHAT_MUTE_HARNESS_C = r"""
#define _GNU_SOURCE
#include <assert.h>
#include <stdio.h>
#include <string.h>

#include "wechat_next_unread.c"

static int g_tab_select_calls = 0;
static int g_last_tab_selected = -1;
static int g_locate_calls = 0;
static int g_select_unread_calls = 0;
static int g_opened_row = -1;
static int g_quit_calls = 0;
static int g_quit_arg0 = -1;
static int g_quit_arg1 = -1;
static int g_orig_close_calls = 0;
static bool g_drawer_handles_esc = false;
static int g_single_col_nav_calls = 0;
static int g_single_col_nav_arg = -1;
static int g_deselect_calls = 0;
static int g_switch_key_calls = 0;
static char g_last_switched_key[32];
static char g_fake_cmv[0x200];
static char g_fake_vm[0x100];
static char g_fake_state[0x100];
static char g_fake_sel_obs[0x100];

static void fake_app_quit(int a0, int a1) {
    g_quit_calls++;
    g_quit_arg0 = a0;
    g_quit_arg1 = a1;
}

static void fake_orig_close_to_tray(void *self) {
    (void)self;
    g_orig_close_calls++;
}

static bool fake_orig_drawer_cmd(void *self, int cmd) {
    (void)self;
    return (cmd == WECHAT_CMD_ESC) && g_drawer_handles_esc;
}

static void fake_single_col_nav(void *mw, int arg) {
    (void)mw;
    g_single_col_nav_calls++;
    g_single_col_nav_arg = arg;
}

static void fake_select_session(void *cmv, int idx, const SessionSharedPtr *sp) {
    (void)cmv;
    assert(idx == -1 && sp != NULL && sp->ptr == NULL && sp->ctrl == NULL);
    g_deselect_calls++;
    *(uint8_t *)(g_fake_sel_obs + CMV_SELECTED_HAS_VALUE) = 0;
}

static void fake_switch_list_key(void *cmv, const void *sso_str) {
    (void)cmv;
    const uint8_t *s = (const uint8_t *)sso_str;
    assert((s[0] & 1u) == 0);
    size_t len = (size_t)(s[0] >> 1);
    assert(len < sizeof(g_last_switched_key));
    memcpy(g_last_switched_key, s + 1, len);
    g_last_switched_key[len] = '\0';
    g_switch_key_calls++;
    memcpy(g_fake_vm + CMV_VM_OFF_KEY_STR, sso_str, 24);
}
static char g_sess[3][0x100];
static char g_info[3][0x100];
static char g_meta[3][0x100];
static SessionSharedPtr g_items[3];
static SessionVec g_vec;

static void fake_select_tab(void *tb, int idx) {
    (void)tb;
    g_tab_select_calls++;
    g_last_tab_selected = idx;
}

static SessionVec *fake_get_sessions(void *cmv) {
    (void)cmv;
    return &g_vec;
}

/* Simulate WeChat's real LocateNextUnread (0x48e89e0) + SelectNextUnreadChat (0x48e9240):
 * - Prefers unmuted unread strictly after cursor; wraps to 0 if none after cursor.
 * - Falls back to muted unread only when no unmuted unread exists anywhere.
 */
static int sim_find_next(int cur) {
    int count = (int)(g_vec.end - g_vec.begin);
    bool any_unmuted = false;
    for (int i = 0; i < count; ++i) {
        if (is_unmuted_unread_session((const char *)g_vec.begin[i].ptr)) {
            any_unmuted = true;
            break;
        }
    }
    int start = (cur < 0 || cur >= count - 1) ? 0 : cur + 1;
    if (start == 0) {
        return 0; /* Native wrap-around quirk: returns 0 unconditionally on wrap! */
    }
    for (int i = start; i < count; ++i) {
        const char *s = (const char *)g_vec.begin[i].ptr;
        const char *info = *(const char *const *)(s + SESS_OFF_INFO);
        const char *meta = *(const char *const *)(s + SESS_OFF_META);
        int unread = *(const int32_t *)(info + SESS_INFO_UNREAD);
        int muted = *(const uint8_t *)(meta + SESS_META_MUTED);
        if (unread > 0 && (!any_unmuted || !muted)) {
            return i;
        }
    }
    return 0;
}

static int fake_locate_unread(void *cmv) {
    (void)cmv;
    g_locate_calls++;
    int cur = *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR);
    int nxt = sim_find_next(cur);
    *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR) = nxt;
    return nxt;
}

static void fake_select_unread(void *cmv) {
    (void)cmv;
    g_select_unread_calls++;
    int cur = *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR);
    int nxt = sim_find_next(cur);
    *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR) = nxt;
    /* Native SelectNextUnreadChat opens row `nxt` iff unread > 0 (even if muted!). */
    const char *s = (const char *)g_vec.begin[nxt].ptr;
    const char *info = *(const char *const *)(s + SESS_OFF_INFO);
    if (*(const int32_t *)(info + SESS_INFO_UNREAD) > 0) {
        g_opened_row = nxt;
        *(int32_t *)(info + SESS_INFO_UNREAD) = 0;
    }
}

static void set_sess(int i, int unread, int muted) {
    *(int32_t *)(g_info[i] + SESS_INFO_UNREAD) = unread;
    *(uint8_t *)(g_meta[i] + SESS_META_MUTED) = (uint8_t)muted;
}

int main(void) {
    char fake_mw[0x400], fake_cp[0x200], fake_tb[0x20];
    MapNode node0 = { NULL, NULL, NULL, 1, {0}, 0, 0, fake_cp };
    memset(fake_mw, 0, sizeof(fake_mw));
    memset(fake_cp, 0, sizeof(fake_cp));
    memset(g_fake_cmv, 0, sizeof(g_fake_cmv));
    memset(g_fake_vm, 0, sizeof(g_fake_vm));
    memset(g_fake_state, 0, sizeof(g_fake_state));
    memset(g_sess, 0, sizeof(g_sess));
    memset(g_info, 0, sizeof(g_info));
    memset(g_meta, 0, sizeof(g_meta));

    *(void **)(fake_mw + MW_OFF_TAB_BAR) = fake_tb;
    *(void **)(fake_mw + MW_OFF_TAB_PAGES) = &node0;
    *(void **)(fake_cp + CP_OFF_MASTER_RAW) = g_fake_cmv + CP_MASTER_SUBOBJ_DELTA;
    *(void **)(g_fake_cmv + CMV_OFF_VIEW_MODEL) = g_fake_vm;
    *(void **)(g_fake_cmv + CMV_OFF_STATE) = g_fake_state;
    g_fake_vm[CMV_VM_OFF_KEY_STR] = (char)(10 << 1);
    memcpy(g_fake_vm + CMV_VM_OFF_KEY_STR + 1, "normal_key", 10);

    for (int i = 0; i < 3; ++i) {
        *(void **)(g_sess[i] + SESS_OFF_INFO) = g_info[i];
        *(void **)(g_sess[i] + SESS_OFF_META) = g_meta[i];
        g_items[i].ptr = g_sess[i];
    }
    g_vec.begin = g_items;
    g_vec.end = g_items + 3;
    g_vec.cap = g_items + 3;

    g_main_window = fake_mw;
    g_select_tab_item = fake_select_tab;
    g_locate_next_unread = fake_locate_unread;
    g_get_sessions = fake_get_sessions;
    g_select_next_unread = fake_select_unread;
    g_next_unread_atom = 999;

    uint8_t ev[32];
    memset(ev, 0, sizeof(ev));
    ev[0] = 33 | 0x80;
    ev[1] = 32;
    uint32_t atom = 999, magic = NEXT_UNREAD_MAGIC;
    memcpy(ev + 8, &atom, 4);
    memcpy(ev + 12, &magic, 4);
    long res = -1;

    /* 1. ONLY muted unread chats exist -> must NOT switch tab and must NOT open any chat. */
    *(int32_t *)(fake_mw + MW_OFF_CURRENT_TAB) = 1;
    *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR) = 0;
    set_sess(0, 5, 1);
    set_sess(1, 2, 1);
    set_sess(2, 0, 0);
    g_tab_select_calls = g_locate_calls = g_select_unread_calls = 0;
    g_opened_row = -1;
    assert(native_filter_dispatch(&g_native_filter_obj, NULL, ev, &res) == true);
    assert(g_tab_select_calls == 0);
    assert(g_locate_calls == 0);
    assert(g_select_unread_calls == 0);
    assert(g_opened_row == -1);

    /* 2. Row 0 is muted-unread, row 1 is unmuted-unread, cursor at row 2 (wrap-around!).
     *    Must skip muted row 0 and directly open unmuted row 1 (never open row 0!). */
    *(int32_t *)(fake_mw + MW_OFF_CURRENT_TAB) = 1;
    *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR) = 2;
    set_sess(0, 9, 1); /* muted unread at row 0 */
    set_sess(1, 3, 0); /* unmuted unread at row 1 */
    set_sess(2, 0, 0);
    g_tab_select_calls = g_locate_calls = g_select_unread_calls = 0;
    g_opened_row = -1;
    assert(native_filter_dispatch(&g_native_filter_obj, NULL, ev, &res) == true);
    assert(g_tab_select_calls == 1 && g_last_tab_selected == 0);
    assert(g_opened_row == 1);
    assert(*(int32_t *)(g_info[0] + SESS_INFO_UNREAD) == 9); /* muted row 0 untouched */

    /* 3. Row 0 itself is UNMUTED unread, cursor at row 2 -> opens row 0 directly in one press. */
    *(int32_t *)(fake_mw + MW_OFF_CURRENT_TAB) = 0;
    *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR) = 2;
    set_sess(0, 4, 0);
    set_sess(1, 7, 1);
    set_sess(2, 0, 0);
    g_tab_select_calls = g_locate_calls = g_select_unread_calls = 0;
    g_opened_row = -1;
    assert(native_filter_dispatch(&g_native_filter_obj, NULL, ev, &res) == true);
    assert(g_tab_select_calls == 0);
    assert(g_opened_row == 0);

    /* 4. Normal forward jump: cursor at 0, row 1 muted-unread, row 2 unmuted-unread -> opens row 2. */
    *(int32_t *)(g_fake_state + CMV_STATE_OFF_CURSOR) = 0;
    set_sess(0, 0, 0);
    set_sess(1, 6, 1);
    set_sess(2, 1, 0);
    g_opened_row = -1;
    assert(native_filter_dispatch(&g_native_filter_obj, NULL, ev, &res) == true);
    assert(g_opened_row == 2);

    /* 5. MainWindow close-to-tray hook triggers graceful QuitWeChat(0, 0) instead of hiding. */
    void *fake_app = (void *)0xfeedfaceULL;
    void *fake_app_slot = fake_app;
    g_qcoreapp_self_ptr = &fake_app_slot;
    g_app_quit = fake_app_quit;
    g_orig_mw_close_to_tray = fake_orig_close_to_tray;
    g_quit_calls = 0;
    g_quit_arg0 = g_quit_arg1 = -1;
    g_orig_close_calls = 0;
    hooked_mainwindow_close_to_tray(fake_mw);
    assert(g_quit_calls == 1 && g_quit_arg0 == 0 && g_quit_arg1 == 0);
    assert(g_orig_close_calls == 0);

    /* Fallback to original close-to-tray if QCoreApplication::self is NULL. */
    fake_app_slot = NULL;
    g_quit_calls = 0;
    hooked_mainwindow_close_to_tray(fake_mw);
    assert(g_quit_calls == 0);
    assert(g_orig_close_calls == 1);

    /* 6. Layered Esc = Back navigation */
    memset(g_fake_sel_obs, 0, sizeof(g_fake_sel_obs));
    *(void **)(g_fake_cmv + CMV_OFF_SELECTED_OBS) = g_fake_sel_obs;
    g_orig_mw_drawer_cmd = fake_orig_drawer_cmd;
    g_mw_single_col_nav = fake_single_col_nav;
    g_select_session = fake_select_session;
    g_switch_list_key = fake_switch_list_key;

    /* 6a. Native drawer consumes Esc first -> must NOT fall through to Back layers. */
    *(int32_t *)(fake_mw + MW_OFF_CURRENT_TAB) = 0;
    *(uint8_t *)(g_fake_sel_obs + CMV_SELECTED_HAS_VALUE) = 1;
    g_drawer_handles_esc = true;
    g_deselect_calls = g_switch_key_calls = g_tab_select_calls = 0;
    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_deselect_calls == 0 && g_switch_key_calls == 0);
    g_drawer_handles_esc = false;

    /* 6b. Non-Esc commands pass through untouched. */
    assert(hooked_mainwindow_drawer_cmd(fake_mw, 0x10) == false);
    assert(g_deselect_calls == 0);

    /* 6c. Wide layout inside subfolder with chat open: Esc 1 -> deselect, Esc 2 -> normal_key, Esc 3 -> noop. */
    *(int32_t *)(fake_mw + MW_OFF_SINGLE_COL_MODE) = 0;
    g_fake_vm[CMV_VM_OFF_KEY_STR] = (char)(10 << 1);
    memcpy(g_fake_vm + CMV_VM_OFF_KEY_STR + 1, "fold_group", 10);
    *(uint8_t *)(g_fake_sel_obs + CMV_SELECTED_HAS_VALUE) = 1;
    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_deselect_calls == 1 && g_switch_key_calls == 0);
    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_switch_key_calls == 1 && strcmp(g_last_switched_key, "normal_key") == 0);
    /* Already at root: no further navigation, but still returns true so Window::keyPressEvent
     * never falls through to vtable[+0x320] (closeToTray / QuitWeChat). */
    assert(handle_wechat_esc_back(fake_mw) == false);
    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_deselect_calls == 1 && g_switch_key_calls == 1);
    /* Non-Esc commands pass through orig return value unchanged. */
    assert(hooked_mainwindow_drawer_cmd(fake_mw, 0x24) == false);

    /* 6d. Non-chat tab -> Esc returns to Chat tab (tab 0). */
    *(int32_t *)(fake_mw + MW_OFF_CURRENT_TAB) = 1;
    g_tab_select_calls = 0;
    g_last_tab_selected = -1;
    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_tab_select_calls == 1 && g_last_tab_selected == 0);

    /* 6e. Narrow single-column mode: detail -> list, then subfolder list -> normal_key directly. */
    char fake_qmap_data[0x30];
    memset(fake_qmap_data, 0, sizeof(fake_qmap_data));
    QMapIntNode qnode0 = { 0, NULL, NULL, 0, 1 };
    *(QMapIntNode **)(fake_qmap_data + 0x10) = &qnode0;
    *(int32_t *)(fake_mw + MW_OFF_CURRENT_TAB) = 0;
    *(int32_t *)(fake_mw + MW_OFF_SINGLE_COL_MODE) = 1;
    *(void **)(fake_mw + MW_OFF_SINGLE_COL_MAP) = fake_qmap_data;
    g_fake_vm[CMV_VM_OFF_KEY_STR] = (char)(10 << 1);
    memcpy(g_fake_vm + CMV_VM_OFF_KEY_STR + 1, "fold_group", 10);
    *(uint8_t *)(g_fake_sel_obs + CMV_SELECTED_HAS_VALUE) = 1;
    g_single_col_nav_calls = g_deselect_calls = g_switch_key_calls = 0;

    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_single_col_nav_calls == 1 && g_single_col_nav_arg == 0);

    qnode0.value = 0; /* Now in list view; skips hidden Layer 2 deselect and exits subfolder! */
    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_deselect_calls == 0 && g_switch_key_calls == 1);

    /* 6f. Locked state -> noop navigation, but still consumes Esc so lock screen cannot quit. */
    *(int32_t *)(fake_mw + MW_OFF_CURRENT_TAB) = 1;
    *(int32_t *)(fake_mw + MW_OFF_LOCK_STATE) = 2;
    g_tab_select_calls = 0;
    assert(handle_wechat_esc_back(fake_mw) == false);
    assert(hooked_mainwindow_drawer_cmd(fake_mw, WECHAT_CMD_ESC) == true);
    assert(g_tab_select_calls == 0);

    printf("WECHAT_MUTE_HARNESS_OK\n");
    return 0;
}
"""


class WeChatAndWeComNextUnreadRepatchTests(unittest.TestCase):
    def test_pacman_hooks_and_restore_wiring(self):
        wechat_hook = WECHAT_HOOK.read_text(encoding="utf-8")
        self.assertIn("Target = wechat-bin", wechat_hook)
        self.assertIn("When = PostTransaction", wechat_hook)
        self.assertIn("tools/wechat-next-unread/repatch", wechat_hook)
        self.assertTrue(os.access(WECHAT_REPATCH, os.X_OK))
        self.assertTrue(os.access(WECHAT_RESOLVER, os.X_OK))

        wecom_hook = WECOM_HOOK.read_text(encoding="utf-8")
        self.assertIn("Target = uniwecom-bin", wecom_hook)
        self.assertIn("When = PostTransaction", wecom_hook)
        self.assertIn("tools/wecom-next-unread/repatch", wecom_hook)
        self.assertTrue(os.access(WECOM_REPATCH, os.X_OK))
        self.assertTrue(os.access(WECOM_RESOLVER, os.X_OK))

        restore = RESTORE_SH.read_text(encoding="utf-8")
        self.assertIn(
            'sudo cp "$DIR"/wechat-next-unread.hook /etc/pacman.d/hooks/wechat-next-unread.hook',
            restore,
        )
        self.assertIn(
            'sudo cp "$DIR"/wecom-next-unread.hook /etc/pacman.d/hooks/wecom-next-unread.hook',
            restore,
        )

    def test_wechat_muted_sessions_are_strictly_ignored(self):
        with tempfile.TemporaryDirectory(dir=ROOT / ".tmp") as td:
            src = Path(td) / "harness.c"
            exe = Path(td) / "harness"
            src.write_text(WECHAT_MUTE_HARNESS_C, encoding="utf-8")
            build = subprocess.run(
                ["gcc", "-O2", "-Wall", "-Wextra", f"-I{WECHAT_DIR}", str(src), "-o", str(exe), "-ldl"],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(build.returncode, 0, build.stderr)
            run = subprocess.run([str(exe)], capture_output=True, text=True, check=False)
            self.assertEqual(run.returncode, 0, run.stderr)
            self.assertIn("WECHAT_MUTE_HARNESS_OK", run.stdout)

    def test_wecom_self_restart_keeps_preload_hook(self):
        hook = "/opt/UniWecom/lib/libwecom_cursor_fix.so"
        with tempfile.TemporaryDirectory(dir=ROOT / ".tmp") as td:
            probe = Path(td) / "WeCom"
            other = Path(td) / "other"
            for path in (probe, other):
                path.write_text(
                    '#!/bin/sh\nprintf "%s|%s|%s" "${LD_PRELOAD-unset}" "$KEEP" "$*"\n',
                    encoding="utf-8",
                )
                path.chmod(0o755)
            lib = Path(td) / "hook.so"
            subprocess.run(
                ["gcc", "-O2", "-Wall", "-Wextra", "-Werror", "-fPIC", "-shared",
                 f'-DTARGET_EXE_PATH="{probe}"', "-o", str(lib), str(WECOM_C), "-ldl"],
                check=True, capture_output=True, text=True, timeout=60,
            )
            code = (
                "import os, sys\n"
                "os.environ.pop('LD_PRELOAD')\n"
                "if sys.argv[1]: os.environ['LD_PRELOAD'] = sys.argv[1]\n"
                "os.execv(sys.argv[2], sys.argv[2:])\n"
            )
            for inherited, target, arg, expected in (
                ("", probe, "--restart", hook),
                ("libc.so.6", probe, "--restart", f"{hook}:libc.so.6"),
                ("", probe, "--other", "unset"),
                ("", other, "--restart", "unset"),
            ):
                with self.subTest(inherited=inherited, target=target.name, arg=arg):
                    run = subprocess.run(
                        ["python3", "-B", "-c", code, inherited, str(target), arg, "--ppid=1"],
                        env={**os.environ, "LD_PRELOAD": str(lib), "KEEP": "kept"},
                        capture_output=True, text=True, timeout=30,
                    )
                    self.assertEqual(run.returncode, 0, run.stderr)
                    self.assertEqual(run.stdout, f"{expected}|kept|{arg} --ppid=1")

    def test_resolvers_fail_closed_on_invalid_binary(self):
        with tempfile.TemporaryDirectory(dir=ROOT / ".tmp") as td:
            bogus = Path(td) / "not-an-elf"
            bogus.write_bytes(b"plain text, not ELF")
            for resolver in (WECHAT_RESOLVER, WECOM_RESOLVER):
                proc = subprocess.run(
                    ["python3", "-B", str(resolver), str(bogus)],
                    capture_output=True,
                    text=True,
                    check=False,
                )
                self.assertNotEqual(proc.returncode, 0)
                self.assertIn("ERROR", proc.stderr)

    def test_repatch_skips_missing_binary_cleanly(self):
        with tempfile.TemporaryDirectory(dir=ROOT / ".tmp") as td:
            for repatch, so_name in (
                (WECHAT_REPATCH, "libwechat_next_unread.so"),
                (WECOM_REPATCH, "libwecom_cursor_fix.so"),
            ):
                so_path = Path(td) / so_name
                proc = subprocess.run(
                    [
                        str(repatch),
                        "--binary",
                        str(Path(td) / "missing-bin"),
                        "--so-dest",
                        str(so_path),
                        "--skip-wrapper",
                    ],
                    capture_output=True,
                    text=True,
                    check=False,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                self.assertFalse(so_path.exists())

    def _assert_end_to_end_repatch(self, repatch, binary, so_name, sample_wrapper, var_name):
        with tempfile.TemporaryDirectory(dir=ROOT / ".tmp") as td:
            tmp = Path(td)
            so_dest = tmp / so_name
            wrapper = tmp / "wrapper"
            wrapper.write_text(sample_wrapper, encoding="utf-8")

            proc = subprocess.run(
                [
                    str(repatch),
                    "--binary",
                    str(binary),
                    "--so-dest",
                    str(so_dest),
                    "--wrapper",
                    str(wrapper),
                ],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(so_dest.is_file())
            patched = wrapper.read_text(encoding="utf-8")
            self.assertEqual(patched.count(so_name), 1)
            self.assertIn(f"{var_name}={so_dest}", patched)

            # Second run: idempotent on wrapper
            proc2 = subprocess.run(
                [
                    str(repatch),
                    "--binary",
                    str(binary),
                    "--so-dest",
                    str(so_dest),
                    "--wrapper",
                    str(wrapper),
                ],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertEqual(proc2.returncode, 0, proc2.stderr)
            self.assertEqual(wrapper.read_text(encoding="utf-8"), patched)

            # Unknown wrapper layout fails closed without modifying the wrapper file.
            weird = tmp / "weird-wrapper"
            weird_orig = "#!/usr/bin/env bash\necho hi\n"
            weird.write_text(weird_orig, encoding="utf-8")
            proc3 = subprocess.run(
                [
                    str(repatch),
                    "--binary",
                    str(binary),
                    "--so-dest",
                    str(so_dest),
                    "--wrapper",
                    str(weird),
                ],
                capture_output=True,
                text=True,
                check=False,
            )
            self.assertNotEqual(proc3.returncode, 0)
            self.assertEqual(weird.read_text(encoding="utf-8"), weird_orig)

    @unittest.skipUnless(Path("/opt/wechat/wechat").is_file(), "/opt/wechat/wechat not installed")
    def test_wechat_end_to_end_repatch(self):
        self._assert_end_to_end_repatch(
            WECHAT_REPATCH,
            "/opt/wechat/wechat",
            "libwechat_next_unread.so",
            SAMPLE_WECHAT_WRAPPER,
            "next_unread_fix",
        )

    @unittest.skipUnless(Path("/opt/UniWecom/WeCom").is_file(), "/opt/UniWecom/WeCom not installed")
    def test_wecom_end_to_end_repatch(self):
        self._assert_end_to_end_repatch(
            WECOM_REPATCH,
            "/opt/UniWecom/WeCom",
            "libwecom_cursor_fix.so",
            SAMPLE_WECOM_WRAPPER,
            "cursor_fix",
        )


if __name__ == "__main__":
    unittest.main()
