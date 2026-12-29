/*
 * libwechat_next_unread.so
 *
 * LD_PRELOAD helper for Tencent WeChat Linux (/opt/wechat/wechat 4.1.13.29-4).
 * Listens for X11 ClientMessage `_AMOS_WECHAT_NEXT_UNREAD` (format=32,
 * data32[0]=0x414D4F53) via Qt5's QAbstractNativeEventFilter, checks whether
 * any unread chat exists in ChatMasterView, switches back to the Chat tab
 * only when an unread chat exists, and activates the next unread chat
 * (including fixing WeChat's native wrap-around quirk when all unread chats
 * sit above the current row and row 0 is read).
 *
 * All offsets are verified by byte-prefix fingerprints at load time so a
 * future WeChat upgrade fails closed without patching mismatched code.
 */

#define _GNU_SOURCE

#include <dlfcn.h>
#include <link.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>

/* Verified against /opt/wechat/wechat 4.1.13.29-4 (BuildID 893653acb7746a5fc008abacf6aa380b7c26398d). */
#define TARGET_EXE_PATH "/opt/wechat/wechat"
#define SELF_LIB_BASENAME "libwechat_next_unread.so"
#define SELF_LIB_PATH "/opt/wechat/libwechat_next_unread.so"

#define NEXT_UNREAD_ATOM_NAME "_AMOS_WECHAT_NEXT_UNREAD"
#define NEXT_UNREAD_MAGIC 0x414D4F53u

#ifdef WECHAT_OFFSETS_HEADER
#include WECHAT_OFFSETS_HEADER
#else
/* Default offsets verified against /opt/wechat/wechat 4.1.13.29-4 (BuildID 893653acb7746a5fc008abacf6aa380b7c26398d). */
#define OFF_MAINWINDOW_INIT_TABBAR          0x048147d0UL
#define INIT_TABBAR_STOLEN_LEN              14U
#define OFF_MAINWINDOW_DTOR                 0x04810950UL
#define DTOR_STOLEN_LEN                     20U
#define DTOR_LEA_OFFSET                     13
#define OFF_MAINWINDOW_VTABLE_BASE          0x0a6eaa20UL
#define OFF_MAINWINDOW_CLOSE_TO_TRAY        0x04816d60UL
#define CLOSE_TO_TRAY_STOLEN_LEN            16U
#define OFF_MAINWINDOW_DRAWER_CMD           0x0481ea90UL
#define DRAWER_CMD_STOLEN_LEN               14U
#define OFF_MAINWINDOW_SINGLE_COL_NAV       0x0481bc40UL
#define OFF_APP_QUIT                        0x0543e3c0UL
#define OFF_MAINTABBAR_SELECT_ITEM          0x0484e7d0UL
#define OFF_CHATMASTERVIEW_LOCATE_UNREAD    0x048e89e0UL
#define OFF_CHATMASTERVIEW_GET_SESSIONS     0x048df6c0UL
#define OFF_CHATMASTERVIEW_SELECT_UNREAD    0x048e9240UL
#define OFF_CHATMASTERVIEW_SELECT_SESSION   0x048d9490UL
#define OFF_CHATMASTERVIEW_SWITCH_LIST_KEY  0x048dfb60UL
#define OFF_SHARED_WEAK_RELEASE             0x045381d0UL
#define OFF_QCOREAPP_INSTALL_NATIVE_FILTER  0x0a4e4bf0UL
#define OFF_QCOREAPP_SELF                   0x0ad3adc8UL
#define OFF_QCOREAPP_MAIN_THREAD            0x0ad3ade0UL

static const uint8_t fp_init_tabbar[21] = {
    0x41, 0x57, 0x41, 0x56, 0x41, 0x54, 0x53, 0x48,
    0x83, 0xec, 0x48, 0x48, 0x89, 0xfb, 0x48, 0x8b,
    0xbf, 0xb0, 0x02, 0x00, 0x00,
};
static const uint8_t fp_dtor[24] = {
    0x41, 0x56, 0x53, 0x48, 0x81, 0xec, 0x38, 0x01,
    0x00, 0x00, 0x48, 0x89, 0xfb, 0x48, 0x8d, 0x05,
    0xbc, 0xa0, 0xed, 0x05, 0x48, 0x8d, 0x48, 0x10,
};
static const uint8_t fp_close_to_tray[16] = {
    0x53, 0x48, 0x81, 0xec, 0x30, 0x01, 0x00, 0x00,
    0x48, 0x89, 0xfb, 0xbf, 0x02, 0x00, 0x00, 0x00,
};
static const uint8_t fp_drawer_cmd[16] = {
    0x41, 0x56, 0x53, 0x50, 0x49, 0x89, 0xfe, 0x48,
    0x8b, 0xbf, 0xf8, 0x04, 0x00, 0x00, 0x48, 0x85,
};
static const uint8_t fp_single_col_nav[16] = {
    0x55, 0x41, 0x57, 0x41, 0x56, 0x41, 0x55, 0x41,
    0x54, 0x53, 0x48, 0x81, 0xec, 0xa8, 0x00, 0x00,
};
static const uint8_t fp_app_quit[16] = {
    0x55, 0x41, 0x56, 0x53, 0x48, 0x81, 0xec, 0x00,
    0x02, 0x00, 0x00, 0x89, 0xf5, 0x89, 0xfb, 0xe8,
};
static const uint8_t fp_install_filter[16] = {
    0x53, 0x48, 0x83, 0xec, 0x20, 0xf6, 0x05, 0x28,
    0x39, 0x7d, 0x00, 0x20, 0x75, 0x29, 0x48, 0x89,
};
static const uint8_t fp_select_tab[12] = {
    0x48, 0x8b, 0xbf, 0x78, 0x01, 0x00, 0x00, 0xe9,
    0xd4, 0x83, 0x77, 0x01,
};
static const uint8_t fp_locate_unread[16] = {
    0x55, 0x41, 0x57, 0x41, 0x56, 0x41, 0x55, 0x41,
    0x54, 0x53, 0x48, 0x81, 0xec, 0xe8, 0x00, 0x00,
};
static const uint8_t fp_get_sessions[16] = {
    0x53, 0x48, 0x83, 0xec, 0x30, 0x48, 0x89, 0xfb,
    0x48, 0xb8, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa, 0xaa,
};
static const uint8_t fp_select_unread[16] = {
    0x41, 0x57, 0x41, 0x56, 0x53, 0x48, 0x81, 0xec,
    0x90, 0x01, 0x00, 0x00, 0x49, 0x89, 0xfe, 0xe8,
};
static const uint8_t fp_select_session[16] = {
    0x55, 0x41, 0x57, 0x41, 0x56, 0x41, 0x55, 0x41,
    0x54, 0x53, 0x48, 0x81, 0xec, 0x58, 0x01, 0x00,
};
static const uint8_t fp_switch_list_key[16] = {
    0x55, 0x41, 0x57, 0x41, 0x56, 0x53, 0x48, 0x81,
    0xec, 0x78, 0x01, 0x00, 0x00, 0x48, 0x89, 0xf3,
};
static const uint8_t fp_shared_release[16] = {
    0x48, 0x8b, 0x47, 0x10, 0x48, 0x85, 0xc0, 0x74,
    0x13, 0x48, 0xc7, 0xc0, 0xff, 0xff, 0xff, 0xff,
};
#endif

/* MainWindow member offsets */
#define MW_OFF_TAB_BAR          0x2b0UL
#define MW_OFF_SINGLE_COL_MODE  0x370UL /* 1 == narrow single-column layout */
#define MW_OFF_SINGLE_COL_MAP   0x378UL /* Qt5 QMap<int, int> (tab -> 0=list / 1=detail) */
#define MW_OFF_CURRENT_TAB      0x3a0UL
#define MW_OFF_LOCK_STATE       0x3a4UL
#define MW_OFF_TAB_PAGES        0x3b0UL /* libc++ std::map<int, Page *> root pointer */

#define WECHAT_CMD_ESC          0x29

/* ChatPage member offsets */
#define CP_OFF_MASTER_RAW   0x168UL
#define CP_OFF_MASTER_CTRL  0x170UL
#define CP_MASTER_SUBOBJ_DELTA 0x10UL

/* ChatMasterView member offsets */
#define CMV_OFF_VIEW_MODEL      0x028UL
#define CMV_OFF_SELECTED_OBS    0x038UL /* Rx observable<optional<Session>> */
#define CMV_SELECTED_HAS_VALUE  0x078UL
#define CMV_OFF_STATE           0x0f8UL
#define CMV_VM_OFF_KEY_STR      0x078UL /* libc++ std::string current list key ("normal_key") */
#define CMV_STATE_OFF_CURSOR    0x050UL

/* Session entry offsets */
#define SESS_OFF_INFO       0x050UL
#define SESS_INFO_UNREAD    0x078UL
#define SESS_OFF_META       0x080UL
#define SESS_META_MUTED     0x078UL

/* libc++ std::map<int, void *> node layout */
typedef struct MapNode {
    struct MapNode *left;
    struct MapNode *right;
    struct MapNode *parent;
    uint8_t is_black;
    uint8_t pad[7];
    int32_t key;
    uint32_t pad2;
    void *value;
} MapNode;

/* Qt5 QMap<int, int> node layout */
typedef struct QMapIntNode {
    uintptr_t parent_and_color;
    struct QMapIntNode *left;
    struct QMapIntNode *right;
    int32_t key;
    int32_t value;
} QMapIntNode;

/* libc++ std::vector<std::shared_ptr<Session>> layout */
typedef struct SessionSharedPtr {
    void *ptr;
    void *ctrl;
} SessionSharedPtr;

typedef struct SessionVec {
    SessionSharedPtr *begin;
    SessionSharedPtr *end;
    SessionSharedPtr *cap;
} SessionVec;

/* Minimal XCB declarations (resolved dynamically via dlsym/dlopen). */
typedef struct xcb_connection_t xcb_connection_t;
typedef struct { uint32_t sequence; } xcb_intern_atom_cookie_t;
typedef struct {
    uint8_t response_type;
    uint8_t pad0;
    uint16_t sequence;
    uint32_t length;
    uint32_t atom;
} xcb_intern_atom_reply_t;

typedef xcb_connection_t *(*fn_xcb_connect)(const char *, int *);
typedef int (*fn_xcb_connection_has_error)(xcb_connection_t *);
typedef xcb_intern_atom_cookie_t (*fn_xcb_intern_atom)(
    xcb_connection_t *, uint8_t, uint16_t, const char *);
typedef xcb_intern_atom_reply_t *(*fn_xcb_intern_atom_reply)(
    xcb_connection_t *, xcb_intern_atom_cookie_t, void **);
typedef void (*fn_xcb_disconnect)(xcb_connection_t *);

typedef void (*fn_mw_init_tabbar)(void *);
typedef void (*fn_mw_dtor)(void *);
typedef void (*fn_mw_close_to_tray)(void *);
typedef bool (*fn_mw_drawer_cmd)(void *, int);
typedef void (*fn_mw_single_col_nav)(void *, int);
typedef void (*fn_app_quit)(int, int);
typedef void (*fn_select_tab_item)(void *, int);
typedef int (*fn_locate_next_unread)(void *);
typedef SessionVec *(*fn_get_sessions)(void *);
typedef void (*fn_select_next_unread)(void *);
typedef void (*fn_select_session)(void *, int, const SessionSharedPtr *);
typedef void (*fn_switch_list_key)(void *, const void *);
typedef void (*fn_shared_weak_release)(void *);
typedef void (*fn_install_native_filter)(void *, void *);

static fn_mw_init_tabbar g_orig_mw_init_tabbar = NULL;
static fn_mw_dtor g_orig_mw_dtor = NULL;
static fn_mw_close_to_tray g_orig_mw_close_to_tray = NULL;
static fn_mw_drawer_cmd g_orig_mw_drawer_cmd = NULL;
static fn_mw_single_col_nav g_mw_single_col_nav = NULL;
static fn_app_quit g_app_quit = NULL;
static fn_select_tab_item g_select_tab_item = NULL;
static fn_locate_next_unread g_locate_next_unread = NULL;
static fn_get_sessions g_get_sessions = NULL;
static fn_select_next_unread g_select_next_unread = NULL;
static fn_select_session g_select_session = NULL;
static fn_switch_list_key g_switch_list_key = NULL;
static fn_shared_weak_release g_shared_weak_release = NULL;
static fn_install_native_filter g_install_native_filter = NULL;
static void **g_qcoreapp_self_ptr = NULL;
static void **g_qcoreapp_main_thread_ptr = NULL;

static void *g_main_window = NULL;
static uint32_t g_next_unread_atom = 0;
static bool g_native_filter_installed = false;
static bool g_in_next_unread_cmd = false;
static bool g_in_esc_back = false;

static void native_filter_noop_dtor(void *self) {
    (void)self;
}

static uint32_t intern_next_unread_atom(void) {
    if (g_next_unread_atom != 0) {
        return g_next_unread_atom;
    }

    void *xcb_handle = RTLD_DEFAULT;
    fn_xcb_connect p_connect = (fn_xcb_connect)dlsym(xcb_handle, "xcb_connect");
    if (!p_connect) {
        xcb_handle = dlopen("libxcb.so.1", RTLD_LAZY | RTLD_NOLOAD);
        if (!xcb_handle) {
            xcb_handle = dlopen("libxcb.so.1", RTLD_LAZY);
        }
        if (!xcb_handle) {
            return 0;
        }
        p_connect = (fn_xcb_connect)dlsym(xcb_handle, "xcb_connect");
    }

    fn_xcb_connection_has_error p_has_err =
        (fn_xcb_connection_has_error)dlsym(xcb_handle, "xcb_connection_has_error");
    fn_xcb_intern_atom p_intern =
        (fn_xcb_intern_atom)dlsym(xcb_handle, "xcb_intern_atom");
    fn_xcb_intern_atom_reply p_reply =
        (fn_xcb_intern_atom_reply)dlsym(xcb_handle, "xcb_intern_atom_reply");
    fn_xcb_disconnect p_disc =
        (fn_xcb_disconnect)dlsym(xcb_handle, "xcb_disconnect");

    if (!p_connect || !p_has_err || !p_intern || !p_reply || !p_disc) {
        return 0;
    }

    xcb_connection_t *conn = p_connect(NULL, NULL);
    if (!conn) {
        return 0;
    }
    if (p_has_err(conn) == 0) {
        xcb_intern_atom_cookie_t cookie = p_intern(
            conn, 0, (uint16_t)strlen(NEXT_UNREAD_ATOM_NAME), NEXT_UNREAD_ATOM_NAME);
        xcb_intern_atom_reply_t *reply = p_reply(conn, cookie, NULL);
        if (reply) {
            g_next_unread_atom = reply->atom;
            free(reply);
        }
    }
    p_disc(conn);
    return g_next_unread_atom;
}

static void *lookup_tab_page_readonly(void *main_window, int target_key) {
    MapNode *node = *(MapNode **)((char *)main_window + MW_OFF_TAB_PAGES);
    while (node != NULL) {
        if (target_key < node->key) {
            node = node->left;
        } else if (target_key > node->key) {
            node = node->right;
        } else {
            return node->value;
        }
    }
    return NULL;
}

static bool is_normal_session_list_key(void *cmv) {
    char *vm = *(char **)((char *)cmv + CMV_OFF_VIEW_MODEL);
    if (!vm) {
        return false;
    }
    const uint8_t *s = (const uint8_t *)(vm + CMV_VM_OFF_KEY_STR);
    if ((s[0] & 1u) == 0) {
        /* libc++ short string: len == (s[0] >> 1), bytes at s + 1 */
        return s[0] == (10u << 1) && memcmp(s + 1, "normal_key", 10) == 0;
    }
    /* libc++ long string: size at +8, data ptr at +16 */
    uint64_t len = *(const uint64_t *)(s + 8);
    const char *ptr = *(const char *const *)(s + 16);
    return len == 10 && ptr != NULL && memcmp(ptr, "normal_key", 10) == 0;
}

static void release_shared_ctrl(void *ctrl) {
    if (!ctrl) {
        return;
    }
    /* libc++ __shared_count::__release_shared: shared_owners_ at +8 (0-based, -1 means 0 refs) */
    int64_t prev = __atomic_fetch_add((int64_t *)((char *)ctrl + 8), -1, __ATOMIC_ACQ_REL);
    if (prev == 0) {
        void **vtable = *(void ***)ctrl;
        typedef void (*fn_on_zero)(void *);
        ((fn_on_zero)vtable[2])(ctrl);
        if (g_shared_weak_release) {
            g_shared_weak_release(ctrl);
        }
    }
}

static bool is_unmuted_unread_session(const char *sess) {
    if (!sess) {
        return false;
    }
    const char *meta = *(const char *const *)(sess + SESS_OFF_META);
    if (meta && *(const uint8_t *)(meta + SESS_META_MUTED) != 0) {
        return false;
    }
    const char *info = *(const char *const *)(sess + SESS_OFF_INFO);
    return info != NULL && *(const int32_t *)(info + SESS_INFO_UNREAD) > 0;
}

static size_t scan_unmuted_unread(
    void *cmv, bool *any_unmuted_unread, bool *had_unmuted_row0) {
    *any_unmuted_unread = false;
    *had_unmuted_row0 = false;
    SessionVec *vec = g_get_sessions(cmv);
    size_t count = 0;
    if (vec && vec->begin && vec->end >= vec->begin) {
        count = (size_t)(vec->end - vec->begin);
    }
    for (size_t i = 0; i < count; ++i) {
        const char *sess = (const char *)vec->begin[i].ptr;
        if (is_unmuted_unread_session(sess)) {
            *any_unmuted_unread = true;
            if (i == 0) {
                *had_unmuted_row0 = true;
            }
            break;
        }
    }
    return count;
}

static void trigger_wechat_next_unread(void) {
    if (!g_main_window || !g_get_sessions || !g_locate_next_unread || !g_select_next_unread) {
        return;
    }
    /* Mirror WeChat's cmd=0x1e guard: do nothing while locked (lock_state == 2). */
    int32_t lock_state = *(int32_t *)((char *)g_main_window + MW_OFF_LOCK_STATE);
    if (lock_state == 2) {
        return;
    }

    void *chat_page = lookup_tab_page_readonly(g_main_window, 0);
    if (!chat_page) {
        return;
    }

    void *raw = *(void **)((char *)chat_page + CP_OFF_MASTER_RAW);
    void *ctrl = *(void **)((char *)chat_page + CP_OFF_MASTER_CTRL);
    if (!raw) {
        return;
    }
    if (ctrl) {
        __atomic_fetch_add((int64_t *)((char *)ctrl + 8), 1, __ATOMIC_RELAXED);
    }

    void *cmv = (char *)raw - CP_MASTER_SUBOBJ_DELTA;
    bool normal_key = is_normal_session_list_key(cmv);
    bool any_unmuted_unread = false;
    bool had_unmuted_row0 = false;
    size_t count = scan_unmuted_unread(cmv, &any_unmuted_unread, &had_unmuted_row0);

    int32_t current_tab = *(int32_t *)((char *)g_main_window + MW_OFF_CURRENT_TAB);
    /*
     * Align strictly with WeCom: ignore muted (免提醒/免打扰) sessions completely.
     * If no unmuted unread session exists, do not switch tabs or activate anything.
     */
    if (!any_unmuted_unread && (normal_key || current_tab != 0)) {
        release_shared_ctrl(ctrl);
        return;
    }

    /* Switch back to the Chat tab only once an unmuted unread session is confirmed. */
    if (current_tab != 0 && g_select_tab_item) {
        void *tab_bar = *(void **)((char *)g_main_window + MW_OFF_TAB_BAR);
        if (tab_bar) {
            g_select_tab_item(tab_bar, 0);
        }
    }

    /*
     * Locate the next unmuted unread index first without opening any chat.
     * This both switches non-normal sublists back to "normal_key" and prevents
     * WeChat's wrap-around path from accidentally opening a muted-unread row 0
     * or stalling on a read row 0.
     */
    g_locate_next_unread(cmv);
    if (!normal_key) {
        count = scan_unmuted_unread(cmv, &any_unmuted_unread, &had_unmuted_row0);
        if (!any_unmuted_unread) {
            release_shared_ctrl(ctrl);
            return;
        }
    }

    char *state = *(char **)((char *)cmv + CMV_OFF_STATE);
    if (state && count > 0) {
        int32_t target = *(int32_t *)(state + CMV_STATE_OFF_CURSOR);
        if (target == 0 && !had_unmuted_row0) {
            /*
             * Wrapped to row 0, which is either read or muted-unread.
             * Leaving cursor at 0 makes g_select_next_unread scan 1..count-1
             * (skipping muted chats because any_unmuted_unread == true).
             */
        } else if (target == 0 && had_unmuted_row0) {
            /* Force wrap to row 0 inside g_select_next_unread so row 0 opens. */
            *(int32_t *)(state + CMV_STATE_OFF_CURSOR) = (int32_t)(count - 1);
        } else if (target > 0 && (size_t)target < count) {
            /* Rewind by 1 so g_select_next_unread lands directly on `target`. */
            *(int32_t *)(state + CMV_STATE_OFF_CURSOR) = target - 1;
        }
    }

    g_select_next_unread(cmv);
    release_shared_ctrl(ctrl);
}

static bool native_filter_dispatch(
    void *self, const void *event_type, void *message, long *result) {
    (void)self;
    (void)event_type;
    if (!message) {
        return false;
    }

    const uint8_t *ev = (const uint8_t *)message;
    /* XCB_CLIENT_MESSAGE == 33, format == 32 */
    if ((ev[0] & 0x7fu) != 33u || ev[1] != 32u) {
        return false;
    }

    uint32_t atom = g_next_unread_atom ? g_next_unread_atom : intern_next_unread_atom();
    if (atom == 0) {
        return false;
    }

    uint32_t ev_type = 0;
    uint32_t ev_magic = 0;
    memcpy(&ev_type, ev + 8, sizeof(ev_type));
    memcpy(&ev_magic, ev + 12, sizeof(ev_magic));
    if (ev_type != atom || ev_magic != NEXT_UNREAD_MAGIC) {
        return false;
    }

    if (!g_in_next_unread_cmd) {
        g_in_next_unread_cmd = true;
        trigger_wechat_next_unread();
        g_in_next_unread_cmd = false;
    }

    if (result) {
        *result = 0;
    }
    return true;
}

static void *g_native_filter_vtable[3] = {
    (void *)native_filter_noop_dtor,
    (void *)native_filter_noop_dtor,
    (void *)native_filter_dispatch,
};

static struct {
    void **vptr;
    void *d_ptr;
} g_native_filter_obj = {
    g_native_filter_vtable,
    NULL,
};

static void ensure_native_filter_installed(void) {
    if (g_native_filter_installed || !g_install_native_filter || !g_qcoreapp_self_ptr) {
        return;
    }
    void *app = *g_qcoreapp_self_ptr;
    if (!app) {
        return;
    }
    if (g_qcoreapp_main_thread_ptr && !*g_qcoreapp_main_thread_ptr) {
        return;
    }
    g_native_filter_installed = true;
    intern_next_unread_atom();
    g_install_native_filter(app, &g_native_filter_obj);
}

static void hooked_mainwindow_init_tabbar(void *self) {
    if (self) {
        g_main_window = self;
        ensure_native_filter_installed();
    }
    g_orig_mw_init_tabbar(self);
}

static void hooked_mainwindow_dtor(void *self) {
    if (self && g_main_window == self) {
        g_main_window = NULL;
    }
    g_orig_mw_dtor(self);
}

static bool lookup_qmap_int_readonly(const void *qmap_data, int32_t target_key, int32_t *out_val) {
    if (!qmap_data) {
        return false;
    }
    /* Qt5 QMapDataBase::header.left sits at +0x10 and is the root of the RB-tree. */
    const QMapIntNode *node = *(const QMapIntNode *const *)((const char *)qmap_data + 0x10);
    while (node != NULL) {
        if (target_key < node->key) {
            node = node->left;
        } else if (target_key > node->key) {
            node = node->right;
        } else {
            if (out_val) {
                *out_val = node->value;
            }
            return true;
        }
    }
    return false;
}

static bool has_selected_session(const void *cmv) {
    const char *sel_obs = *(const char *const *)((const char *)cmv + CMV_OFF_SELECTED_OBS);
    return sel_obs != NULL && *(const uint8_t *)(sel_obs + CMV_SELECTED_HAS_VALUE) != 0;
}

static void *acquire_chat_master_view(void *main_window, void **out_ctrl) {
    *out_ctrl = NULL;
    void *chat_page = lookup_tab_page_readonly(main_window, 0);
    if (!chat_page) {
        return NULL;
    }
    void *raw = *(void **)((char *)chat_page + CP_OFF_MASTER_RAW);
    void *ctrl = *(void **)((char *)chat_page + CP_OFF_MASTER_CTRL);
    if (!raw) {
        return NULL;
    }
    if (ctrl) {
        __atomic_fetch_add((int64_t *)((char *)ctrl + 8), 1, __ATOMIC_RELAXED);
    }
    *out_ctrl = ctrl;
    return (char *)raw - CP_MASTER_SUBOBJ_DELTA;
}

static bool handle_wechat_esc_back(void *main_window) {
    if (!main_window || g_in_esc_back) {
        return false;
    }
    int32_t lock_state = *(int32_t *)((char *)main_window + MW_OFF_LOCK_STATE);
    if (lock_state == 2) {
        return false;
    }

    g_in_esc_back = true;
    bool handled = false;
    int32_t current_tab = *(int32_t *)((char *)main_window + MW_OFF_CURRENT_TAB);
    bool single_col = *(int32_t *)((char *)main_window + MW_OFF_SINGLE_COL_MODE) == 1;

    /* Layer 1: narrow single-column detail view -> slide back to the tab's list view. */
    if (single_col && g_mw_single_col_nav) {
        void *col_map = *(void **)((char *)main_window + MW_OFF_SINGLE_COL_MAP);
        int32_t col_state = 0;
        if (lookup_qmap_int_readonly(col_map, current_tab, &col_state) && col_state != 0) {
            g_mw_single_col_nav(main_window, 0);
            handled = true;
        }
    }

    if (!handled && current_tab == 0) {
        void *ctrl = NULL;
        void *cmv = acquire_chat_master_view(main_window, &ctrl);
        if (cmv) {
            /*
             * Layer 2 (wide two-column layout): exit the currently open chat back to
             * the empty placeholder pane and clear list selection. Skipped in narrow
             * single-column list mode because the detail pane is already hidden.
             */
            if (!single_col && g_select_session && has_selected_session(cmv)) {
                SessionSharedPtr empty_sp = { NULL, NULL };
                g_select_session(cmv, -1, &empty_sp);
                handled = true;
            } else if (g_switch_list_key && !is_normal_session_list_key(cmv)) {
                /*
                 * Layer 3: inside a chat subfolder (folded groups / official accounts /
                 * service notifications / WeCom contacts) -> return to normal_key.
                 */
                uint8_t sso_normal[24];
                memset(sso_normal, 0, sizeof(sso_normal));
                sso_normal[0] = (uint8_t)(10u << 1);
                memcpy(sso_normal + 1, "normal_key", 10);
                g_switch_list_key(cmv, sso_normal);
                handled = true;
            }
            release_shared_ctrl(ctrl);
        }
    } else if (!handled && current_tab != 0 && g_select_tab_item) {
        /* Layer 4: non-chat top-level tab (Contacts / Favorites / etc.) -> return to Chat tab. */
        void *tab_bar = *(void **)((char *)main_window + MW_OFF_TAB_BAR);
        if (tab_bar) {
            g_select_tab_item(tab_bar, 0);
            handled = true;
        }
    }

    g_in_esc_back = false;
    return handled;
}

static bool hooked_mainwindow_drawer_cmd(void *self, int cmd) {
    if (g_orig_mw_drawer_cmd && g_orig_mw_drawer_cmd(self, cmd)) {
        return true;
    }
    if (cmd == WECHAT_CMD_ESC && self) {
        (void)handle_wechat_esc_back(self);
        /*
         * Always consume Esc on MainWindow so Window::keyPressEvent (0x5afaeac) never falls
         * through to hasFeature(0x40) -> vtable[+0x320] (closeToTray / QuitWeChat) when
         * already at the root chat list or on the lock screen.
         */
        return true;
    }
    return false;
}

static void hooked_mainwindow_close_to_tray(void *self) {
    if (g_app_quit && g_qcoreapp_self_ptr && *g_qcoreapp_self_ptr) {
        g_app_quit(0, 0);
        return;
    }
    if (g_orig_mw_close_to_tray) {
        g_orig_mw_close_to_tray(self);
    }
}

static void strip_self_from_ld_preload(void) {
    const char *orig = getenv("LD_PRELOAD");
    if (!orig || orig[0] == '\0') {
        return;
    }
    size_t len = strlen(orig) + 1;
    char *copy = (char *)malloc(len);
    char *out = (char *)malloc(len);
    if (!copy || !out) {
        free(copy);
        free(out);
        return;
    }
    memcpy(copy, orig, len);
    out[0] = '\0';

    size_t out_len = 0;
    char *saveptr = NULL;
    for (char *tok = strtok_r(copy, ": ", &saveptr); tok != NULL;
         tok = strtok_r(NULL, ": ", &saveptr)) {
        if (strcmp(tok, SELF_LIB_PATH) == 0 || strstr(tok, SELF_LIB_BASENAME) != NULL) {
            continue;
        }
        size_t tlen = strlen(tok);
        if (out_len > 0) {
            out[out_len++] = ':';
        }
        memcpy(out + out_len, tok, tlen);
        out_len += tlen;
        out[out_len] = '\0';
    }

    if (out_len == 0) {
        unsetenv("LD_PRELOAD");
    } else {
        setenv("LD_PRELOAD", out, 1);
    }
    free(copy);
    free(out);
}

static int find_main_pie_base(struct dl_phdr_info *info, size_t size, void *data) {
    (void)size;
    if (info->dlpi_name && info->dlpi_name[0] == '\0') {
        *(uintptr_t *)data = (uintptr_t)info->dlpi_addr;
        return 1;
    }
    return 0;
}

static bool write_abs_jump_patch(void *target, void *dest, size_t patch_len, size_t page_size) {
    if (patch_len < 14) {
        return false;
    }
    uintptr_t start = (uintptr_t)target;
    uintptr_t page_start = start & ~(page_size - 1);
    uintptr_t page_end = ((start + patch_len - 1) & ~(page_size - 1)) + page_size;
    size_t prot_len = (size_t)(page_end - page_start);

    if (mprotect((void *)page_start, prot_len, PROT_READ | PROT_WRITE | PROT_EXEC) != 0) {
        return false;
    }

    uint8_t *p = (uint8_t *)target;
    p[0] = 0xff;
    p[1] = 0x25;
    p[2] = 0x00;
    p[3] = 0x00;
    p[4] = 0x00;
    p[5] = 0x00;
    uint64_t addr = (uint64_t)(uintptr_t)dest;
    memcpy(p + 6, &addr, sizeof(addr));
    for (size_t i = 14; i < patch_len; ++i) {
        p[i] = 0x90;
    }

    __builtin___clear_cache((char *)target, (char *)target + patch_len);
    mprotect((void *)page_start, prot_len, PROT_READ | PROT_EXEC);
    return true;
}

static void *install_simple_trampoline(
    void *target, size_t stolen_len, void *hook_fn, size_t page_size) {
    uint8_t *tramp = (uint8_t *)mmap(
        NULL, page_size, PROT_READ | PROT_WRITE | PROT_EXEC,
        MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (tramp == MAP_FAILED) {
        return NULL;
    }
    memcpy(tramp, target, stolen_len);
    tramp[stolen_len + 0] = 0xff;
    tramp[stolen_len + 1] = 0x25;
    tramp[stolen_len + 2] = 0x00;
    tramp[stolen_len + 3] = 0x00;
    tramp[stolen_len + 4] = 0x00;
    tramp[stolen_len + 5] = 0x00;
    uint64_t resume = (uint64_t)((uintptr_t)target + stolen_len);
    memcpy(tramp + stolen_len + 6, &resume, sizeof(resume));

    if (!write_abs_jump_patch(target, hook_fn, stolen_len, page_size)) {
        munmap(tramp, page_size);
        return NULL;
    }
    mprotect(tramp, page_size, PROT_READ | PROT_EXEC);
    return tramp;
}

static void *install_dtor_trampoline(
    void *target, uintptr_t vtable_base_addr, void *hook_fn, size_t page_size) {
    /*
     * MainWindow::~MainWindow prologue: either clean (>=14B, DTOR_LEA_OFFSET < 0)
     * or prefix bytes + 7B `lea disp(%rip), %rax` targeting vtable_base_addr.
     * Relocate that LEA into `movabs rax, vtable_base_addr` (10B) when present.
     */
    if (DTOR_LEA_OFFSET < 0) {
        return install_simple_trampoline(target, DTOR_STOLEN_LEN, hook_fn, page_size);
    }
    size_t prefix_len = (size_t)DTOR_LEA_OFFSET;
    uint8_t *tramp = (uint8_t *)mmap(
        NULL, page_size, PROT_READ | PROT_WRITE | PROT_EXEC,
        MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (tramp == MAP_FAILED) {
        return NULL;
    }
    memcpy(tramp, target, prefix_len);
    tramp[prefix_len + 0] = 0x48;
    tramp[prefix_len + 1] = 0xb8;
    uint64_t vt = (uint64_t)vtable_base_addr;
    memcpy(tramp + prefix_len + 2, &vt, sizeof(vt));
    size_t jmp_off = prefix_len + 10;
    tramp[jmp_off + 0] = 0xff;
    tramp[jmp_off + 1] = 0x25;
    tramp[jmp_off + 2] = 0x00;
    tramp[jmp_off + 3] = 0x00;
    tramp[jmp_off + 4] = 0x00;
    tramp[jmp_off + 5] = 0x00;
    uint64_t resume = (uint64_t)((uintptr_t)target + DTOR_STOLEN_LEN);
    memcpy(tramp + jmp_off + 6, &resume, sizeof(resume));

    if (!write_abs_jump_patch(target, hook_fn, DTOR_STOLEN_LEN, page_size)) {
        munmap(tramp, page_size);
        return NULL;
    }
    mprotect(tramp, page_size, PROT_READ | PROT_EXEC);
    return tramp;
}

__attribute__((constructor))
static void install_wechat_next_unread(void) {
    char exe_buf[512];
    ssize_t n = readlink("/proc/self/exe", exe_buf, sizeof(exe_buf) - 1);
    if (n <= 0) {
        return;
    }
    exe_buf[n] = '\0';
    if (strcmp(exe_buf, TARGET_EXE_PATH) != 0) {
        return;
    }

    strip_self_from_ld_preload();

    uintptr_t base = 0;
    dl_iterate_phdr(find_main_pie_base, &base);
    if (base == 0) {
        return;
    }

    void *p_init_tabbar = (void *)(base + OFF_MAINWINDOW_INIT_TABBAR);
    void *p_dtor = (void *)(base + OFF_MAINWINDOW_DTOR);
    void *p_close_to_tray = (void *)(base + OFF_MAINWINDOW_CLOSE_TO_TRAY);
    void *p_drawer_cmd = (void *)(base + OFF_MAINWINDOW_DRAWER_CMD);
    void *p_single_col_nav = (void *)(base + OFF_MAINWINDOW_SINGLE_COL_NAV);
    void *p_app_quit = (void *)(base + OFF_APP_QUIT);
    void *p_install_filter = (void *)(base + OFF_QCOREAPP_INSTALL_NATIVE_FILTER);
    void *p_select_tab = (void *)(base + OFF_MAINTABBAR_SELECT_ITEM);
    void *p_locate_unread = (void *)(base + OFF_CHATMASTERVIEW_LOCATE_UNREAD);
    void *p_get_sessions = (void *)(base + OFF_CHATMASTERVIEW_GET_SESSIONS);
    void *p_select_unread = (void *)(base + OFF_CHATMASTERVIEW_SELECT_UNREAD);
    void *p_select_session = (void *)(base + OFF_CHATMASTERVIEW_SELECT_SESSION);
    void *p_switch_list_key = (void *)(base + OFF_CHATMASTERVIEW_SWITCH_LIST_KEY);
    void *p_shared_release = (void *)(base + OFF_SHARED_WEAK_RELEASE);

    if (memcmp(p_init_tabbar, fp_init_tabbar, sizeof(fp_init_tabbar)) != 0 ||
        memcmp(p_dtor, fp_dtor, sizeof(fp_dtor)) != 0 ||
        memcmp(p_close_to_tray, fp_close_to_tray, sizeof(fp_close_to_tray)) != 0 ||
        memcmp(p_drawer_cmd, fp_drawer_cmd, sizeof(fp_drawer_cmd)) != 0 ||
        memcmp(p_single_col_nav, fp_single_col_nav, sizeof(fp_single_col_nav)) != 0 ||
        memcmp(p_app_quit, fp_app_quit, sizeof(fp_app_quit)) != 0 ||
        memcmp(p_install_filter, fp_install_filter, sizeof(fp_install_filter)) != 0 ||
        memcmp(p_select_tab, fp_select_tab, sizeof(fp_select_tab)) != 0 ||
        memcmp(p_locate_unread, fp_locate_unread, sizeof(fp_locate_unread)) != 0 ||
        memcmp(p_get_sessions, fp_get_sessions, sizeof(fp_get_sessions)) != 0 ||
        memcmp(p_select_unread, fp_select_unread, sizeof(fp_select_unread)) != 0 ||
        memcmp(p_select_session, fp_select_session, sizeof(fp_select_session)) != 0 ||
        memcmp(p_switch_list_key, fp_switch_list_key, sizeof(fp_switch_list_key)) != 0 ||
        memcmp(p_shared_release, fp_shared_release, sizeof(fp_shared_release)) != 0) {
        return;
    }

    long ps = sysconf(_SC_PAGESIZE);
    size_t page_size = (ps > 0) ? (size_t)ps : 4096;

    g_mw_single_col_nav = (fn_mw_single_col_nav)p_single_col_nav;
    g_app_quit = (fn_app_quit)p_app_quit;
    g_install_native_filter = (fn_install_native_filter)p_install_filter;
    g_select_tab_item = (fn_select_tab_item)p_select_tab;
    g_locate_next_unread = (fn_locate_next_unread)p_locate_unread;
    g_get_sessions = (fn_get_sessions)p_get_sessions;
    g_select_next_unread = (fn_select_next_unread)p_select_unread;
    g_select_session = (fn_select_session)p_select_session;
    g_switch_list_key = (fn_switch_list_key)p_switch_list_key;
    g_shared_weak_release = (fn_shared_weak_release)p_shared_release;
    g_qcoreapp_self_ptr = (void **)(base + OFF_QCOREAPP_SELF);
    g_qcoreapp_main_thread_ptr = (void **)(base + OFF_QCOREAPP_MAIN_THREAD);

    g_orig_mw_dtor = (fn_mw_dtor)install_dtor_trampoline(
        p_dtor, base + OFF_MAINWINDOW_VTABLE_BASE, (void *)hooked_mainwindow_dtor, page_size);
    if (!g_orig_mw_dtor) {
        return;
    }

    g_orig_mw_init_tabbar = (fn_mw_init_tabbar)install_simple_trampoline(
        p_init_tabbar, INIT_TABBAR_STOLEN_LEN, (void *)hooked_mainwindow_init_tabbar, page_size);
    g_orig_mw_close_to_tray = (fn_mw_close_to_tray)install_simple_trampoline(
        p_close_to_tray,
        CLOSE_TO_TRAY_STOLEN_LEN,
        (void *)hooked_mainwindow_close_to_tray,
        page_size);
    g_orig_mw_drawer_cmd = (fn_mw_drawer_cmd)install_simple_trampoline(
        p_drawer_cmd,
        DRAWER_CMD_STOLEN_LEN,
        (void *)hooked_mainwindow_drawer_cmd,
        page_size);
}
