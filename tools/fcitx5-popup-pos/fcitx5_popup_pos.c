/*
 * fcitx5_popup_pos.c — LD_PRELOAD popup positioning helper for fcitx5 classicui (X11).
 *
 * Pure dynamic-symbol interposition (no binary offsets, resilient across fcitx5 upgrades):
 *   - Observes XCBInputWindow creation ("Fcitx5 Input Window") via xcb_icccm_set_wm_name.
 *   - Observes popup window (width, height) via xcb_configure_window.
 *   - Observes RandR / Xinerama screen rects via xcb_randr_get_crtc_info_reply /
 *     xcb_xinerama_query_screens_reply (falling back to xcb_get_setup root screen).
 *   - Observes InputContext::cursorRect() right before XCBInputWindow::updatePosition
 *     calls xcb_aux_configure_window(conn, win, X|Y|STACK_MODE, &params).
 *   - Applies workarea dock reserve + bottom/right retreat margins so the candidate
 *     window flips above the cursor or retreats left well before touching screen edges
 *     or overlapping the bottom dock.
 *
 * Environment overrides (all optional, physical pixels, >= 0):
 *   FCITX5_POPUP_DOCK_HEIGHT    Bottom dock reserve (default auto: 80 on >1440p, 40 on <=1440p)
 *   FCITX5_POPUP_BOTTOM_MARGIN  Extra bottom retreat margin (default auto: 120 / 60, ~3 lines)
 *   FCITX5_POPUP_RIGHT_MARGIN   Extra right retreat margin  (default auto: 120 / 60)
 *   FCITX5_POPUP_POS_DISABLE=1  Disable adjustment completely
 *   FCITX5_POPUP_POS_DEBUG=1    Log positioning adjustments to stderr
 */

#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include <xcb/randr.h>
#include <xcb/xcb.h>
#include <xcb/xcb_aux.h>
#include <xcb/xcb_icccm.h>
#include <xcb/xinerama.h>

#define MAX_SCREENS 16
#define FCITX5_INPUT_WIN_NAME "Fcitx5 Input Window"
#define FCITX5_INPUT_WIN_NAME_LEN 19

/* Matches .config/qtile/amos_qtile/desktop.py ResponsiveBottomGap (40 logical px). */
#define DEFAULT_LOGICAL_DOCK_HEIGHT   40
#define DEFAULT_LOGICAL_BOTTOM_MARGIN 60
#define DEFAULT_LOGICAL_RIGHT_MARGIN  60

typedef struct {
    int32_t x;
    int32_t y;
    int32_t width;
    int32_t height;
} Fcitx5ScreenRect;

typedef struct {
    int32_t x1;
    int32_t y1;
    int32_t x2;
    int32_t y2;
} Fcitx5CursorRect;

typedef struct {
    int32_t dock_height;   /* < 0 => auto */
    int32_t bottom_margin; /* < 0 => auto */
    int32_t right_margin;  /* < 0 => auto */
} Fcitx5PopupMargins;

static int32_t parse_nonneg_env(const char *name) {
    const char *v = getenv(name);
    if (!v || !*v) {
        return -1;
    }
    errno = 0;
    char *end = NULL;
    long val = strtol(v, &end, 10);
    if (errno != 0 || end == v || *end != '\0' || val < 0 || val > 10000) {
        return -1;
    }
    return (int32_t)val;
}

static Fcitx5PopupMargins load_margins_from_env(void) {
    Fcitx5PopupMargins m;
    m.dock_height = parse_nonneg_env("FCITX5_POPUP_DOCK_HEIGHT");
    m.bottom_margin = parse_nonneg_env("FCITX5_POPUP_BOTTOM_MARGIN");
    m.right_margin = parse_nonneg_env("FCITX5_POPUP_RIGHT_MARGIN");
    return m;
}

static int64_t manhattan_distance_to_rect(int32_t px, int32_t py, const Fcitx5ScreenRect *r) {
    int64_t dx = 0;
    int64_t dy = 0;
    int64_t x2 = (int64_t)r->x + (int64_t)r->width;
    int64_t y2 = (int64_t)r->y + (int64_t)r->height;
    if (px < r->x) {
        dx = (int64_t)r->x - px;
    } else if (px > x2) {
        dx = (int64_t)px - x2;
    }
    if (py < r->y) {
        dy = (int64_t)r->y - py;
    } else if (py > y2) {
        dy = (int64_t)py - y2;
    }
    return dx + dy;
}

/*
 * Pure popup positioning calculation (exported for offline unit testing).
 *
 * Returns true and writes (*out_x, *out_y) when positioning should be overridden,
 * or false to leave native fcitx5 coordinates untouched.
 */
bool fcitx5_compute_popup_pos(
    const Fcitx5ScreenRect *screens,
    int screen_count,
    Fcitx5CursorRect cursor,
    int32_t popup_w,
    int32_t popup_h,
    Fcitx5PopupMargins margins,
    int32_t *out_x,
    int32_t *out_y
) {
    if (!screens || screen_count <= 0 || popup_w <= 0 || popup_h <= 0 || !out_x || !out_y) {
        return false;
    }
    if (cursor.x1 == 0 && cursor.y1 == 0 && cursor.x2 == 0 && cursor.y2 == 0) {
        return false;
    }

    const Fcitx5ScreenRect *best = NULL;
    int64_t best_dist = INT64_MAX;
    for (int i = 0; i < screen_count; i++) {
        if (screens[i].width <= 0 || screens[i].height <= 0) {
            continue;
        }
        int64_t d = manhattan_distance_to_rect(cursor.x1, cursor.y1, &screens[i]);
        if (d < best_dist) {
            best_dist = d;
            best = &screens[i];
        }
    }
    if (!best) {
        return false;
    }

    const int32_t sx = best->x;
    const int32_t sy = best->y;
    const int32_t sw = best->width;
    const int32_t sh = best->height;
    const int32_t hi_scale = (sh > 1440) ? 2 : 1;

    int32_t dock = (margins.dock_height >= 0)
        ? margins.dock_height
        : (DEFAULT_LOGICAL_DOCK_HEIGHT * hi_scale);
    if (dock >= sh) {
        dock = 0;
    }
    const int32_t bmargin = (margins.bottom_margin >= 0)
        ? margins.bottom_margin
        : (DEFAULT_LOGICAL_BOTTOM_MARGIN * hi_scale);
    const int32_t rmargin = (margins.right_margin >= 0)
        ? margins.right_margin
        : (DEFAULT_LOGICAL_RIGHT_MARGIN * hi_scale);

    const int32_t work_bottom = sy + sh - dock;
    int32_t safe_bottom = work_bottom - bmargin;
    if (safe_bottom < sy) {
        safe_bottom = sy;
    }

    int32_t safe_right = sx + sw - rmargin;
    if (safe_right < sx) {
        safe_right = sx;
    }

    /* Horizontal placement: align to cursor left, retreat left early before right margin. */
    int32_t x = cursor.x1;
    if (x < sx) {
        x = sx;
    }
    if (x + popup_w > safe_right) {
        x = safe_right - popup_w;
        if (x < sx) {
            x = sx;
        }
    }
    if (x + popup_w > sx + sw) {
        x = sx + sw - popup_w;
        if (x < sx) {
            x = sx;
        }
    }

    /* Vertical placement: below cursor by default; flip cleanly above cursor once
     * placing below would enter the bottom retreat zone (dock + ~3 lines). */
    const int32_t cursor_h = (cursor.y2 > cursor.y1) ? (cursor.y2 - cursor.y1) : 0;
    const int32_t below_y = (cursor_h > 0)
        ? (cursor.y1 + cursor_h)
        : (cursor.y1 + 10 * hi_scale);
    const int32_t above_y = (cursor_h > 0)
        ? (cursor.y1 - popup_h)
        : (cursor.y1 - popup_h - 40 * hi_scale);

    int32_t y;
    if (cursor.y1 < sy) {
        y = sy;
    } else if (below_y + popup_h > safe_bottom) {
        int32_t space_above = cursor.y1 - sy;
        int32_t space_below = work_bottom - below_y;
        if (above_y >= sy || space_above >= space_below) {
            y = above_y;
            if (y < sy) {
                y = sy;
            }
            if (y + popup_h > work_bottom) {
                int32_t max_y = work_bottom - popup_h;
                y = (max_y < sy) ? sy : max_y;
            }
        } else {
            y = below_y;
            if (y + popup_h > work_bottom) {
                int32_t max_y = work_bottom - popup_h;
                y = (max_y < sy) ? sy : max_y;
            }
        }
    } else {
        y = below_y;
    }

    *out_x = x;
    *out_y = y;
    return true;
}

#ifndef FCITX5_POPUP_POS_UNIT_TEST

static int g_is_fcitx5 = -1;
static int g_debug = -1;
static int g_disabled = -1;

static xcb_window_t g_input_win = XCB_NONE;
static int32_t g_popup_w = 0;
static int32_t g_popup_h = 0;

static Fcitx5ScreenRect g_screens[MAX_SCREENS];
static int g_screen_count = 0;

static _Thread_local Fcitx5CursorRect g_last_cursor = {0, 0, 0, 0};
static _Thread_local bool g_has_cursor = false;

static int is_fcitx5_process(void) {
    if (g_is_fcitx5 >= 0) {
        return g_is_fcitx5;
    }
    char path[PATH_MAX];
    ssize_t n = readlink("/proc/self/exe", path, sizeof(path) - 1);
    if (n <= 0) {
        g_is_fcitx5 = 0;
        return 0;
    }
    path[n] = '\0';
    const char *base = strrchr(path, '/');
    base = base ? base + 1 : path;
    g_is_fcitx5 = (strcmp(base, "fcitx5") == 0) ? 1 : 0;
    return g_is_fcitx5;
}

static int is_disabled(void) {
    if (g_disabled >= 0) {
        return g_disabled;
    }
    const char *v = getenv("FCITX5_POPUP_POS_DISABLE");
    g_disabled = (v && v[0] != '\0' && strcmp(v, "0") != 0) ? 1 : 0;
    return g_disabled;
}

static int is_debug(void) {
    if (g_debug >= 0) {
        return g_debug;
    }
    const char *v = getenv("FCITX5_POPUP_POS_DEBUG");
    g_debug = (v && v[0] != '\0' && strcmp(v, "0") != 0) ? 1 : 0;
    return g_debug;
}

static void *resolve_sym(const char *sym, const char *soname) {
    void *fn = dlsym(RTLD_NEXT, sym);
    if (fn) {
        return fn;
    }
    if (soname) {
        void *h = dlopen(soname, RTLD_NOLOAD | RTLD_LAZY);
        if (!h) {
            h = dlopen(soname, RTLD_LAZY | RTLD_LOCAL);
        }
        if (h) {
            fn = dlsym(h, sym);
        }
    }
    return fn;
}

static void record_screen_rect(int32_t x, int32_t y, int32_t w, int32_t h) {
    if (w <= 0 || h <= 0) {
        return;
    }
    for (int i = 0; i < g_screen_count; i++) {
        if (g_screens[i].x == x && g_screens[i].y == y &&
            g_screens[i].width == w && g_screens[i].height == h) {
            return;
        }
    }
    if (g_screen_count < MAX_SCREENS) {
        g_screens[g_screen_count].x = x;
        g_screens[g_screen_count].y = y;
        g_screens[g_screen_count].width = w;
        g_screens[g_screen_count].height = h;
        g_screen_count++;
    }
}

/* --- Interposed dynamic symbols --- */

const Fcitx5CursorRect *_ZNK5fcitx12InputContext10cursorRectEv(const void *self) {
    typedef const Fcitx5CursorRect *(*fn_t)(const void *);
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym(
            "_ZNK5fcitx12InputContext10cursorRectEv",
            "libFcitx5Core.so.7"
        );
    }
    const Fcitx5CursorRect *rect = real_fn ? real_fn(self) : NULL;
    if (rect && is_fcitx5_process() && !is_disabled()) {
        g_last_cursor = *rect;
        g_has_cursor = true;
    }
    return rect;
}

xcb_void_cookie_t xcb_icccm_set_wm_name(
    xcb_connection_t *c,
    xcb_window_t window,
    xcb_atom_t encoding,
    uint8_t format,
    uint32_t name_len,
    const char *name
) {
    typedef xcb_void_cookie_t (*fn_t)(
        xcb_connection_t *, xcb_window_t, xcb_atom_t, uint8_t, uint32_t, const char *
    );
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym("xcb_icccm_set_wm_name", "libxcb-icccm.so.4");
    }
    if (is_fcitx5_process() && !is_disabled() && name &&
        name_len == FCITX5_INPUT_WIN_NAME_LEN &&
        memcmp(name, FCITX5_INPUT_WIN_NAME, FCITX5_INPUT_WIN_NAME_LEN) == 0) {
        g_input_win = window;
        g_popup_w = 0;
        g_popup_h = 0;
        if (is_debug()) {
            fprintf(stderr, "[fcitx5_popup_pos] tracked input window 0x%x\n", window);
        }
    }
    if (!real_fn) {
        xcb_void_cookie_t zero = {0};
        return zero;
    }
    return real_fn(c, window, encoding, format, name_len, name);
}

xcb_void_cookie_t xcb_destroy_window(xcb_connection_t *c, xcb_window_t window) {
    typedef xcb_void_cookie_t (*fn_t)(xcb_connection_t *, xcb_window_t);
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym("xcb_destroy_window", "libxcb.so.1");
    }
    if (is_fcitx5_process() && window != XCB_NONE && window == g_input_win) {
        g_input_win = XCB_NONE;
        g_popup_w = 0;
        g_popup_h = 0;
    }
    if (!real_fn) {
        xcb_void_cookie_t zero = {0};
        return zero;
    }
    return real_fn(c, window);
}

xcb_void_cookie_t xcb_configure_window(
    xcb_connection_t *c,
    xcb_window_t window,
    uint16_t value_mask,
    const void *value_list
) {
    typedef xcb_void_cookie_t (*fn_t)(
        xcb_connection_t *, xcb_window_t, uint16_t, const void *
    );
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym("xcb_configure_window", "libxcb.so.1");
    }
    if (is_fcitx5_process() && !is_disabled() &&
        window != XCB_NONE && window == g_input_win && value_list &&
        (value_mask & (XCB_CONFIG_WINDOW_WIDTH | XCB_CONFIG_WINDOW_HEIGHT))) {
        const uint32_t *vals = (const uint32_t *)value_list;
        int idx = 0;
        if (value_mask & XCB_CONFIG_WINDOW_X) idx++;
        if (value_mask & XCB_CONFIG_WINDOW_Y) idx++;
        if (value_mask & XCB_CONFIG_WINDOW_WIDTH) {
            g_popup_w = (int32_t)vals[idx++];
        }
        if (value_mask & XCB_CONFIG_WINDOW_HEIGHT) {
            g_popup_h = (int32_t)vals[idx++];
        }
    }
    if (!real_fn) {
        xcb_void_cookie_t zero = {0};
        return zero;
    }
    return real_fn(c, window, value_mask, value_list);
}

xcb_randr_get_screen_resources_current_reply_t *
xcb_randr_get_screen_resources_current_reply(
    xcb_connection_t *c,
    xcb_randr_get_screen_resources_current_cookie_t cookie,
    xcb_generic_error_t **e
) {
    typedef xcb_randr_get_screen_resources_current_reply_t *(*fn_t)(
        xcb_connection_t *,
        xcb_randr_get_screen_resources_current_cookie_t,
        xcb_generic_error_t **
    );
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym(
            "xcb_randr_get_screen_resources_current_reply",
            "libxcb-randr.so.0"
        );
    }
    xcb_randr_get_screen_resources_current_reply_t *reply =
        real_fn ? real_fn(c, cookie, e) : NULL;
    if (reply && is_fcitx5_process() && !is_disabled()) {
        g_screen_count = 0;
    }
    return reply;
}

xcb_randr_get_screen_resources_reply_t *
xcb_randr_get_screen_resources_reply(
    xcb_connection_t *c,
    xcb_randr_get_screen_resources_cookie_t cookie,
    xcb_generic_error_t **e
) {
    typedef xcb_randr_get_screen_resources_reply_t *(*fn_t)(
        xcb_connection_t *,
        xcb_randr_get_screen_resources_cookie_t,
        xcb_generic_error_t **
    );
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym(
            "xcb_randr_get_screen_resources_reply",
            "libxcb-randr.so.0"
        );
    }
    xcb_randr_get_screen_resources_reply_t *reply =
        real_fn ? real_fn(c, cookie, e) : NULL;
    if (reply && is_fcitx5_process() && !is_disabled()) {
        g_screen_count = 0;
    }
    return reply;
}

xcb_randr_get_crtc_info_reply_t *
xcb_randr_get_crtc_info_reply(
    xcb_connection_t *c,
    xcb_randr_get_crtc_info_cookie_t cookie,
    xcb_generic_error_t **e
) {
    typedef xcb_randr_get_crtc_info_reply_t *(*fn_t)(
        xcb_connection_t *, xcb_randr_get_crtc_info_cookie_t, xcb_generic_error_t **
    );
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym(
            "xcb_randr_get_crtc_info_reply",
            "libxcb-randr.so.0"
        );
    }
    xcb_randr_get_crtc_info_reply_t *reply = real_fn ? real_fn(c, cookie, e) : NULL;
    if (reply && is_fcitx5_process() && !is_disabled()) {
        record_screen_rect(reply->x, reply->y, reply->width, reply->height);
    }
    return reply;
}

xcb_xinerama_query_screens_reply_t *
xcb_xinerama_query_screens_reply(
    xcb_connection_t *c,
    xcb_xinerama_query_screens_cookie_t cookie,
    xcb_generic_error_t **e
) {
    typedef xcb_xinerama_query_screens_reply_t *(*fn_t)(
        xcb_connection_t *, xcb_xinerama_query_screens_cookie_t, xcb_generic_error_t **
    );
    typedef xcb_xinerama_screen_info_iterator_t (*iter_fn_t)(
        const xcb_xinerama_query_screens_reply_t *
    );
    typedef void (*next_fn_t)(xcb_xinerama_screen_info_iterator_t *);

    static fn_t real_fn = NULL;
    static iter_fn_t iter_fn = NULL;
    static next_fn_t next_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym(
            "xcb_xinerama_query_screens_reply",
            "libxcb-xinerama.so.0"
        );
    }
    xcb_xinerama_query_screens_reply_t *reply = real_fn ? real_fn(c, cookie, e) : NULL;
    if (reply && is_fcitx5_process() && !is_disabled()) {
        if (!iter_fn) {
            iter_fn = (iter_fn_t)resolve_sym(
                "xcb_xinerama_query_screens_screen_info_iterator",
                "libxcb-xinerama.so.0"
            );
        }
        if (!next_fn) {
            next_fn = (next_fn_t)resolve_sym(
                "xcb_xinerama_screen_info_next",
                "libxcb-xinerama.so.0"
            );
        }
        if (iter_fn && next_fn) {
            g_screen_count = 0;
            xcb_xinerama_screen_info_iterator_t it = iter_fn(reply);
            while (it.rem > 0 && it.data) {
                record_screen_rect(
                    it.data->x_org, it.data->y_org, it.data->width, it.data->height
                );
                next_fn(&it);
            }
        }
    }
    return reply;
}

static void fallback_query_geometry(xcb_connection_t *c, xcb_window_t win) {
    typedef xcb_get_geometry_cookie_t (*req_t)(xcb_connection_t *, xcb_drawable_t);
    typedef xcb_get_geometry_reply_t *(*rep_t)(
        xcb_connection_t *, xcb_get_geometry_cookie_t, xcb_generic_error_t **
    );
    static req_t req_fn = NULL;
    static rep_t rep_fn = NULL;
    if (!req_fn) {
        req_fn = (req_t)resolve_sym("xcb_get_geometry", "libxcb.so.1");
    }
    if (!rep_fn) {
        rep_fn = (rep_t)resolve_sym("xcb_get_geometry_reply", "libxcb.so.1");
    }
    if (!req_fn || !rep_fn) {
        return;
    }
    xcb_get_geometry_reply_t *geo = rep_fn(c, req_fn(c, win), NULL);
    if (geo) {
        if (geo->width > 1 && geo->height > 1) {
            g_popup_w = geo->width;
            g_popup_h = geo->height;
        }
        free(geo);
    }
}

static bool fallback_root_screen(xcb_connection_t *c, Fcitx5ScreenRect *out) {
    typedef const xcb_setup_t *(*setup_t)(xcb_connection_t *);
    typedef xcb_screen_iterator_t (*roots_t)(const xcb_setup_t *);
    static setup_t setup_fn = NULL;
    static roots_t roots_fn = NULL;
    if (!setup_fn) {
        setup_fn = (setup_t)resolve_sym("xcb_get_setup", "libxcb.so.1");
    }
    if (!roots_fn) {
        roots_fn = (roots_t)resolve_sym("xcb_setup_roots_iterator", "libxcb.so.1");
    }
    if (!setup_fn || !roots_fn) {
        return false;
    }
    const xcb_setup_t *setup = setup_fn(c);
    if (!setup) {
        return false;
    }
    xcb_screen_iterator_t it = roots_fn(setup);
    if (!it.data || it.data->width_in_pixels == 0 || it.data->height_in_pixels == 0) {
        return false;
    }
    out->x = 0;
    out->y = 0;
    out->width = it.data->width_in_pixels;
    out->height = it.data->height_in_pixels;
    return true;
}

xcb_void_cookie_t xcb_aux_configure_window(
    xcb_connection_t *c,
    xcb_window_t window,
    uint16_t mask,
    const xcb_params_configure_window_t *params
) {
    typedef xcb_void_cookie_t (*fn_t)(
        xcb_connection_t *,
        xcb_window_t,
        uint16_t,
        const xcb_params_configure_window_t *
    );
    static fn_t real_fn = NULL;
    if (!real_fn) {
        real_fn = (fn_t)resolve_sym("xcb_aux_configure_window", "libxcb-util.so.1");
    }
    if (!real_fn) {
        xcb_void_cookie_t zero = {0};
        return zero;
    }

    const uint16_t xy_mask = XCB_CONFIG_WINDOW_X | XCB_CONFIG_WINDOW_Y;
    if (is_fcitx5_process() && !is_disabled() && params && g_has_cursor &&
        window != XCB_NONE && window == g_input_win && (mask & xy_mask) == xy_mask) {
        if (g_popup_w <= 1 || g_popup_h <= 1) {
            fallback_query_geometry(c, window);
        }

        const Fcitx5ScreenRect *screens = g_screens;
        int count = g_screen_count;
        Fcitx5ScreenRect fallback;
        if (count <= 0 && fallback_root_screen(c, &fallback)) {
            screens = &fallback;
            count = 1;
        }

        int32_t new_x = params->x;
        int32_t new_y = params->y;
        Fcitx5PopupMargins margins = load_margins_from_env();
        if (fcitx5_compute_popup_pos(
                screens, count, g_last_cursor, g_popup_w, g_popup_h, margins, &new_x, &new_y)) {
            if (is_debug()) {
                fprintf(
                    stderr,
                    "[fcitx5_popup_pos] cursor=(%d,%d,%d,%d) popup=%dx%d orig=(%d,%d) -> (%d,%d)\n",
                    g_last_cursor.x1, g_last_cursor.y1, g_last_cursor.x2, g_last_cursor.y2,
                    g_popup_w, g_popup_h, params->x, params->y, new_x, new_y
                );
            }
            xcb_params_configure_window_t adjusted = *params;
            adjusted.x = new_x;
            adjusted.y = new_y;
            return real_fn(c, window, mask, &adjusted);
        }
    }

    return real_fn(c, window, mask, params);
}

#endif /* !FCITX5_POPUP_POS_UNIT_TEST */
