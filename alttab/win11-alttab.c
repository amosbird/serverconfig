/*
 * win11-alttab: Windows 11-style X11 Alt+Tab window switcher daemon.
 *
 * Single-process native C daemon with:
 * - Zero-latency XGrabKey / XGrabKeyboard (no fork, no IPC hops)
 * - Current-workspace EWMH filtering + strict MRU history
 * - Instant A<->B tap switching (<85ms) without HUD flash
 * - Hardware XComposite + XRender live thumbnails cached in RAM (persists when minimized)
 * - HiDPI Cairo + Pango ARGB32 Windows 11 dark acrylic card grid
 */

#define _GNU_SOURCE

#include <X11/Xatom.h>
#include <X11/Xlib.h>
#include <X11/Xresource.h>
#include <X11/Xutil.h>
#include <X11/extensions/Xcomposite.h>
#include <X11/extensions/Xrandr.h>
#include <X11/extensions/Xrender.h>
#include <X11/keysym.h>
#include <cairo/cairo-xlib.h>
#include <cairo/cairo.h>
#include <ctype.h>
#include <errno.h>
#include <math.h>
#include <pango/pangocairo.h>
#include <poll.h>
#include <signal.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#define MAX_CACHED_WINS 128
#define MAX_SESSION_WINS 64
#define MAX_MOD_CODES 16
#define HUD_DELAY_MS 85
#define WATCHDOG_MS 60
#define GRAB_RETRY_MS 1000
#define ACTIVE_REFRESH_MS 2500
#define THUMB_MAX_W 520
#define THUMB_MAX_H 320
#define ICON_TARGET_PX 48

typedef struct {
    Window wid;
    cairo_surface_t *thumb;
    int thumb_w;
    int thumb_h;
    int64_t thumb_ts_ms;
    cairo_surface_t *icon;
    int icon_w;
    int icon_h;
    bool icon_loaded;
} WinCache;

typedef struct {
    Window wid;
    char title[256];
    char app[128];
    bool minimized;
    bool urgent;
    /* Layout rect inside HUD window (pixels) */
    double cx, cy, cw, ch;
    double close_x, close_y, close_w, close_h;
} SwitchItem;

typedef struct {
    int x, y, w, h;
} Rect;

typedef struct {
    Display *dpy;
    int screen;
    Window root;
    Visual *argb_visual;
    Colormap argb_colormap;
    int argb_depth;
    XRenderPictFormat *fmt_24;
    XRenderPictFormat *fmt_32;
    bool has_composite;
    bool has_randr;
    int rr_event_base;
    double scale;

    /* Single-instance selection */
    Window owner_win;
    Atom atom_instance;
    Atom atom_resource_manager;

    /* EWMH / ICCCM atoms */
    Atom atom_active_window;
    Atom atom_client_list;
    Atom atom_client_list_stacking;
    Atom atom_current_desktop;
    Atom atom_wm_desktop;
    Atom atom_wm_state;
    Atom atom_wm_name;
    Atom atom_utf8_string;
    Atom atom_wm_window_type;
    Atom atom_wm_icon;
    Atom atom_state_skip_taskbar;
    Atom atom_state_hidden;
    Atom atom_state_demands_attention;
    Atom atom_type_desktop;
    Atom atom_type_dock;
    Atom atom_type_toolbar;
    Atom atom_type_menu;
    Atom atom_type_utility;
    Atom atom_type_splash;
    Atom atom_type_dropdown;
    Atom atom_type_popup;
    Atom atom_type_tooltip;
    Atom atom_type_notification;
    Atom atom_type_combo;
    Atom atom_type_dnd;
    Atom atom_wm_protocols;
    Atom atom_wm_delete_window;

    /* Keycodes */
    KeyCode tab_code;
    KeyCode alt_codes[MAX_MOD_CODES];
    int alt_code_count;
    bool keys_grabbed;
    int64_t next_grab_retry_ms;

    /* MRU & thumbnail cache */
    Window mru[MAX_CACHED_WINS];
    int mru_count;
    Window last_active_win;
    int64_t next_active_refresh_ms;
    WinCache cache[MAX_CACHED_WINS];
    int cache_count;

    /* Active Alt+Tab session */
    bool session_active;
    bool hud_visible;
    bool kbd_grabbed;
    bool ptr_grabbed;
    int64_t hud_show_at_ms;
    int64_t next_watchdog_ms;
    long session_desktop;
    SwitchItem items[MAX_SESSION_WINS];
    int item_count;
    int selected;
    int hovered;
    bool hover_close;
    bool mouse_armed;
    int init_ptr_x;
    int init_ptr_y;

    /* HUD window & offscreen buffer */
    Window hud_win;
    int hud_x, hud_y, hud_w, hud_h;
    int grid_cols;
    double shadow_pad;
    double panel_x, panel_y, panel_w, panel_h;
} App;

static volatile sig_atomic_t g_quit = 0;
static volatile int g_x11_last_error = 0;

static void on_signal(int sig) {
    (void)sig;
    g_quit = 1;
}

static int x11_error_handler(Display *dpy, XErrorEvent *ev) {
    (void)dpy;
    g_x11_last_error = ev->error_code;
    return 0;
}

static int64_t now_ms(void) {
    struct timespec ts;
    clock_gettime(CLOCK_MONOTONIC, &ts);
    return (int64_t)ts.tv_sec * 1000LL + ts.tv_nsec / 1000000LL;
}

static double clamp_d(double v, double lo, double hi) {
    return v < lo ? lo : (v > hi ? hi : v);
}

static double detect_dpi_scale(Display *dpy, int screen) {
    double dpi = 96.0;
    Atom actual_type = None;
    int actual_fmt = 0;
    unsigned long nitems = 0, bytes_after = 0;
    unsigned char *prop_data = NULL;
    const char *xrm_str = NULL;
    if (XGetWindowProperty(
            dpy, RootWindow(dpy, screen), XA_RESOURCE_MANAGER, 0, 65536, False, XA_STRING,
            &actual_type, &actual_fmt, &nitems, &bytes_after, &prop_data) == Success) {
        if (prop_data && actual_fmt == 8 && nitems > 0)
            xrm_str = (const char *)prop_data;
    } else {
        xrm_str = XResourceManagerString(dpy);
    }
    if (xrm_str) {
        XrmInitialize();
        XrmDatabase db = XrmGetStringDatabase(xrm_str);
        if (db) {
            char *type = NULL;
            XrmValue val;
            if (XrmGetResource(db, "Xft.dpi", "Xft.Dpi", &type, &val) && val.addr) {
                double parsed = atof(val.addr);
                if (parsed >= 72.0 && parsed <= 480.0)
                    dpi = parsed;
            }
            XrmDestroyDatabase(db);
        }
    }
    if (prop_data)
        XFree(prop_data);
    if (dpi == 96.0) {
        int px = DisplayWidth(dpy, screen);
        int mm = DisplayWidthMM(dpy, screen);
        if (mm > 0) {
            double calc = (double)px * 25.4 / (double)mm;
            if (calc >= 144.0)
                dpi = calc;
        }
    }
    return clamp_d(dpi / 96.0, 1.0, 3.0);
}

static bool init_argb_visual(App *app) {
    XVisualInfo tmpl;
    memset(&tmpl, 0, sizeof(tmpl));
    tmpl.screen = app->screen;
    tmpl.depth = 32;
    tmpl.class = TrueColor;
    int n = 0;
    XVisualInfo *list = XGetVisualInfo(
        app->dpy, VisualScreenMask | VisualDepthMask | VisualClassMask, &tmpl, &n);
    if (list) {
        for (int i = 0; i < n; ++i) {
            XRenderPictFormat *pf = XRenderFindVisualFormat(app->dpy, list[i].visual);
            if (pf && pf->type == PictTypeDirect && pf->direct.alphaMask) {
                app->argb_visual = list[i].visual;
                app->argb_depth = 32;
                app->argb_colormap = XCreateColormap(
                    app->dpy, app->root, app->argb_visual, AllocNone);
                XFree(list);
                return true;
            }
        }
        XFree(list);
    }
    app->argb_visual = DefaultVisual(app->dpy, app->screen);
    app->argb_depth = DefaultDepth(app->dpy, app->screen);
    app->argb_colormap = DefaultColormap(app->dpy, app->screen);
    return false;
}

static void init_atoms(App *app) {
    Display *d = app->dpy;
    app->atom_instance = XInternAtom(d, "_AMOS_WIN11_ALTTAB_OWNER", False);
    app->atom_resource_manager = XInternAtom(d, "RESOURCE_MANAGER", False);
    app->atom_active_window = XInternAtom(d, "_NET_ACTIVE_WINDOW", False);
    app->atom_client_list = XInternAtom(d, "_NET_CLIENT_LIST", False);
    app->atom_client_list_stacking = XInternAtom(d, "_NET_CLIENT_LIST_STACKING", False);
    app->atom_current_desktop = XInternAtom(d, "_NET_CURRENT_DESKTOP", False);
    app->atom_wm_desktop = XInternAtom(d, "_NET_WM_DESKTOP", False);
    app->atom_wm_state = XInternAtom(d, "_NET_WM_STATE", False);
    app->atom_wm_name = XInternAtom(d, "_NET_WM_NAME", False);
    app->atom_utf8_string = XInternAtom(d, "UTF8_STRING", False);
    app->atom_wm_window_type = XInternAtom(d, "_NET_WM_WINDOW_TYPE", False);
    app->atom_wm_icon = XInternAtom(d, "_NET_WM_ICON", False);
    app->atom_state_skip_taskbar = XInternAtom(d, "_NET_WM_STATE_SKIP_TASKBAR", False);
    app->atom_state_hidden = XInternAtom(d, "_NET_WM_STATE_HIDDEN", False);
    app->atom_state_demands_attention =
        XInternAtom(d, "_NET_WM_STATE_DEMANDS_ATTENTION", False);
    app->atom_type_desktop = XInternAtom(d, "_NET_WM_WINDOW_TYPE_DESKTOP", False);
    app->atom_type_dock = XInternAtom(d, "_NET_WM_WINDOW_TYPE_DOCK", False);
    app->atom_type_toolbar = XInternAtom(d, "_NET_WM_WINDOW_TYPE_TOOLBAR", False);
    app->atom_type_menu = XInternAtom(d, "_NET_WM_WINDOW_TYPE_MENU", False);
    app->atom_type_utility = XInternAtom(d, "_NET_WM_WINDOW_TYPE_UTILITY", False);
    app->atom_type_splash = XInternAtom(d, "_NET_WM_WINDOW_TYPE_SPLASH", False);
    app->atom_type_dropdown = XInternAtom(d, "_NET_WM_WINDOW_TYPE_DROPDOWN_MENU", False);
    app->atom_type_popup = XInternAtom(d, "_NET_WM_WINDOW_TYPE_POPUP_MENU", False);
    app->atom_type_tooltip = XInternAtom(d, "_NET_WM_WINDOW_TYPE_TOOLTIP", False);
    app->atom_type_notification = XInternAtom(d, "_NET_WM_WINDOW_TYPE_NOTIFICATION", False);
    app->atom_type_combo = XInternAtom(d, "_NET_WM_WINDOW_TYPE_COMBO", False);
    app->atom_type_dnd = XInternAtom(d, "_NET_WM_WINDOW_TYPE_DND", False);
    app->atom_wm_protocols = XInternAtom(d, "WM_PROTOCOLS", False);
    app->atom_wm_delete_window = XInternAtom(d, "WM_DELETE_WINDOW", False);
}

static void init_keycodes(App *app) {
    app->tab_code = XKeysymToKeycode(app->dpy, XK_Tab);
    app->alt_code_count = 0;
    XModifierKeymap *mm = XGetModifierMapping(app->dpy);
    if (mm) {
        int start = Mod1MapIndex * mm->max_keypermod;
        for (int i = 0; i < mm->max_keypermod; ++i) {
            KeyCode kc = mm->modifiermap[start + i];
            if (kc != 0 && app->alt_code_count < MAX_MOD_CODES)
                app->alt_codes[app->alt_code_count++] = kc;
        }
        XFreeModifiermap(mm);
    }
    if (app->alt_code_count == 0) {
        KeyCode al = XKeysymToKeycode(app->dpy, XK_Alt_L);
        KeyCode ar = XKeysymToKeycode(app->dpy, XK_Alt_R);
        if (al)
            app->alt_codes[app->alt_code_count++] = al;
        if (ar && ar != al)
            app->alt_codes[app->alt_code_count++] = ar;
    }
}

static bool get_prop_u32_array_allow_empty(
    Display *dpy, Window w, Atom prop, Atom req_type, unsigned long **out_data, unsigned long *out_n
) {
    *out_data = NULL;
    *out_n = 0;
    Atom actual_type = None;
    int actual_fmt = 0;
    unsigned long nitems = 0, bytes_after = 0;
    unsigned char *data = NULL;
    if (XGetWindowProperty(
            dpy, w, prop, 0, 65536, False, req_type,
            &actual_type, &actual_fmt, &nitems, &bytes_after, &data) != Success) {
        return false;
    }
    if (actual_type == None || actual_fmt != 32) {
        if (data)
            XFree(data);
        return false;
    }
    if (nitems == 0) {
        if (data)
            XFree(data);
        return true;
    }
    if (!data)
        return false;
    *out_data = (unsigned long *)data;
    *out_n = nitems;
    return true;
}

static bool get_prop_u32_array(
    Display *dpy, Window w, Atom prop, Atom req_type, unsigned long **out_data, unsigned long *out_n
) {
    if (!get_prop_u32_array_allow_empty(dpy, w, prop, req_type, out_data, out_n))
        return false;
    if (*out_n == 0) {
        if (*out_data) {
            XFree(*out_data);
            *out_data = NULL;
        }
        return false;
    }
    return true;
}

static long get_cardinal_prop(Display *dpy, Window w, Atom prop, long fallback) {
    unsigned long *data = NULL, n = 0;
    if (!get_prop_u32_array(dpy, w, prop, XA_CARDINAL, &data, &n))
        return fallback;
    long val = (long)data[0];
    XFree(data);
    return val;
}

static Window get_window_prop(Display *dpy, Window w, Atom prop) {
    unsigned long *data = NULL, n = 0;
    if (!get_prop_u32_array(dpy, w, prop, XA_WINDOW, &data, &n))
        return None;
    Window val = (Window)data[0];
    XFree(data);
    return val;
}

static void get_window_title_and_app(App *app, Window wid, char *title, size_t tsz, char *app_name, size_t asz) {
    title[0] = '\0';
    app_name[0] = '\0';

    XClassHint ch;
    if (XGetClassHint(app->dpy, wid, &ch)) {
        const char *best = (ch.res_class && ch.res_class[0]) ? ch.res_class : ch.res_name;
        if (best)
            snprintf(app_name, asz, "%s", best);
        if (ch.res_name)
            XFree(ch.res_name);
        if (ch.res_class)
            XFree(ch.res_class);
    }

    Atom actual_type = None;
    int actual_fmt = 0;
    unsigned long nitems = 0, bytes_after = 0;
    unsigned char *data = NULL;
    if (XGetWindowProperty(
            app->dpy, wid, app->atom_wm_name, 0, 1024, False, app->atom_utf8_string,
            &actual_type, &actual_fmt, &nitems, &bytes_after, &data) == Success &&
        data && nitems > 0) {
        size_t cp = nitems < tsz - 1 ? nitems : tsz - 1;
        memcpy(title, data, cp);
        title[cp] = '\0';
        XFree(data);
    } else {
        if (data)
            XFree(data);
        XTextProperty tp;
        if (XGetWMName(app->dpy, wid, &tp) && tp.value) {
            char **list = NULL;
            int cnt = 0;
            if (Xutf8TextPropertyToTextList(app->dpy, &tp, &list, &cnt) == Success &&
                cnt > 0 && list && list[0]) {
                snprintf(title, tsz, "%s", list[0]);
            } else {
                snprintf(title, tsz, "%s", (const char *)tp.value);
            }
            if (list)
                XFreeStringList(list);
            XFree(tp.value);
        }
    }

    if (!title[0])
        snprintf(title, tsz, "%s", app_name[0] ? app_name : "Window");
}

static long find_window_in_list(Window wid, const unsigned long *list, unsigned long n) {
    for (unsigned long i = 0; i < n; ++i) {
        if ((Window)list[i] == wid)
            return (long)i;
    }
    return -1;
}

static bool window_in_list(Window wid, const unsigned long *list, unsigned long n) {
    return find_window_in_list(wid, list, n) >= 0;
}

static bool is_disallowed_wm_type(App *app, Atom t) {
    return t == app->atom_type_desktop || t == app->atom_type_dock ||
           t == app->atom_type_toolbar || t == app->atom_type_menu ||
           t == app->atom_type_utility || t == app->atom_type_splash ||
           t == app->atom_type_dropdown || t == app->atom_type_popup ||
           t == app->atom_type_tooltip || t == app->atom_type_notification ||
           t == app->atom_type_combo || t == app->atom_type_dnd;
}

static bool is_eligible_window(
    App *app,
    Window wid,
    long target_desktop,
    const unsigned long *all_clients,
    unsigned long all_clients_n,
    bool *out_minimized,
    bool *out_urgent
) {
    if (wid == None || wid == app->hud_win || wid == app->owner_win)
        return false;

    long wdesk = get_cardinal_prop(app->dpy, wid, app->atom_wm_desktop, -2);
    if (wdesk != target_desktop && (uint32_t)wdesk != 0xFFFFFFFFU)
        return false;

    /* Check _NET_WM_STATE */
    bool minimized = false;
    bool urgent = false;
    unsigned long *states = NULL, sn = 0;
    if (get_prop_u32_array(app->dpy, wid, app->atom_wm_state, XA_ATOM, &states, &sn)) {
        for (unsigned long i = 0; i < sn; ++i) {
            Atom st = (Atom)states[i];
            if (st == app->atom_state_skip_taskbar) {
                XFree(states);
                return false;
            }
            if (st == app->atom_state_hidden)
                minimized = true;
            if (st == app->atom_state_demands_attention)
                urgent = true;
        }
        XFree(states);
    }

    /* Check _NET_WM_WINDOW_TYPE */
    unsigned long *types = NULL, tn = 0;
    if (get_prop_u32_array(app->dpy, wid, app->atom_wm_window_type, XA_ATOM, &types, &tn)) {
        for (unsigned long i = 0; i < tn; ++i) {
            if (is_disallowed_wm_type(app, (Atom)types[i])) {
                XFree(types);
                return false;
            }
        }
        XFree(types);
    }

    /* Check WM_HINTS.input == False (passive non-focusable overlays) */
    XWMHints *hints = XGetWMHints(app->dpy, wid);
    if (hints) {
        if ((hints->flags & InputHint) && !hints->input) {
            XFree(hints);
            return false;
        }
        if (hints->flags & XUrgencyHint)
            urgent = true;
        XFree(hints);
    }

    /* Skip transient child dialogs attached to another managed window */
    Window trans_for = None;
    if (XGetTransientForHint(app->dpy, wid, &trans_for) &&
        trans_for != None && trans_for != wid && trans_for != app->root &&
        window_in_list(trans_for, all_clients, all_clients_n)) {
        return false;
    }

    /* Also check map state if _NET_WM_STATE_HIDDEN wasn't set */
    XWindowAttributes attrs;
    g_x11_last_error = 0;
    if (XGetWindowAttributes(app->dpy, wid, &attrs)) {
        if (attrs.map_state == IsUnmapped)
            minimized = true;
    }

    if (out_minimized)
        *out_minimized = minimized;
    if (out_urgent)
        *out_urgent = urgent;
    return true;
}

static Window resolve_focus_owner(App *app, Window wid) {
    Window cur = wid;
    for (int depth = 0; depth < 8 && cur != None && cur != app->root; ++depth) {
        Window parent = None;
        if (!XGetTransientForHint(app->dpy, cur, &parent) ||
            parent == None || parent == cur || parent == app->root) {
            break;
        }
        cur = parent;
    }
    return cur;
}

/* ==================== Cache & Capture ==================== */

static WinCache *find_or_create_cache(App *app, Window wid) {
    for (int i = 0; i < app->cache_count; ++i) {
        if (app->cache[i].wid == wid)
            return &app->cache[i];
    }
    if (app->cache_count >= MAX_CACHED_WINS) {
        /* Evict oldest entry (index 0) */
        if (app->cache[0].thumb)
            cairo_surface_destroy(app->cache[0].thumb);
        if (app->cache[0].icon)
            cairo_surface_destroy(app->cache[0].icon);
        memmove(&app->cache[0], &app->cache[1], (MAX_CACHED_WINS - 1) * sizeof(WinCache));
        app->cache_count--;
    }
    WinCache *c = &app->cache[app->cache_count++];
    memset(c, 0, sizeof(*c));
    c->wid = wid;
    return c;
}

static WinCache *find_cache(App *app, Window wid) {
    for (int i = 0; i < app->cache_count; ++i) {
        if (app->cache[i].wid == wid)
            return &app->cache[i];
    }
    return NULL;
}

static void prune_cache_and_mru(App *app) {
    unsigned long *clients = NULL, n = 0;
    if (!get_prop_u32_array_allow_empty(
            app->dpy, app->root, app->atom_client_list, XA_WINDOW, &clients, &n)) {
        return;
    }

    int dst = 0;
    for (int i = 0; i < app->cache_count; ++i) {
        if (window_in_list(app->cache[i].wid, clients, n)) {
            if (dst != i)
                app->cache[dst] = app->cache[i];
            dst++;
        } else {
            if (app->cache[i].thumb)
                cairo_surface_destroy(app->cache[i].thumb);
            if (app->cache[i].icon)
                cairo_surface_destroy(app->cache[i].icon);
        }
    }
    app->cache_count = dst;

    int mdst = 0;
    for (int i = 0; i < app->mru_count; ++i) {
        if (window_in_list(app->mru[i], clients, n))
            app->mru[mdst++] = app->mru[i];
    }
    app->mru_count = mdst;
    if (clients)
        XFree(clients);
}

static void mru_promote(App *app, Window wid) {
    if (wid == None || wid == app->hud_win || wid == app->owner_win)
        return;
    wid = resolve_focus_owner(app, wid);
    int pos = -1;
    for (int i = 0; i < app->mru_count; ++i) {
        if (app->mru[i] == wid) {
            pos = i;
            break;
        }
    }
    if (pos == 0)
        return;
    if (pos > 0) {
        memmove(&app->mru[1], &app->mru[0], (size_t)pos * sizeof(Window));
        app->mru[0] = wid;
        return;
    }
    int move_n = app->mru_count < MAX_CACHED_WINS ? app->mru_count : MAX_CACHED_WINS - 1;
    if (move_n > 0)
        memmove(&app->mru[1], &app->mru[0], (size_t)move_n * sizeof(Window));
    app->mru[0] = wid;
    if (app->mru_count < MAX_CACHED_WINS)
        app->mru_count++;
}

static void try_load_png_icon_by_class(App *app, WinCache *c) {
    XClassHint ch;
    if (!XGetClassHint(app->dpy, c->wid, &ch))
        return;

    const char *candidates[2] = {ch.res_name, ch.res_class};
    const char *home = getenv("HOME");
    static const char *const sizes[] = {"128x128", "64x64", "256x256", "48x48"};
    char path[512];
    char lower[128];

    for (int ci = 0; ci < 2 && !c->icon; ++ci) {
        if (!candidates[ci] || !candidates[ci][0])
            continue;
        size_t len = strlen(candidates[ci]);
        if (len >= sizeof(lower))
            len = sizeof(lower) - 1;
        for (size_t k = 0; k < len; ++k)
            lower[k] = (char)tolower((unsigned char)candidates[ci][k]);
        lower[len] = '\0';

        for (int si = 0; si < 4 && !c->icon; ++si) {
            if (home && home[0]) {
                snprintf(
                    path, sizeof(path), "%s/.local/share/icons/hicolor/%s/apps/%s.png",
                    home, sizes[si], lower);
                if (access(path, R_OK) == 0) {
                    cairo_surface_t *s = cairo_image_surface_create_from_png(path);
                    if (cairo_surface_status(s) == CAIRO_STATUS_SUCCESS) {
                        c->icon = s;
                        c->icon_w = cairo_image_surface_get_width(s);
                        c->icon_h = cairo_image_surface_get_height(s);
                        break;
                    }
                    cairo_surface_destroy(s);
                }
            }
            snprintf(
                path, sizeof(path), "/usr/share/icons/hicolor/%s/apps/%s.png",
                sizes[si], lower);
            if (access(path, R_OK) == 0) {
                cairo_surface_t *s = cairo_image_surface_create_from_png(path);
                if (cairo_surface_status(s) == CAIRO_STATUS_SUCCESS) {
                    c->icon = s;
                    c->icon_w = cairo_image_surface_get_width(s);
                    c->icon_h = cairo_image_surface_get_height(s);
                    break;
                }
                cairo_surface_destroy(s);
            }
        }
        if (!c->icon) {
            snprintf(path, sizeof(path), "/usr/share/pixmaps/%s.png", lower);
            if (access(path, R_OK) == 0) {
                cairo_surface_t *s = cairo_image_surface_create_from_png(path);
                if (cairo_surface_status(s) == CAIRO_STATUS_SUCCESS) {
                    c->icon = s;
                    c->icon_w = cairo_image_surface_get_width(s);
                    c->icon_h = cairo_image_surface_get_height(s);
                } else {
                    cairo_surface_destroy(s);
                }
            }
        }
    }

    if (ch.res_name)
        XFree(ch.res_name);
    if (ch.res_class)
        XFree(ch.res_class);
}

static void load_window_icon(App *app, WinCache *c) {
    if (c->icon_loaded)
        return;
    c->icon_loaded = true;

    unsigned long *data = NULL, n = 0;
    if (!get_prop_u32_array(app->dpy, c->wid, app->atom_wm_icon, XA_CARDINAL, &data, &n)) {
        try_load_png_icon_by_class(app, c);
        return;
    }

    /* Pick the cleanest icon >= ICON_TARGET_PX (or largest available) */
    const unsigned long *best_pixels = NULL;
    int best_w = 0, best_h = 0;
    int best_score = 1 << 30;
    unsigned long idx = 0;
    while (idx + 2 < n) {
        unsigned long w = data[idx];
        unsigned long h = data[idx + 1];
        if (w == 0 || h == 0 || w > 1024 || h > 1024 || idx + 2 + w * h > n)
            break;
        int dim = (int)(w > h ? w : h);
        int score = (dim >= ICON_TARGET_PX) ? (dim - ICON_TARGET_PX)
                                            : (10000 + (ICON_TARGET_PX - dim));
        if (score < best_score) {
            best_score = score;
            best_w = (int)w;
            best_h = (int)h;
            best_pixels = &data[idx + 2];
        }
        idx += 2 + w * h;
    }

    if (best_pixels && best_w > 0 && best_h > 0) {
        cairo_surface_t *surf = cairo_image_surface_create(CAIRO_FORMAT_ARGB32, best_w, best_h);
        if (cairo_surface_status(surf) == CAIRO_STATUS_SUCCESS) {
            unsigned char *dst = cairo_image_surface_get_data(surf);
            int stride = cairo_image_surface_get_stride(surf);
            for (int y = 0; y < best_h; ++y) {
                uint32_t *row = (uint32_t *)(dst + y * stride);
                for (int x = 0; x < best_w; ++x) {
                    uint32_t px = (uint32_t)best_pixels[y * best_w + x];
                    uint32_t a = (px >> 24) & 0xff;
                    uint32_t r = ((px >> 16) & 0xff) * a / 255;
                    uint32_t g = ((px >> 8) & 0xff) * a / 255;
                    uint32_t b = (px & 0xff) * a / 255;
                    row[x] = (a << 24) | (r << 16) | (g << 8) | b;
                }
            }
            cairo_surface_mark_dirty(surf);
            c->icon = surf;
            c->icon_w = best_w;
            c->icon_h = best_h;
        } else {
            cairo_surface_destroy(surf);
        }
    }
    XFree(data);
}

static bool capture_window_thumbnail(App *app, Window wid, int64_t min_age_ms) {
    if (!app->has_composite || !app->fmt_24 || wid == None)
        return false;

    WinCache *c = find_or_create_cache(app, wid);
    int64_t now = now_ms();
    if (c->thumb && min_age_ms > 0 && (now - c->thumb_ts_ms) < min_age_ms)
        return true;

    XWindowAttributes attrs;
    g_x11_last_error = 0;
    if (!XGetWindowAttributes(app->dpy, wid, &attrs) || attrs.map_state != IsViewable)
        return false;
    if (attrs.width < 32 || attrs.height < 32)
        return false;

    g_x11_last_error = 0;
    Pixmap src_pm = XCompositeNameWindowPixmap(app->dpy, wid);
    XSync(app->dpy, False);
    if (!src_pm || g_x11_last_error != 0) {
        if (src_pm)
            XFreePixmap(app->dpy, src_pm);
        return false;
    }

    XRenderPictFormat *src_fmt = XRenderFindVisualFormat(app->dpy, attrs.visual);
    if (!src_fmt)
        src_fmt = (attrs.depth == 32 && app->fmt_32) ? app->fmt_32 : app->fmt_24;

    XRenderPictureAttributes pa;
    memset(&pa, 0, sizeof(pa));
    Picture src_pic = XRenderCreatePicture(app->dpy, src_pm, src_fmt, 0, &pa);

    double scale = fmin((double)THUMB_MAX_W / attrs.width, (double)THUMB_MAX_H / attrs.height);
    if (scale > 1.0)
        scale = 1.0;
    int dw = (int)lround(attrs.width * scale);
    int dh = (int)lround(attrs.height * scale);
    if (dw < 1)
        dw = 1;
    if (dh < 1)
        dh = 1;

    XFixed inv = XDoubleToFixed(1.0 / scale);
    XTransform xf = {{
        {inv, 0, 0},
        {0, inv, 0},
        {0, 0, XDoubleToFixed(1.0)},
    }};
    XRenderSetPictureTransform(app->dpy, src_pic, &xf);
    XRenderSetPictureFilter(app->dpy, src_pic, FilterBilinear, NULL, 0);

    Pixmap dst_pm = XCreatePixmap(app->dpy, app->root, (unsigned)dw, (unsigned)dh, 24);
    Picture dst_pic = XRenderCreatePicture(app->dpy, dst_pm, app->fmt_24, 0, &pa);

    /* Fill opaque dark background first in case source has transparent ARGB regions */
    XRenderColor bg_col = {0x1100, 0x1500, 0x1f00, 0xffff};
    XRenderFillRectangle(app->dpy, PictOpSrc, dst_pic, &bg_col, 0, 0, (unsigned)dw, (unsigned)dh);
    XRenderComposite(
        app->dpy,
        src_fmt->direct.alphaMask ? PictOpOver : PictOpSrc,
        src_pic, None, dst_pic,
        0, 0, 0, 0, 0, 0, (unsigned)dw, (unsigned)dh);

    g_x11_last_error = 0;
    XImage *img = XGetImage(app->dpy, dst_pm, 0, 0, (unsigned)dw, (unsigned)dh, AllPlanes, ZPixmap);

    XRenderFreePicture(app->dpy, dst_pic);
    XFreePixmap(app->dpy, dst_pm);
    XRenderFreePicture(app->dpy, src_pic);
    XFreePixmap(app->dpy, src_pm);

    if (!img || g_x11_last_error != 0) {
        if (img)
            XDestroyImage(img);
        return false;
    }

    cairo_surface_t *surf = cairo_image_surface_create(CAIRO_FORMAT_RGB24, dw, dh);
    if (cairo_surface_status(surf) == CAIRO_STATUS_SUCCESS) {
        unsigned char *dst = cairo_image_surface_get_data(surf);
        int dst_stride = cairo_image_surface_get_stride(surf);
        if (img->bits_per_pixel == 32 && img->byte_order == LSBFirst) {
            for (int y = 0; y < dh; ++y) {
                memcpy(
                    dst + y * dst_stride,
                    img->data + y * img->bytes_per_line,
                    (size_t)dw * 4);
            }
        } else {
            for (int y = 0; y < dh; ++y) {
                uint32_t *row = (uint32_t *)(dst + y * dst_stride);
                for (int x = 0; x < dw; ++x)
                    row[x] = (uint32_t)XGetPixel(img, x, y);
            }
        }
        cairo_surface_mark_dirty(surf);
        if (c->thumb)
            cairo_surface_destroy(c->thumb);
        c->thumb = surf;
        c->thumb_w = dw;
        c->thumb_h = dh;
        c->thumb_ts_ms = now;
        XDestroyImage(img);
        return true;
    }

    cairo_surface_destroy(surf);
    XDestroyImage(img);
    return false;
}

static void warm_visible_thumbnails(App *app, long desktop) {
    unsigned long *clients = NULL, n = 0;
    if (!get_prop_u32_array(app->dpy, app->root, app->atom_client_list, XA_WINDOW, &clients, &n))
        return;
    for (unsigned long i = 0; i < n; ++i) {
        Window wid = (Window)clients[i];
        bool minimized = false;
        if (is_eligible_window(app, wid, desktop, clients, n, &minimized, NULL) && !minimized) {
            capture_window_thumbnail(app, wid, 1000);
            WinCache *c = find_or_create_cache(app, wid);
            load_window_icon(app, c);
        }
    }
    XFree(clients);
}

/* ==================== Monitor & EWMH Actions ==================== */

static Rect active_monitor_rect(App *app) {
    Rect r = {0, 0, DisplayWidth(app->dpy, app->screen), DisplayHeight(app->dpy, app->screen)};
    int ref_x = r.w / 2, ref_y = r.h / 2;

    Window active = get_window_prop(app->dpy, app->root, app->atom_active_window);
    bool got_ref = false;
    if (active != None) {
        XWindowAttributes a;
        Window child = None;
        int rx = 0, ry = 0;
        if (XGetWindowAttributes(app->dpy, active, &a) && a.map_state == IsViewable &&
            XTranslateCoordinates(app->dpy, active, app->root, 0, 0, &rx, &ry, &child)) {
            ref_x = rx + a.width / 2;
            ref_y = ry + a.height / 2;
            got_ref = true;
        }
    }
    if (!got_ref) {
        Window rret, cret;
        int wx, wy;
        unsigned int mask;
        if (XQueryPointer(app->dpy, app->root, &rret, &cret, &ref_x, &ref_y, &wx, &wy, &mask))
            got_ref = true;
    }

    if (app->has_randr) {
        int nmon = 0;
        XRRMonitorInfo *mons = XRRGetMonitors(app->dpy, app->root, True, &nmon);
        if (mons && nmon > 0) {
            for (int i = 0; i < nmon; ++i) {
                if (ref_x >= mons[i].x && ref_x < mons[i].x + mons[i].width &&
                    ref_y >= mons[i].y && ref_y < mons[i].y + mons[i].height) {
                    r.x = mons[i].x;
                    r.y = mons[i].y;
                    r.w = mons[i].width;
                    r.h = mons[i].height;
                    break;
                }
            }
            XRRFreeMonitors(mons);
        }
    }
    return r;
}

static void activate_window(App *app, Window wid) {
    if (wid == None)
        return;
    XEvent ev;
    memset(&ev, 0, sizeof(ev));
    ev.xclient.type = ClientMessage;
    ev.xclient.window = wid;
    ev.xclient.message_type = app->atom_active_window;
    ev.xclient.format = 32;
    ev.xclient.data.l[0] = 2; /* pager / task switcher source */
    ev.xclient.data.l[1] = CurrentTime;
    ev.xclient.data.l[2] = (long)app->last_active_win;
    XSendEvent(
        app->dpy, app->root, False,
        SubstructureRedirectMask | SubstructureNotifyMask, &ev);
    XFlush(app->dpy);
}

static void close_window_graceful(App *app, Window wid) {
    if (wid == None)
        return;
    XEvent ev;
    memset(&ev, 0, sizeof(ev));
    ev.xclient.type = ClientMessage;
    ev.xclient.window = wid;
    ev.xclient.message_type = app->atom_wm_protocols;
    ev.xclient.format = 32;
    ev.xclient.data.l[0] = (long)app->atom_wm_delete_window;
    ev.xclient.data.l[1] = CurrentTime;
    XSendEvent(app->dpy, wid, False, NoEventMask, &ev);
    XFlush(app->dpy);
}

/* ==================== Cairo Windows 11 Renderer ==================== */

static void cairo_rounded_rect(cairo_t *cr, double x, double y, double w, double h, double r) {
    if (r > w * 0.5)
        r = w * 0.5;
    if (r > h * 0.5)
        r = h * 0.5;
    cairo_new_sub_path(cr);
    cairo_arc(cr, x + w - r, y + r, r, -M_PI / 2.0, 0.0);
    cairo_arc(cr, x + w - r, y + h - r, r, 0.0, M_PI / 2.0);
    cairo_arc(cr, x + r, y + h - r, r, M_PI / 2.0, M_PI);
    cairo_arc(cr, x + r, y + r, r, M_PI, 3.0 * M_PI / 2.0);
    cairo_close_path(cr);
}

static int grid_columns_for(int count) {
    if (count <= 4)
        return count > 0 ? count : 1;
    if (count <= 6)
        return 3;
    if (count <= 12)
        return 4;
    return 5;
}

static void compute_hud_layout(App *app, Rect mon) {
    double s = app->scale;
    int n = app->item_count;
    int cols = grid_columns_for(n);
    int rows = (n + cols - 1) / cols;
    app->grid_cols = cols;

    double pad = round(18.0 * s);
    double gap = round(14.0 * s);
    double shadow = round(26.0 * s);
    double card_w = round(240.0 * s);
    double card_h = round(174.0 * s);

    double max_pw = mon.w * 0.88;
    double max_ph = mon.h * 0.78;
    double pw = pad * 2.0 + cols * card_w + (cols - 1) * gap;
    double ph = pad * 2.0 + rows * card_h + (rows - 1) * gap;
    double shrink = 1.0;
    if (pw > max_pw)
        shrink = fmin(shrink, (max_pw - pad * 2.0 - (cols - 1) * gap) / (cols * card_w));
    if (ph > max_ph)
        shrink = fmin(shrink, (max_ph - pad * 2.0 - (rows - 1) * gap) / (rows * card_h));
    if (shrink < 1.0) {
        shrink = clamp_d(shrink, 0.45, 1.0);
        card_w = floor(card_w * shrink);
        card_h = floor(card_h * shrink);
        pw = pad * 2.0 + cols * card_w + (cols - 1) * gap;
        ph = pad * 2.0 + rows * card_h + (rows - 1) * gap;
    }

    app->shadow_pad = shadow;
    app->panel_x = shadow;
    app->panel_y = shadow;
    app->panel_w = pw;
    app->panel_h = ph;
    app->hud_w = (int)ceil(pw + shadow * 2.0);
    app->hud_h = (int)ceil(ph + shadow * 2.0);
    app->hud_x = mon.x + (mon.w - app->hud_w) / 2;
    /* Account for bottom dock (~40dp) so panel looks optically centered */
    int usable_h = mon.h - (int)round(36.0 * s);
    app->hud_y = mon.y + (usable_h - app->hud_h) / 2;

    double header_h = round(34.0 * s * (shrink < 1.0 ? fmax(0.82, shrink) : 1.0));
    double close_sz = round(22.0 * s);
    double inset = round(8.0 * s);

    for (int i = 0; i < n; ++i) {
        int r = i / cols;
        int c = i % cols;
        int row_items = (r == rows - 1) ? (n - r * cols) : cols;
        double row_w = row_items * card_w + (row_items - 1) * gap;
        double row_x0 = app->panel_x + (pw - row_w) * 0.5;
        SwitchItem *it = &app->items[i];
        it->cx = floor(row_x0 + c * (card_w + gap));
        it->cy = floor(app->panel_y + pad + r * (card_h + gap));
        it->cw = card_w;
        it->ch = card_h;
        it->close_w = close_sz;
        it->close_h = close_sz;
        it->close_x = it->cx + it->cw - inset - close_sz;
        it->close_y = it->cy + (header_h - close_sz) * 0.5;
    }
}

static void draw_fallback_badge(
    cairo_t *cr, double x, double y, double sz, const char *label, double s, bool bright
) {
    cairo_rounded_rect(cr, x, y, sz, sz, sz * 0.24);
    if (bright)
        cairo_set_source_rgba(cr, 0.24, 0.44, 0.72, 1.0);
    else
        cairo_set_source_rgba(cr, 0.20, 0.25, 0.36, 1.0);
    cairo_fill(cr);

    char ch[8] = "W";
    if (label && label[0]) {
        unsigned char c0 = (unsigned char)label[0];
        if (c0 < 0x80) {
            ch[0] = (c0 >= 'a' && c0 <= 'z') ? (char)(c0 - 'a' + 'A') : (char)c0;
            ch[1] = '\0';
        } else {
            /* Copy single UTF-8 glyph */
            int len = 1;
            if ((c0 & 0xE0) == 0xC0)
                len = 2;
            else if ((c0 & 0xF0) == 0xE0)
                len = 3;
            else if ((c0 & 0xF8) == 0xF0)
                len = 4;
            int k = 0;
            while (k < len && label[k]) {
                ch[k] = label[k];
                k++;
            }
            ch[k] = '\0';
        }
    }

    PangoLayout *pl = pango_cairo_create_layout(cr);
    char font_buf[64];
    snprintf(font_buf, sizeof(font_buf), "Noto Sans CJK SC Bold %dpx", (int)round(sz * 0.52));
    PangoFontDescription *fd = pango_font_description_from_string(font_buf);
    pango_layout_set_font_description(pl, fd);
    pango_layout_set_text(pl, ch, -1);
    int tw = 0, th = 0;
    pango_layout_get_pixel_size(pl, &tw, &th);
    cairo_set_source_rgba(cr, 0.94, 0.96, 1.0, 1.0);
    cairo_move_to(cr, x + (sz - tw) * 0.5, y + (sz - th) * 0.5);
    pango_cairo_show_layout(cr, pl);
    pango_font_description_free(fd);
    g_object_unref(pl);
    (void)s;
}

static void render_hud_to_surface(App *app, cairo_surface_t *target) {
    double s = app->scale;
    cairo_t *cr = cairo_create(target);

    /* Clear fully transparent */
    cairo_set_operator(cr, CAIRO_OPERATOR_SOURCE);
    cairo_set_source_rgba(cr, 0.0, 0.0, 0.0, 0.0);
    cairo_paint(cr);
    cairo_set_operator(cr, CAIRO_OPERATOR_OVER);

    double px = app->panel_x;
    double py = app->panel_y;
    double pw = app->panel_w;
    double ph = app->panel_h;
    double panel_r = round(14.0 * s);

    /* Layered soft drop shadow (Windows 11 elevated flyout depth) */
    for (int layer = 10; layer >= 1; --layer) {
        double spread = layer * 1.9 * s;
        double yoff = layer * 0.55 * s + 3.0 * s;
        double alpha = 0.042 * (1.0 - (double)layer / 12.0);
        cairo_rounded_rect(
            cr,
            px - spread * 0.5,
            py - spread * 0.35 + yoff,
            pw + spread,
            ph + spread * 0.85,
            panel_r + spread * 0.35);
        cairo_set_source_rgba(cr, 0.01, 0.02, 0.05, alpha);
        cairo_fill(cr);
    }

    /* Windows 11 Dark Acrylic/Mica main panel */
    cairo_rounded_rect(cr, px, py, pw, ph, panel_r);
    cairo_pattern_t *bg_grad = cairo_pattern_create_linear(px, py, px, py + ph);
    cairo_pattern_add_color_stop_rgba(bg_grad, 0.0, 0.125, 0.145, 0.195, 0.94);
    cairo_pattern_add_color_stop_rgba(bg_grad, 1.0, 0.095, 0.114, 0.157, 0.95);
    cairo_set_source(cr, bg_grad);
    cairo_fill_preserve(cr);
    cairo_pattern_destroy(bg_grad);

    /* Crisp 1px outer glass rim */
    cairo_set_line_width(cr, fmax(1.0, round(1.0 * s)));
    cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 0.14);
    cairo_stroke(cr);

    /* Subtle top specular highlight */
    cairo_save(cr);
    cairo_rounded_rect(cr, px + 1.0, py + 1.0, pw - 2.0, ph - 2.0, panel_r - 1.0);
    cairo_clip(cr);
    cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 0.09);
    cairo_rectangle(cr, px + panel_r, py + 1.0, pw - panel_r * 2.0, fmax(1.0, round(1.0 * s)));
    cairo_fill(cr);
    cairo_restore(cr);

    /* Shared Pango font for card titles */
    char title_font_str[64];
    snprintf(title_font_str, sizeof(title_font_str), "Noto Sans CJK SC %dpx", (int)round(12.5 * s));
    PangoFontDescription *title_fd = pango_font_description_from_string(title_font_str);

    char badge_font_str[64];
    snprintf(badge_font_str, sizeof(badge_font_str), "Noto Sans CJK SC Medium %dpx", (int)round(9.5 * s));
    PangoFontDescription *badge_fd = pango_font_description_from_string(badge_font_str);

    double card_r = round(10.0 * s);
    double thumb_r = round(6.0 * s);
    double inset = round(9.0 * s);
    double header_h = round(34.0 * s);
    double icon_sz = round(18.0 * s);

    for (int i = 0; i < app->item_count; ++i) {
        SwitchItem *it = &app->items[i];
        WinCache *cache = find_cache(app, it->wid);
        bool is_sel = (i == app->selected);
        bool is_hov = (i == app->hovered);

        /* Card surface */
        cairo_rounded_rect(cr, it->cx, it->cy, it->cw, it->ch, card_r);
        if (is_sel)
            cairo_set_source_rgba(cr, 0.20, 0.26, 0.37, 0.96);
        else if (is_hov)
            cairo_set_source_rgba(cr, 0.17, 0.21, 0.30, 0.92);
        else
            cairo_set_source_rgba(cr, 0.14, 0.17, 0.24, 0.72);
        cairo_fill_preserve(cr);

        /* Card border: Windows 11 2.5dp bright blue ring on selected card */
        if (is_sel) {
            cairo_set_line_width(cr, round(2.5 * s));
            cairo_set_source_rgba(cr, 0.376, 0.804, 1.0, 1.0); /* #60cdff Windows 11 accent */
            cairo_stroke(cr);
        } else if (it->urgent) {
            cairo_set_line_width(cr, round(1.5 * s));
            cairo_set_source_rgba(cr, 0.97, 0.44, 0.44, 0.90);
            cairo_stroke(cr);
        } else if (is_hov) {
            cairo_set_line_width(cr, fmax(1.0, round(1.0 * s)));
            cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 0.22);
            cairo_stroke(cr);
        } else {
            cairo_set_line_width(cr, fmax(1.0, round(1.0 * s)));
            cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 0.08);
            cairo_stroke(cr);
        }

        /* Header: small app icon + single-line title + close button */
        double ix = it->cx + inset;
        double iy = it->cy + (header_h - icon_sz) * 0.5;
        if (cache && cache->icon) {
            cairo_save(cr);
            cairo_translate(cr, ix, iy);
            cairo_scale(cr, icon_sz / cache->icon_w, icon_sz / cache->icon_h);
            cairo_set_source_surface(cr, cache->icon, 0, 0);
            cairo_pattern_set_filter(cairo_get_source(cr), CAIRO_FILTER_GOOD);
            cairo_paint(cr);
            cairo_restore(cr);
        } else {
            draw_fallback_badge(cr, ix, iy, icon_sz, it->app[0] ? it->app : it->title, s, is_sel);
        }

        bool show_close = is_hov || is_sel;
        double tx = ix + icon_sz + round(7.0 * s);
        double right_edge = show_close ? (it->close_x - round(6.0 * s)) : (it->cx + it->cw - inset);
        double tw_avail = fmax(20.0, right_edge - tx);

        PangoLayout *pl = pango_cairo_create_layout(cr);
        pango_layout_set_font_description(pl, title_fd);
        pango_layout_set_text(pl, it->title, -1);
        pango_layout_set_width(pl, (int)(tw_avail * PANGO_SCALE));
        pango_layout_set_ellipsize(pl, PANGO_ELLIPSIZE_END);
        pango_layout_set_single_paragraph_mode(pl, TRUE);
        int lw = 0, lh = 0;
        pango_layout_get_pixel_size(pl, &lw, &lh);
        if (is_sel)
            cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 1.0);
        else
            cairo_set_source_rgba(cr, 0.87, 0.90, 0.96, 0.95);
        cairo_move_to(cr, tx, it->cy + (header_h - lh) * 0.5);
        pango_cairo_show_layout(cr, pl);
        g_object_unref(pl);

        if (show_close) {
            bool close_hot = is_hov && app->hover_close;
            cairo_rounded_rect(
                cr, it->close_x, it->close_y, it->close_w, it->close_h, round(5.0 * s));
            if (close_hot)
                cairo_set_source_rgba(cr, 0.85, 0.28, 0.28, 0.96);
            else if (is_hov)
                cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 0.11);
            else
                cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 0.05);
            cairo_fill(cr);

            double cxm = it->close_x + it->close_w * 0.5;
            double cym = it->close_y + it->close_h * 0.5;
            double arm = round(4.0 * s);
            cairo_set_line_width(cr, fmax(1.2, 1.4 * s));
            cairo_set_line_cap(cr, CAIRO_LINE_CAP_ROUND);
            if (close_hot)
                cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 1.0);
            else
                cairo_set_source_rgba(cr, 0.78, 0.83, 0.92, 0.85);
            cairo_move_to(cr, cxm - arm, cym - arm);
            cairo_line_to(cr, cxm + arm, cym + arm);
            cairo_move_to(cr, cxm + arm, cym - arm);
            cairo_line_to(cr, cxm - arm, cym + arm);
            cairo_stroke(cr);
        }

        /* Preview stage */
        double sx = it->cx + inset;
        double sy = it->cy + header_h;
        double sw = it->cw - inset * 2.0;
        double sh = it->ch - header_h - inset;

        cairo_save(cr);
        cairo_rounded_rect(cr, sx, sy, sw, sh, thumb_r);
        cairo_set_source_rgba(cr, 0.065, 0.082, 0.122, 1.0);
        cairo_fill_preserve(cr);
        cairo_clip(cr);

        if (cache && cache->thumb && cache->thumb_w > 0 && cache->thumb_h > 0) {
            double sc = fmin(sw / cache->thumb_w, sh / cache->thumb_h);
            double dw = cache->thumb_w * sc;
            double dh = cache->thumb_h * sc;
            double dx = sx + (sw - dw) * 0.5;
            double dy = sy + (sh - dh) * 0.5;
            cairo_save(cr);
            cairo_translate(cr, dx, dy);
            cairo_scale(cr, sc, sc);
            cairo_set_source_surface(cr, cache->thumb, 0, 0);
            cairo_pattern_set_filter(cairo_get_source(cr), CAIRO_FILTER_BILINEAR);
            cairo_paint(cr);
            cairo_restore(cr);
        } else {
            /* Crisp centered icon fallback when a window was already minimized before daemon start */
            double big = round(48.0 * s);
            double bx = sx + (sw - big) * 0.5;
            double by = sy + (sh - big) * 0.5;
            if (cache && cache->icon) {
                cairo_save(cr);
                cairo_translate(cr, bx, by);
                cairo_scale(cr, big / cache->icon_w, big / cache->icon_h);
                cairo_set_source_surface(cr, cache->icon, 0, 0);
                cairo_pattern_set_filter(cairo_get_source(cr), CAIRO_FILTER_GOOD);
                cairo_paint(cr);
                cairo_restore(cr);
            } else {
                draw_fallback_badge(cr, bx, by, big, it->app[0] ? it->app : it->title, s, is_sel);
            }
        }

        /* Subtle minimized pill badge (never dims or grays out the preview) */
        if (it->minimized) {
            PangoLayout *bl = pango_cairo_create_layout(cr);
            pango_layout_set_font_description(bl, badge_fd);
            pango_layout_set_text(bl, "最小化", -1);
            int bw = 0, bh = 0;
            pango_layout_get_pixel_size(bl, &bw, &bh);
            double pad_x = round(7.0 * s);
            double pad_y = round(3.0 * s);
            double pill_w = bw + pad_x * 2.0;
            double pill_h = bh + pad_y * 2.0;
            double pill_x = sx + sw - pill_w - round(6.0 * s);
            double pill_y = sy + sh - pill_h - round(6.0 * s);
            cairo_rounded_rect(cr, pill_x, pill_y, pill_w, pill_h, round(5.0 * s));
            cairo_set_source_rgba(cr, 0.08, 0.11, 0.17, 0.86);
            cairo_fill_preserve(cr);
            cairo_set_line_width(cr, fmax(1.0, round(1.0 * s)));
            cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, 0.22);
            cairo_stroke(cr);
            cairo_set_source_rgba(cr, 0.90, 0.93, 0.99, 1.0);
            cairo_move_to(cr, pill_x + pad_x, pill_y + pad_y);
            pango_cairo_show_layout(cr, bl);
            g_object_unref(bl);
        }

        cairo_restore(cr);

        /* Subtle inner border around preview stage */
        cairo_rounded_rect(cr, sx, sy, sw, sh, thumb_r);
        cairo_set_line_width(cr, fmax(1.0, round(1.0 * s)));
        cairo_set_source_rgba(cr, 1.0, 1.0, 1.0, is_sel ? 0.16 : 0.07);
        cairo_stroke(cr);
    }

    pango_font_description_free(badge_fd);
    pango_font_description_free(title_fd);
    cairo_destroy(cr);
}

static void ensure_hud_window(App *app) {
    if (app->hud_win != None)
        return;
    XSetWindowAttributes swa;
    memset(&swa, 0, sizeof(swa));
    swa.override_redirect = True;
    swa.colormap = app->argb_colormap;
    swa.background_pixel = 0;
    swa.border_pixel = 0;
    swa.event_mask = ExposureMask | ButtonPressMask | PointerMotionMask | LeaveWindowMask;
    app->hud_win = XCreateWindow(
        app->dpy, app->root,
        0, 0, 100, 100, 0,
        app->argb_depth, InputOutput, app->argb_visual,
        CWOverrideRedirect | CWColormap | CWBackPixel | CWBorderPixel | CWEventMask,
        &swa);
    XStoreName(app->dpy, app->hud_win, "win11-alttab");
}

static void redraw_hud(App *app) {
    if (!app->hud_visible || app->hud_win == None || app->hud_w <= 0 || app->hud_h <= 0)
        return;
    /* Double-buffered offscreen pixmap to guarantee zero flicker */
    Pixmap back = XCreatePixmap(
        app->dpy, app->hud_win, (unsigned)app->hud_w, (unsigned)app->hud_h,
        (unsigned)app->argb_depth);
    cairo_surface_t *surf = cairo_xlib_surface_create(
        app->dpy, back, app->argb_visual, app->hud_w, app->hud_h);
    render_hud_to_surface(app, surf);
    cairo_surface_flush(surf);
    cairo_surface_destroy(surf);

    GC gc = XCreateGC(app->dpy, app->hud_win, 0, NULL);
    XCopyArea(app->dpy, back, app->hud_win, gc, 0, 0, (unsigned)app->hud_w, (unsigned)app->hud_h, 0, 0);
    XFreeGC(app->dpy, gc);
    XFreePixmap(app->dpy, back);
    XFlush(app->dpy);
}

static void refresh_dpi_scale(App *app) {
    app->scale = detect_dpi_scale(app->dpy, app->screen);
    if (app->hud_visible && app->hud_win != None) {
        Rect mon = active_monitor_rect(app);
        compute_hud_layout(app, mon);
        XMoveResizeWindow(
            app->dpy, app->hud_win, app->hud_x, app->hud_y,
            (unsigned)app->hud_w, (unsigned)app->hud_h);
        redraw_hud(app);
    }
}

/* ==================== Session & Grabs ==================== */

static bool is_alt_code(const App *app, KeyCode kc) {
    for (int i = 0; i < app->alt_code_count; ++i) {
        if (app->alt_codes[i] == kc)
            return true;
    }
    return false;
}

static bool alt_is_down(App *app, KeyCode ignore_kc) {
    char km[32];
    XQueryKeymap(app->dpy, km);
    for (int i = 0; i < app->alt_code_count; ++i) {
        KeyCode kc = app->alt_codes[i];
        if (kc == ignore_kc)
            continue;
        if (km[kc >> 3] & (1 << (kc & 7)))
            return true;
    }
    return false;
}

static void ungrab_passive_keys(App *app) {
    if (!app->keys_grabbed || app->tab_code == 0) {
        app->keys_grabbed = false;
        return;
    }
    static const unsigned int lock_masks[4] = {
        0, Mod2Mask, LockMask, Mod2Mask | LockMask
    };
    for (int i = 0; i < 4; ++i) {
        XUngrabKey(app->dpy, app->tab_code, Mod1Mask | lock_masks[i], app->root);
        XUngrabKey(app->dpy, app->tab_code, Mod1Mask | ShiftMask | lock_masks[i], app->root);
    }
    XSync(app->dpy, False);
    app->keys_grabbed = false;
}

static bool grab_passive_keys(App *app) {
    if (app->keys_grabbed)
        return true;
    if (app->tab_code == 0)
        return false;

    static const unsigned int lock_masks[4] = {
        0, Mod2Mask, LockMask, Mod2Mask | LockMask
    };
    g_x11_last_error = 0;
    for (int i = 0; i < 4; ++i) {
        XGrabKey(
            app->dpy, app->tab_code, Mod1Mask | lock_masks[i],
            app->root, False, GrabModeAsync, GrabModeAsync);
        XGrabKey(
            app->dpy, app->tab_code, Mod1Mask | ShiftMask | lock_masks[i],
            app->root, False, GrabModeAsync, GrabModeAsync);
    }
    XSync(app->dpy, False);
    if (g_x11_last_error == BadAccess) {
        for (int i = 0; i < 4; ++i) {
            XUngrabKey(app->dpy, app->tab_code, Mod1Mask | lock_masks[i], app->root);
            XUngrabKey(app->dpy, app->tab_code, Mod1Mask | ShiftMask | lock_masks[i], app->root);
        }
        XSync(app->dpy, False);
        app->next_grab_retry_ms = now_ms() + GRAB_RETRY_MS;
        return false;
    }
    app->keys_grabbed = true;
    app->next_grab_retry_ms = 0;
    return true;
}

static void ungrab_active_session(App *app) {
    if (app->ptr_grabbed) {
        XUngrabPointer(app->dpy, CurrentTime);
        app->ptr_grabbed = false;
    }
    if (app->kbd_grabbed) {
        XUngrabKeyboard(app->dpy, CurrentTime);
        app->kbd_grabbed = false;
    }
    if (app->hud_visible && app->hud_win != None) {
        XUnmapWindow(app->dpy, app->hud_win);
        app->hud_visible = false;
    }
    XFlush(app->dpy);
}

static bool already_in_items(const App *app, Window w) {
    for (int i = 0; i < app->item_count; ++i) {
        if (app->items[i].wid == w)
            return true;
    }
    return false;
}

static int build_current_desktop_items(App *app, long desktop) {
    app->item_count = 0;
    unsigned long *clients = NULL, cn = 0;
    if (!get_prop_u32_array(app->dpy, app->root, app->atom_client_list, XA_WINDOW, &clients, &cn))
        return 0;

    unsigned long *stack = NULL, sn = 0;
    get_prop_u32_array(app->dpy, app->root, app->atom_client_list_stacking, XA_WINDOW, &stack, &sn);

    Window active = resolve_focus_owner(
        app, get_window_prop(app->dpy, app->root, app->atom_active_window));

    bool *visited = calloc(cn, sizeof(bool));

    #define TRY_ADD(w) do { \
        if (app->item_count < MAX_SESSION_WINS) { \
            Window _w = (w); \
            long _cidx = find_window_in_list(_w, clients, cn); \
            if (_cidx >= 0) { \
                bool _dup = visited ? visited[_cidx] : already_in_items(app, _w); \
                if (!_dup) { \
                    if (visited) \
                        visited[_cidx] = true; \
                    bool _min = false, _urg = false; \
                    if (is_eligible_window(app, _w, desktop, clients, cn, &_min, &_urg)) { \
                        SwitchItem *_it = &app->items[app->item_count++]; \
                        memset(_it, 0, sizeof(*_it)); \
                        _it->wid = _w; \
                        _it->minimized = _min; \
                        _it->urgent = _urg; \
                        get_window_title_and_app( \
                            app, _it->wid, _it->title, sizeof(_it->title), \
                            _it->app, sizeof(_it->app)); \
                    } \
                } \
            } \
        } \
    } while (0)

    if (active != None)
        TRY_ADD(active);
    for (int i = 0; i < app->mru_count && app->item_count < MAX_SESSION_WINS; ++i)
        TRY_ADD(app->mru[i]);
    if (stack) {
        for (long i = (long)sn - 1; i >= 0 && app->item_count < MAX_SESSION_WINS; --i)
            TRY_ADD((Window)stack[i]);
    }
    for (unsigned long i = 0; i < cn && app->item_count < MAX_SESSION_WINS; ++i)
        TRY_ADD((Window)clients[i]);

    #undef TRY_ADD

    free(visited);
    if (stack)
        XFree(stack);
    XFree(clients);
    return app->item_count;
}

static void show_hud_now(App *app) {
    if (!app->session_active || app->item_count <= 0)
        return;

    /* Refresh live thumbnails for all visible windows on this workspace */
    for (int i = 0; i < app->item_count; ++i) {
        WinCache *c = find_or_create_cache(app, app->items[i].wid);
        load_window_icon(app, c);
        if (!app->items[i].minimized)
            capture_window_thumbnail(app, app->items[i].wid, 150);
    }

    Rect mon = active_monitor_rect(app);
    compute_hud_layout(app, mon);
    ensure_hud_window(app);

    /* Record initial cursor so a stationary mouse in the center never steals selection */
    Window rret, cret;
    int rx = 0, ry = 0, wx = 0, wy = 0;
    unsigned int mask = 0;
    if (XQueryPointer(app->dpy, app->root, &rret, &cret, &rx, &ry, &wx, &wy, &mask)) {
        app->init_ptr_x = rx;
        app->init_ptr_y = ry;
    }
    app->mouse_armed = false;
    app->hovered = -1;
    app->hover_close = false;

    XMoveResizeWindow(
        app->dpy, app->hud_win, app->hud_x, app->hud_y,
        (unsigned)app->hud_w, (unsigned)app->hud_h);
    app->hud_visible = true;
    redraw_hud(app);
    XMapRaised(app->dpy, app->hud_win);
    /* Grab pointer with owner_events=True so clicks inside hit cards & clicks outside cancel */
    if (!app->ptr_grabbed) {
        if (XGrabPointer(
                app->dpy, app->hud_win, True,
                ButtonPressMask | PointerMotionMask,
                GrabModeAsync, GrabModeAsync, None, None, CurrentTime) == GrabSuccess) {
            app->ptr_grabbed = true;
        }
    }
    XFlush(app->dpy);
}

static void end_session(App *app, bool commit, Window override_wid) {
    Window target = override_wid;
    if (commit && target == None && app->selected >= 0 && app->selected < app->item_count)
        target = app->items[app->selected].wid;

    app->session_active = false;
    app->hud_show_at_ms = 0;
    app->next_watchdog_ms = 0;
    app->hovered = -1;
    app->hover_close = false;
    ungrab_active_session(app);

    if (commit && target != None) {
        activate_window(app, target);
        mru_promote(app, target);
    }
}

static void start_session(App *app, int delta) {
    long desk = get_cardinal_prop(app->dpy, app->root, app->atom_current_desktop, 0);
    if (build_current_desktop_items(app, desk) == 0)
        return;

    if (app->item_count == 1) {
        Window only = app->items[0].wid;
        Window active = resolve_focus_owner(
            app, get_window_prop(app->dpy, app->root, app->atom_active_window));
        if (app->items[0].minimized || only != active) {
            activate_window(app, only);
            mru_promote(app, only);
        }
        return;
    }

    Window active = resolve_focus_owner(
        app, get_window_prop(app->dpy, app->root, app->atom_active_window));
    bool head_active = (app->items[0].wid == active && !app->items[0].minimized);
    int initial_idx = 0;
    if (head_active)
        initial_idx = (delta >= 0) ? 1 : (app->item_count - 1);

    /* Grab keyboard so Alt KeyRelease & arrow keys arrive with 0ms latency */
    bool grabbed = false;
    for (int tries = 0; tries < 6; ++tries) {
        if (XGrabKeyboard(
                app->dpy, app->root, False, GrabModeAsync, GrabModeAsync, CurrentTime) ==
            GrabSuccess) {
            grabbed = true;
            break;
        }
        usleep(4000);
    }

    if (!grabbed) {
        app->item_count = 0;
        app->selected = 0;
        app->hovered = -1;
        app->hover_close = false;
        app->kbd_grabbed = false;
        app->hud_show_at_ms = 0;
        app->next_watchdog_ms = 0;
        return;
    }

    app->session_active = true;
    app->kbd_grabbed = true;
    app->session_desktop = desk;
    app->selected = initial_idx;
    app->hovered = -1;
    app->hover_close = false;
    app->hud_visible = false;

    /* Close sub-ms race: Alt was already released before GrabKeyboard landed */
    if (!alt_is_down(app, 0)) {
        end_session(app, true, None);
        return;
    }

    int64_t t = now_ms();
    app->hud_show_at_ms = t + HUD_DELAY_MS;
    app->next_watchdog_ms = t + WATCHDOG_MS;
}

static void move_selection(App *app, int delta) {
    if (!app->session_active || app->item_count <= 0)
        return;
    app->selected = (app->selected + delta % app->item_count + app->item_count) % app->item_count;
    app->mouse_armed = false;
    app->hovered = -1;
    app->hover_close = false;
    if (!app->hud_visible) {
        app->hud_show_at_ms = 0;
        show_hud_now(app);
    } else {
        redraw_hud(app);
    }
}

static void move_selection_row(App *app, int row_delta) {
    if (!app->session_active || app->item_count <= 0)
        return;
    int cols = app->grid_cols > 0 ? app->grid_cols : grid_columns_for(app->item_count);
    if (app->item_count <= cols) {
        move_selection(app, row_delta);
        return;
    }
    int nxt = app->selected + row_delta * cols;
    if (nxt < 0) {
        int col = app->selected % cols;
        int last_row = ((app->item_count - 1) / cols) * cols;
        nxt = last_row + col;
        if (nxt >= app->item_count)
            nxt = app->item_count - 1;
    } else if (nxt >= app->item_count) {
        nxt = app->selected % cols;
    }
    app->selected = nxt;
    app->mouse_armed = false;
    app->hovered = -1;
    app->hover_close = false;
    if (!app->hud_visible) {
        app->hud_show_at_ms = 0;
        show_hud_now(app);
    } else {
        redraw_hud(app);
    }
}

static void close_item_at(App *app, int idx) {
    if (!app->session_active || idx < 0 || idx >= app->item_count)
        return;
    Window wid = app->items[idx].wid;
    close_window_graceful(app, wid);
    for (int i = idx; i + 1 < app->item_count; ++i)
        app->items[i] = app->items[i + 1];
    app->item_count--;
    if (app->item_count == 0) {
        end_session(app, false, None);
        return;
    }
    if (app->item_count == 1) {
        end_session(app, true, app->items[0].wid);
        return;
    }
    if (app->selected >= app->item_count)
        app->selected = app->item_count - 1;
    app->hovered = -1;
    app->hover_close = false;
    if (app->hud_visible) {
        Rect mon = active_monitor_rect(app);
        compute_hud_layout(app, mon);
        XMoveResizeWindow(
            app->dpy, app->hud_win, app->hud_x, app->hud_y,
            (unsigned)app->hud_w, (unsigned)app->hud_h);
        redraw_hud(app);
    }
}

static int hit_test_card(App *app, int lx, int ly, bool *out_on_close) {
    if (out_on_close)
        *out_on_close = false;
    for (int i = 0; i < app->item_count; ++i) {
        SwitchItem *it = &app->items[i];
        if (lx >= it->cx && lx < it->cx + it->cw && ly >= it->cy && ly < it->cy + it->ch) {
            if (out_on_close && lx >= it->close_x && lx < it->close_x + it->close_w &&
                ly >= it->close_y && ly < it->close_y + it->close_h) {
                *out_on_close = true;
            }
            return i;
        }
    }
    return -1;
}

static void handle_key_press(App *app, XKeyEvent *ev) {
    KeySym ks = XLookupKeysym(ev, 0);
    bool shift = (ev->state & ShiftMask) != 0;

    if (!app->session_active) {
        if (ev->keycode == app->tab_code && (ev->state & Mod1Mask)) {
            start_session(app, shift ? -1 : 1);
        }
        return;
    }

    if (ks == XK_Escape) {
        end_session(app, false, None);
    } else if (ks == XK_Return || ks == XK_KP_Enter || ks == XK_space) {
        end_session(app, true, None);
    } else if (ks == XK_ISO_Left_Tab || ((ks == XK_Tab || ev->keycode == app->tab_code) && shift)) {
        move_selection(app, -1);
    } else if (ks == XK_Tab || ev->keycode == app->tab_code) {
        move_selection(app, 1);
    } else if (ks == XK_Right || ks == XK_l) {
        move_selection(app, 1);
    } else if (ks == XK_Left || ks == XK_h) {
        move_selection(app, -1);
    } else if (ks == XK_Down || ks == XK_j) {
        move_selection_row(app, 1);
    } else if (ks == XK_Up || ks == XK_k) {
        move_selection_row(app, -1);
    } else if (ks == XK_w || ks == XK_Delete || ks == XK_BackSpace) {
        close_item_at(app, app->selected);
    }
}

static void handle_key_release(App *app, XKeyEvent *ev) {
    if (!app->session_active)
        return;
    if (is_alt_code(app, (KeyCode)ev->keycode)) {
        if (!alt_is_down(app, (KeyCode)ev->keycode))
            end_session(app, true, None);
    } else if (!alt_is_down(app, 0)) {
        end_session(app, true, None);
    }
}

static void handle_motion(App *app, XMotionEvent *ev) {
    if (!app->session_active || !app->hud_visible)
        return;
    if (!app->mouse_armed) {
        int dx = ev->x_root - app->init_ptr_x;
        int dy = ev->y_root - app->init_ptr_y;
        if (dx * dx + dy * dy < 36)
            return;
        app->mouse_armed = true;
    }
    int lx = ev->x_root - app->hud_x;
    int ly = ev->y_root - app->hud_y;
    bool on_close = false;
    int idx = hit_test_card(app, lx, ly, &on_close);
    if (idx != app->hovered || on_close != app->hover_close) {
        app->hovered = idx;
        app->hover_close = on_close;
        if (idx >= 0)
            app->selected = idx;
        redraw_hud(app);
    }
}

static void handle_button_press(App *app, XButtonEvent *ev) {
    if (!app->session_active || !app->hud_visible)
        return;
    int lx = ev->x_root - app->hud_x;
    int ly = ev->y_root - app->hud_y;
    bool on_close = false;
    int idx = hit_test_card(app, lx, ly, &on_close);

    if (ev->button == Button1) {
        if (idx < 0) {
            /* Clicked outside panel -> cancel */
            if (lx < app->panel_x || lx >= app->panel_x + app->panel_w ||
                ly < app->panel_y || ly >= app->panel_y + app->panel_h) {
                end_session(app, false, None);
            }
        } else if (on_close) {
            close_item_at(app, idx);
        } else {
            end_session(app, true, app->items[idx].wid);
        }
    } else if (ev->button == Button2 && idx >= 0) {
        close_item_at(app, idx);
    } else if (ev->button == Button4) {
        move_selection(app, -1);
    } else if (ev->button == Button5) {
        move_selection(app, 1);
    }
}

static void handle_root_property(App *app, XPropertyEvent *ev) {
    if (ev->atom == app->atom_active_window) {
        Window prev = app->last_active_win;
        Window cur = get_window_prop(app->dpy, app->root, app->atom_active_window);
        if (cur != prev) {
            if (prev != None && !app->session_active)
                capture_window_thumbnail(app, prev, 400);
            app->last_active_win = cur;
            if (cur != None && !app->session_active) {
                mru_promote(app, cur);
                WinCache *c = find_or_create_cache(app, cur);
                load_window_icon(app, c);
                capture_window_thumbnail(app, cur, 400);
            }
        }
    } else if (ev->atom == app->atom_client_list) {
        prune_cache_and_mru(app);
    } else if (ev->atom == app->atom_current_desktop) {
        long desk = get_cardinal_prop(app->dpy, app->root, app->atom_current_desktop, 0);
        if (app->session_active && desk != app->session_desktop)
            end_session(app, false, None);
        if (!app->session_active)
            warm_visible_thumbnails(app, desk);
    } else if (ev->atom == app->atom_resource_manager) {
        refresh_dpi_scale(app);
    }
}

static bool acquire_single_instance(App *app, bool replace) {
    app->owner_win = XCreateSimpleWindow(app->dpy, app->root, -10, -10, 1, 1, 0, 0, 0);
    Window existing = XGetSelectionOwner(app->dpy, app->atom_instance);
    if (existing != None && !replace) {
        fprintf(stderr, "win11-alttab: another instance is already running (use --replace)\n");
        return false;
    }
    XSetSelectionOwner(app->dpy, app->atom_instance, app->owner_win, CurrentTime);
    XSync(app->dpy, False);
    if (XGetSelectionOwner(app->dpy, app->atom_instance) != app->owner_win) {
        fprintf(stderr, "win11-alttab: failed to claim selection ownership\n");
        return false;
    }
    if (existing != None) {
        /* Give previous instance a moment to ungrab keys on SelectionClear */
        usleep(40000);
    }
    return true;
}

static int dump_preview_png(App *app, const char *png_path) {
    long desk = get_cardinal_prop(app->dpy, app->root, app->atom_current_desktop, 0);
    if (build_current_desktop_items(app, desk) == 0) {
        fprintf(stderr, "win11-alttab: no eligible windows on current desktop %ld\n", desk);
        return 1;
    }
    for (int i = 0; i < app->item_count; ++i) {
        WinCache *c = find_or_create_cache(app, app->items[i].wid);
        load_window_icon(app, c);
        if (!app->items[i].minimized)
            capture_window_thumbnail(app, app->items[i].wid, 0);
    }
    app->selected = app->item_count > 1 ? 1 : 0;
    app->hovered = -1;
    app->hover_close = false;
    Rect mon = active_monitor_rect(app);
    compute_hud_layout(app, mon);

    cairo_surface_t *surf = cairo_image_surface_create(
        CAIRO_FORMAT_ARGB32, app->hud_w, app->hud_h);
    render_hud_to_surface(app, surf);
    cairo_status_t st = cairo_surface_write_to_png(surf, png_path);
    cairo_surface_destroy(surf);
    if (st != CAIRO_STATUS_SUCCESS) {
        fprintf(stderr, "win11-alttab: failed writing %s\n", png_path);
        return 1;
    }
    printf("Wrote %s (%dx%d, scale=%.2f, items=%d)\n",
           png_path, app->hud_w, app->hud_h, app->scale, app->item_count);
    return 0;
}

static void init_mru_from_stacking(App *app) {
    unsigned long *stack = NULL, sn = 0;
    if (get_prop_u32_array(
            app->dpy, app->root, app->atom_client_list_stacking, XA_WINDOW, &stack, &sn)) {
        for (unsigned long i = 0; i < sn; ++i)
            mru_promote(app, (Window)stack[i]);
        XFree(stack);
    }
    Window active = get_window_prop(app->dpy, app->root, app->atom_active_window);
    app->last_active_win = active;
    if (active != None)
        mru_promote(app, active);
    long desk = get_cardinal_prop(app->dpy, app->root, app->atom_current_desktop, 0);
    warm_visible_thumbnails(app, desk);
}

int main(int argc, char **argv) {
    bool replace = false;
    const char *dump_path = NULL;
    for (int i = 1; i < argc; ++i) {
        if (strcmp(argv[i], "--replace") == 0) {
            replace = true;
        } else if (strcmp(argv[i], "--dump-preview") == 0 && i + 1 < argc) {
            dump_path = argv[++i];
        } else if (strcmp(argv[i], "-h") == 0 || strcmp(argv[i], "--help") == 0) {
            printf("Usage: win11-alttab [--replace] [--dump-preview FILE.png]\n");
            return 0;
        }
    }

    signal(SIGINT, on_signal);
    signal(SIGTERM, on_signal);

    App app;
    memset(&app, 0, sizeof(app));
    app.hovered = -1;

    app.dpy = XOpenDisplay(NULL);
    if (!app.dpy) {
        fprintf(stderr, "win11-alttab: cannot open X11 display\n");
        return 1;
    }
    XSetErrorHandler(x11_error_handler);

    app.screen = DefaultScreen(app.dpy);
    app.root = RootWindow(app.dpy, app.screen);
    app.scale = detect_dpi_scale(app.dpy, app.screen);
    init_argb_visual(&app);
    init_atoms(&app);
    init_keycodes(&app);

    int comp_ev = 0, comp_err = 0;
    if (XCompositeQueryExtension(app.dpy, &comp_ev, &comp_err)) {
        app.has_composite = true;
        XCompositeRedirectSubwindows(app.dpy, app.root, CompositeRedirectAutomatic);
    }
    int rr_ev = 0, rr_err = 0;
    if (XRRQueryExtension(app.dpy, &rr_ev, &rr_err)) {
        app.has_randr = true;
        app.rr_event_base = rr_ev;
    }
    app.fmt_24 = XRenderFindStandardFormat(app.dpy, PictStandardRGB24);
    app.fmt_32 = XRenderFindStandardFormat(app.dpy, PictStandardARGB32);

    init_mru_from_stacking(&app);

    if (dump_path) {
        int rc = dump_preview_png(&app, dump_path);
        XCloseDisplay(app.dpy);
        return rc;
    }

    if (!acquire_single_instance(&app, replace)) {
        XCloseDisplay(app.dpy);
        return 1;
    }

    XSelectInput(app.dpy, app.root, PropertyChangeMask);
    if (app.has_randr)
        XRRSelectInput(app.dpy, app.root, RRScreenChangeNotifyMask);
    grab_passive_keys(&app);
    XFlush(app.dpy);

    int xfd = ConnectionNumber(app.dpy);
    while (!g_quit) {
        while (XPending(app.dpy) > 0) {
            XEvent ev;
            XNextEvent(app.dpy, &ev);
            switch (ev.type) {
            case KeyPress:
                handle_key_press(&app, &ev.xkey);
                break;
            case KeyRelease:
                handle_key_release(&app, &ev.xkey);
                break;
            case MotionNotify:
                handle_motion(&app, &ev.xmotion);
                break;
            case ButtonPress:
                handle_button_press(&app, &ev.xbutton);
                break;
            case Expose:
                if (ev.xexpose.window == app.hud_win && ev.xexpose.count == 0)
                    redraw_hud(&app);
                break;
            case PropertyNotify:
                if (ev.xproperty.window == app.root)
                    handle_root_property(&app, &ev.xproperty);
                break;
            case SelectionClear:
                if (ev.xselectionclear.selection == app.atom_instance)
                    g_quit = 1;
                break;
            case MappingNotify:
                if (ev.xmapping.request == MappingKeyboard ||
                    ev.xmapping.request == MappingModifier) {
                    XRefreshKeyboardMapping(&ev.xmapping);
                    ungrab_passive_keys(&app);
                    init_keycodes(&app);
                    grab_passive_keys(&app);
                }
                break;
            default:
                if (app.has_randr && ev.type == app.rr_event_base + RRScreenChangeNotify) {
                    XRRUpdateConfiguration(&ev);
                    refresh_dpi_scale(&app);
                }
                break;
            }
        }
        if (g_quit)
            break;

        int64_t now = now_ms();
        if (app.session_active) {
            if (!app.hud_visible && app.hud_show_at_ms > 0 && now >= app.hud_show_at_ms) {
                app.hud_show_at_ms = 0;
                if (!alt_is_down(&app, 0))
                    end_session(&app, true, None);
                else
                    show_hud_now(&app);
                continue;
            }
            if (app.next_watchdog_ms > 0 && now >= app.next_watchdog_ms) {
                if (!alt_is_down(&app, 0)) {
                    end_session(&app, true, None);
                    continue;
                }
                app.next_watchdog_ms = now + WATCHDOG_MS;
            }
        } else if (!app.keys_grabbed && app.next_grab_retry_ms > 0 && now >= app.next_grab_retry_ms) {
            grab_passive_keys(&app);
        } else if (
            !app.session_active && app.last_active_win != None &&
            now >= app.next_active_refresh_ms
        ) {
            capture_window_thumbnail(&app, app.last_active_win, ACTIVE_REFRESH_MS - 200);
            app.next_active_refresh_ms = now + ACTIVE_REFRESH_MS;
        }

        int timeout_ms = 250;
        if (app.session_active) {
            int64_t next_due = app.next_watchdog_ms;
            if (!app.hud_visible && app.hud_show_at_ms > 0 &&
                (next_due == 0 || app.hud_show_at_ms < next_due)) {
                next_due = app.hud_show_at_ms;
            }
            if (next_due > 0) {
                int64_t diff = next_due - now;
                timeout_ms = diff <= 1 ? 1 : (diff > 100 ? 100 : (int)diff);
            }
        } else if (!app.keys_grabbed && app.next_grab_retry_ms > 0) {
            int64_t diff = app.next_grab_retry_ms - now;
            timeout_ms = diff <= 1 ? 1 : (diff > 500 ? 500 : (int)diff);
        }

        if (XPending(app.dpy) > 0)
            continue;
        struct pollfd pfd = {.fd = xfd, .events = POLLIN, .revents = 0};
        poll(&pfd, 1, timeout_ms);
    }

    if (app.session_active)
        end_session(&app, false, None);
    for (int i = 0; i < app.cache_count; ++i) {
        if (app.cache[i].thumb)
            cairo_surface_destroy(app.cache[i].thumb);
        if (app.cache[i].icon)
            cairo_surface_destroy(app.cache[i].icon);
    }
    if (app.hud_win != None)
        XDestroyWindow(app.dpy, app.hud_win);
    if (app.owner_win != None)
        XDestroyWindow(app.dpy, app.owner_win);
    XCloseDisplay(app.dpy);
    return 0;
}
