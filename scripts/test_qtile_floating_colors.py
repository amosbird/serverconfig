#!/usr/bin/env python3

import unittest
from unittest import mock

from qtile_test_support import FakeWindow, OfflineQtile


class FloatingBorderColorsTest(unittest.TestCase):
    def setUp(self):
        self.fixture = self.enterContext(OfflineQtile())
        self.config = self.fixture.load()
        self.manager = self.fixture.manager
        self.manager.rebuild()
        self.layout = self.config.floating_layout

    def window(self, name="ordinary", classes=("unknown",), role="normal", wm_type="normal"):
        window = FakeWindow(self.manager, name=name)
        window.get_wm_class = lambda: classes
        window.get_wm_role = lambda: role
        window.get_wm_type = lambda: wm_type
        return window

    def test_designed_floating_windows_use_rainbow_colors(self):
        expected = [
            ("iOA", ("unknown",), "normal", "#F94144"),
            ("Telegram", ("TelegramDesktop",), "normal", "#70A288"),
            ("webchat", ("webchat",), "normal", "#2A9D8F"),
            ("chatgpt", ("chatgpt",), "normal", "#84A98C"),
            ("Bookmarks", ("bookmark-manager",), "normal", "#4F6D7A"),
            ("stardict", ("kitty",), "normal", "#E83E8C"),
            ("scrcpy-phone", ("scrcpy",), "normal", "#38BDF8"),
            ("popup", ("Google-chrome",), "pop-up", "#6A994E"),
            ("copyq", ("copyq",), "normal", "#E9C46A"),
        ]
        for name, classes, role, color in expected:
            with self.subTest(name=name):
                window = self.window(name, classes, role)
                self.assertEqual(self.layout.border_focus.get_border_for_window(window), color)
                self.assertEqual(self.layout.border_normal.get_border_for_window(window), color)

    def test_borderless_utility_windows_have_zero_width(self):
        for title, classes in (("float", ("kitty",)), ("dtpick", ("kitty",)),
                               ("quickshell-dock-popup", ()),
                               ("urxvt_scratchpad", ("kitty",)), ("scrcpy-phone", ("scrcpy",)),
                               ("shot", ("flameshot",)),
                               ("企业微信", ("WeCom", "wecom")),
                               ("微信", ("wechat", "wechat")),
                               ("WeChat", ("WeChat", "WeChat")),
                               ("WeChatAppEx", ("WeChatAppEx", "WeChatAppEx")),
                               ("飞书", ("feishu", "Feishu")),
                               ("Feishu", ("bytedance-feishu", "Bytedance-feishu")),
                               ("libwemeet.so", ("libwemeet.so", "libwemeet.so"))):
            with self.subTest(title=title):
                self.assertEqual(self.layout.border_width.get_border_for_window(
                    self.window(title, classes)), 0)
        self.assertEqual(self.layout.border_width.get_border_for_window(self.window()), 8)

    def test_popup_overlay_wm_types_float_borderless_without_affecting_dialogs(self):
        for wm_type in ("menu", "dropdown", "tooltip", "combo", "dnd", "notification"):
            with self.subTest(wm_type=wm_type):
                window = self.window(wm_type=wm_type)
                self.assertTrue(self.layout.match(window))
                self.assertEqual(self.layout.border_width.get_border_for_window(window), 0)
        for wm_type in ("normal", "dialog", "utility"):
            with self.subTest(wm_type=wm_type):
                window = self.window(wm_type=wm_type)
                self.assertEqual(self.layout.border_width.get_border_for_window(window), 8)

    def test_reload_keeps_conditional_border_width_numeric(self):
        patches = self.fixture.module("patches")
        width = self.layout.border_width
        self.assertIsInstance(width, int)
        self.assertEqual(width + 2, 10)
        window = self.window("float", ("kitty",))
        window._place = mock.Mock()
        # A previous config generation may have left a nonnumeric private cache.
        window._old_bw = object()
        patches.new_place(window, 1, 2, 100, 200, width, self.layout.border_focus)
        self.assertEqual(window._place.call_args.args, (1, 2, 116, 216, 0, "#FFB300"))
        self.assertEqual(window._old_bw, 0)
        # Another generation's conditional object is accepted by capability, not identity.
        other = type("OtherGeneration", (int,), {
            "default": 8, "get_border_for_window": lambda self, window: 0})(8)
        patches.new_place(window, 1, 2, 100, 200, other, "red")
        self.assertEqual(window._place.call_args.args, (1, 2, 100, 200, 0, "red"))

    def test_wecom_and_wechat_notification_overlays_float_without_repositioning_or_border(self):
        patches = self.fixture.module("patches")

        def make_app_win(classes, *, title="企业微信", input_hint=1, net_wm_state=()):
            win = self.window(title, classes)
            win.hints = {"input": input_hint}
            win.window.get_net_wm_state = lambda: list(net_wm_state)
            return win

        # Main WeCom/WeChat windows (input=1, no STAYS_ON_TOP) stay tiled.
        main_wecom = make_app_win(("WeCom", "wecom"), title="企业微信")
        main_wechat = make_app_win(("wechat", "wechat"), title="微信")
        self.assertFalse(self.layout.match(main_wecom))
        self.assertFalse(self.layout.match(main_wechat))

        # Notification toast (input=0 and/or _NET_WM_STATE_STAYS_ON_TOP) floats
        # and keeps its client-specified position via no_reposition_rules.
        # _NET_WM_STATE_ABOVE alone (which Qtile writes on every float when
        # floats_kept_above=True) must NOT classify normal popups as overlays.
        toast = make_app_win(
            ("WeCom", "wecom"),
            input_hint=0,
            net_wm_state=["_NET_WM_STATE_ABOVE", "_NET_WM_STATE_STAYS_ON_TOP"],
        )
        stays_on_top = make_app_win(
            ("wechat", "wechat"),
            input_hint=1,
            net_wm_state=["_NET_WM_STATE_STAYS_ON_TOP"],
        )
        qtile_floated_above = make_app_win(
            ("WeCom", "wecom"),
            input_hint=1,
            net_wm_state=["_NET_WM_STATE_ABOVE"],
        )
        other_app = make_app_win(
            ("kitty", "kitty"),
            input_hint=0,
            net_wm_state=["_NET_WM_STATE_STAYS_ON_TOP"],
        )
        for overlay in (toast, stays_on_top):
            self.assertTrue(self.layout.match(overlay))
            self.assertTrue(any(m.compare(overlay) for m in self.layout.no_reposition_rules))
            self.assertEqual(self.layout.border_width.get_border_for_window(overlay), 0)
        self.assertFalse(self.layout.match(qtile_floated_above))
        self.assertFalse(
            any(m.compare(qtile_floated_above) for m in self.layout.no_reposition_rules)
        )
        self.assertFalse(self.layout.match(other_app))

        # no_reposition_rules calls paint_borders() directly; verify ConditionalBorderWidth unwraps.
        toast._amos_paint_borders = mock.Mock()
        patches.new_paint_borders(toast, self.layout.border_focus, self.layout.border_width)
        toast._amos_paint_borders.assert_called_once_with("#FFB300", 0)
        self.assertEqual(toast._old_bw, 0)

        # Focusable always-on-top meeting windows (PiP / mini bar / share HUD) float
        # borderless without repositioning while remaining focusable (not app overlays);
        # passive non-focusable meeting overlays (input=0) stay blocked as app overlays.
        desktop = self.fixture.module("desktop")
        meeting_pip = make_app_win(
            ("libwemeet.so", "libwemeet.so"),
            title="会议画中画",
            input_hint=1,
            net_wm_state=["_NET_WM_STATE_ABOVE", "_NET_WM_STATE_STAYS_ON_TOP"],
        )
        meeting_osd = make_app_win(
            ("libwemeet.so", "libwemeet.so"),
            title="提示",
            input_hint=0,
            net_wm_state=["_NET_WM_STATE_ABOVE", "_NET_WM_STATE_STAYS_ON_TOP"],
        )
        self.assertFalse(desktop.is_app_overlay(meeting_pip))
        self.assertTrue(desktop.is_meeting_pinned_window(meeting_pip))
        self.assertTrue(self.layout.match(meeting_pip))
        self.assertTrue(any(m.compare(meeting_pip) for m in self.layout.no_reposition_rules))
        self.assertEqual(self.layout.border_width.get_border_for_window(meeting_pip), 0)
        meeting_pip._amos_focus = mock.Mock()
        patches.new_focus(meeting_pip, warp=False)
        meeting_pip._amos_focus.assert_called_once_with(False)

        self.assertTrue(desktop.is_app_overlay(meeting_osd))
        self.assertFalse(desktop.is_meeting_pinned_window(meeting_osd))
        meeting_osd._amos_focus = mock.Mock()
        patches.new_focus(meeting_osd, warp=False)
        meeting_osd._amos_focus.assert_not_called()

        # Mini-program windows (WeChatAppEx) float borderless at their natural portrait size
        # without being forced into no_reposition_rules (Qtile centers them on screen).
        miniprogram = make_app_win(
            ("com.tencent.wechatappex", "WeChatAppEx"),
            input_hint=1,
            net_wm_state=[],
        )
        self.assertTrue(self.layout.match(miniprogram))
        self.assertFalse(any(m.compare(miniprogram) for m in self.layout.no_reposition_rules))
        self.assertEqual(self.layout.border_width.get_border_for_window(miniprogram), 0)

        # Resizable WeCom/WeChat sub-dialogs with PMaxSize smaller than screen (e.g. 群公告:
        # min 804x1204, max 1120x1760 on a 1920x1080 fixture screen) float borderless, while
        # full-screen PMaxSize (WeChat main window) and unrelated apps stay tiled.
        announcement = make_app_win(("WeCom", "wecom"), input_hint=1, net_wm_state=[])
        announcement.name = "群公告"
        announcement.hints.update({
            "flags": {"PMinSize", "PMaxSize"},
            "min_width": 804, "min_height": 1204,
            "max_width": 1120, "max_height": 1760,
        })
        self.assertTrue(self.layout.match(announcement))
        self.assertFalse(any(m.compare(announcement) for m in self.layout.no_reposition_rules))
        self.assertEqual(self.layout.border_width.get_border_for_window(announcement), 0)

        main_wechat_max = make_app_win(("wechat", "wechat"), title="微信")
        main_wechat_max.hints.update({
            "flags": {"PMinSize", "PMaxSize"},
            "min_width": 984, "min_height": 980,
            "max_width": 1920, "max_height": 1080,
        })
        self.assertFalse(self.layout.match(main_wechat_max))

        # Unbounded WeCom sub-windows (no PMaxSize, no WM_TRANSIENT_FOR):
        # 1) blank-titled popup (" "), and
        # 2) secondary "企业微信" window when the primary main window is already tiled.
        blank_popup = make_app_win(("WeCom", "wecom"), title=" ")
        self.assertTrue(self.layout.match(blank_popup))
        self.assertFalse(any(m.compare(blank_popup) for m in self.layout.no_reposition_rules))
        self.assertEqual(self.layout.border_width.get_border_for_window(blank_popup), 0)

        self.fixture.manager.windows_map[1001] = main_wecom
        main_wecom.floating = False
        second_wecom = make_app_win(("WeCom", "wecom"), title="企业微信")
        self.assertFalse(self.layout.match(main_wecom))
        self.assertTrue(self.layout.match(second_wecom))
        self.assertFalse(any(m.compare(second_wecom) for m in self.layout.no_reposition_rules))
        self.assertEqual(self.layout.border_width.get_border_for_window(second_wecom), 0)

        # Embedded meeting room (libwemeet.so) stays tiled unless bounded/dialog.
        meeting_room = make_app_win(("libwemeet.so", "libwemeet.so"), title="会议")
        self.assertFalse(self.layout.match(meeting_room))

        other_bounded = make_app_win(("kitty", "kitty"), input_hint=1, net_wm_state=[])
        other_bounded.hints.update({
            "flags": {"PMinSize", "PMaxSize"},
            "min_width": 400, "min_height": 400,
            "max_width": 800, "max_height": 800,
        })
        self.assertFalse(self.layout.match(other_bounded))

    def test_undesigned_floating_windows_keep_original_yellow(self):
        for window in (self.window(), self.window("dtpick", ("kitty",))):
            self.assertEqual(self.layout.border_focus.get_border_for_window(window), "#FFB300")
            self.assertEqual(self.layout.border_normal.get_border_for_window(window), "#FFB300")

    def test_desktop_layout_workspaces_float_all_windows_and_keep_primary_and_meeting_safe(self):
        desktop = self.fixture.module("desktop")
        self.manager.groups_map["2"].layout = desktop.DesktopLayout().clone(
            self.manager.groups_map["2"]
        )
        self.manager.groups_map["3"].layout = desktop.DesktopLayout().clone(
            self.manager.groups_map["3"]
        )
        self.manager.groups_map["4"].layout = desktop.DesktopLayout().clone(
            self.manager.groups_map["4"]
        )

        def make_win(wid, group_name, classes, title):
            win = FakeWindow(self.manager, wid=wid, group=group_name, name=title)
            win.get_wm_class = lambda: classes
            win.get_wm_type = lambda: "normal"
            win.hints = {"input": 1}
            win.window.get_net_wm_state = lambda: []
            return win

        wecom_main = make_win(2001, "2", ("WeCom", "wecom"), "企业微信")
        wecom_popup = make_win(2002, "2", ("WeCom", "wecom"), "企业微信")
        wecom_dialog = make_win(2006, "2", ("WeCom", "wecom"), "转发")
        wecom_dialog.get_wm_type = lambda: "dialog"
        wecom_dialog.width, wecom_dialog.height = 800, 600
        meeting = make_win(2003, "2", ("libwemeet.so", "libwemeet.so"), "企业微信会议")
        meeting_dialog = make_win(2004, "2", ("libwemeet.so", "libwemeet.so"), "设置")
        helper_in_2 = make_win(2005, "2", ("unknown-helper",), "Preview")
        wechat_main = make_win(3001, "3", ("wechat", "wechat"), "微信")
        wechat_popup = make_win(3002, "3", ("wechat", "wechat"), "图片查看")
        feishu_main = make_win(3501, "4", ("feishu", "Feishu"), "消息 - 飞书")
        feishu_doc = make_win(3502, "4", ("feishu", "Feishu"), "周报文档 - 飞书")
        tiled_kitty = make_win(4001, "h", ("kitty", "kitty"), "local")

        # Every window on DesktopLayout groups floats natively; tiling groups stay untouched.
        for win in (
            wecom_main, wecom_popup, wecom_dialog, meeting, meeting_dialog, helper_in_2,
            wechat_main, wechat_popup, feishu_main, feishu_doc,
        ):
            self.assertTrue(self.layout.match(win), win.name)
            win.floating = True
        self.assertFalse(self.layout.match(tiled_kitty))

        # Canonical primary detection works when both primary and secondary windows are floating:
        # Escape only grabs explicit small WeCom dialogs and never hijacks main/standalone WeCom,
        # Meeting, WeChat (native Esc + layered Back), or Feishu windows.
        self.assertTrue(desktop.is_app_primary_window(wecom_main))
        self.assertFalse(desktop.is_app_primary_window(wecom_popup))
        self.assertFalse(desktop.is_app_primary_window(wecom_dialog))
        self.assertTrue(desktop.is_app_primary_window(wechat_main))
        self.assertFalse(desktop.is_app_primary_window(wechat_popup))
        self.assertTrue(desktop.is_app_primary_window(feishu_main))
        self.assertFalse(desktop.is_app_primary_window(feishu_doc))
        self.assertIsNone(desktop.esc_action_for_window(wecom_main))
        self.assertIsNone(desktop.esc_action_for_window(wecom_popup))
        self.assertEqual(desktop.esc_action_for_window(wecom_dialog), "close")
        self.assertIsNone(desktop.esc_action_for_window(meeting))
        self.assertIsNone(desktop.esc_action_for_window(meeting_dialog))
        self.assertIsNone(desktop.esc_action_for_window(wechat_main))
        self.assertIsNone(desktop.esc_action_for_window(wechat_popup))
        self.assertIsNone(desktop.esc_action_for_window(feishu_main))
        self.assertIsNone(desktop.esc_action_for_window(feishu_doc))


if __name__ == "__main__":
    unittest.main()
