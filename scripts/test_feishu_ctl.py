#!/usr/bin/env python3
"""Offline unit tests for scripts/feishu-ctl and .config/feishu-flags.conf."""

import base64
import hashlib
import importlib.machinery
import importlib.util
import json
import os
import signal
import socket
import struct
import tempfile
import threading
import unittest
from pathlib import Path
from unittest import mock

REPO_ROOT = Path(__file__).resolve().parent.parent
FEISHU_CTL_PATH = REPO_ROOT / "scripts" / "feishu-ctl"
FEISHU_FLAGS_PATH = REPO_ROOT / ".config" / "feishu-flags.conf"


def _load_feishu_ctl():
    loader = importlib.machinery.SourceFileLoader("feishu_ctl_mod", str(FEISHU_CTL_PATH))
    spec = importlib.util.spec_from_loader(loader.name, loader)
    assert spec is not None
    mod = importlib.util.module_from_spec(spec)
    loader.exec_module(mod)
    return mod


class _MockCDPServer:
    """Tiny loopback HTTP + RFC 6455 WebSocket server mocking Feishu CDP."""

    def __init__(self, targets_builder, ws_handler):
        self._targets_builder = targets_builder
        self._ws_handler = ws_handler
        self._sock = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
        self._sock.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
        self._sock.bind(("127.0.0.1", 0))
        self.port = self._sock.getsockname()[1]
        self._sock.listen(8)
        self._sock.settimeout(0.2)
        self._stop = threading.Event()
        self._thread = threading.Thread(target=self._serve, daemon=True)

    def __enter__(self):
        self._thread.start()
        return self

    def __exit__(self, *_exc):
        self._stop.set()
        self._sock.close()
        self._thread.join(timeout=2.0)

    def _serve(self):
        while not self._stop.is_set():
            try:
                conn, _ = self._sock.accept()
            except OSError:
                continue
            threading.Thread(target=self._handle_conn, args=(conn,), daemon=True).start()

    @staticmethod
    def _recv_exact(conn, buf, n):
        while len(buf) < n:
            chunk = conn.recv(4096)
            if not chunk:
                raise ConnectionError("EOF")
            buf.extend(chunk)
        out = bytes(buf[:n])
        del buf[:n]
        return out

    def _handle_conn(self, conn):
        try:
            conn.settimeout(2.0)
            buf = bytearray()
            while b"\r\n\r\n" not in buf:
                chunk = conn.recv(4096)
                if not chunk:
                    return
                buf.extend(chunk)
            end = buf.find(b"\r\n\r\n")
            raw_hdr = bytes(buf[:end]).decode("latin-1")
            del buf[: end + 4]
            lines = raw_hdr.split("\r\n")
            req_path = lines[0].split(" ")[1]
            headers = {}
            for line in lines[1:]:
                if ":" in line:
                    k, v = line.split(":", 1)
                    headers[k.strip().lower()] = v.strip()

            if req_path == "/json/list":
                body = json.dumps(self._targets_builder(self.port)).encode("utf-8")
                resp = (
                    "HTTP/1.1 200 OK\r\n"
                    "Content-Type: application/json\r\n"
                    f"Content-Length: {len(body)}\r\n"
                    "Connection: close\r\n\r\n"
                ).encode("ascii") + body
                conn.sendall(resp)
                return

            if headers.get("upgrade", "").lower() == "websocket":
                key = headers["sec-websocket-key"]
                accept = base64.b64encode(
                    hashlib.sha1(
                        (key + "258EAFA5-E914-47DA-95CA-C5AB0DC85B11").encode("ascii")
                    ).digest()
                ).decode("ascii")
                conn.sendall(
                    (
                        "HTTP/1.1 101 Switching Protocols\r\n"
                        "Upgrade: websocket\r\n"
                        "Connection: Upgrade\r\n"
                        f"Sec-WebSocket-Accept: {accept}\r\n\r\n"
                    ).encode("ascii")
                )
                b1, b2 = self._recv_exact(conn, buf, 2)
                length = b2 & 0x7F
                if length == 126:
                    length = struct.unpack("!H", self._recv_exact(conn, buf, 2))[0]
                elif length == 127:
                    length = struct.unpack("!Q", self._recv_exact(conn, buf, 8))[0]
                mask = self._recv_exact(conn, buf, 4) if (b2 & 0x80) else None
                payload = self._recv_exact(conn, buf, length)
                if mask is not None:
                    payload = bytes(b ^ mask[i & 3] for i, b in enumerate(payload))
                msg = json.loads(payload.decode("utf-8"))
                reply_value = self._ws_handler(req_path, msg)
                reply = json.dumps({
                    "id": msg["id"],
                    "result": {"result": {"type": "object", "value": reply_value}},
                }).encode("utf-8")
                frame = bytearray([0x81])
                if len(reply) < 126:
                    frame.append(len(reply))
                elif len(reply) < 65536:
                    frame.append(126)
                    frame.extend(struct.pack("!H", len(reply)))
                else:
                    frame.append(127)
                    frame.extend(struct.pack("!Q", len(reply)))
                frame.extend(reply)
                conn.sendall(bytes(frame))
        except Exception:
            pass
        finally:
            try:
                conn.close()
            except OSError:
                pass


class FeishuCtlTests(unittest.TestCase):
    def setUp(self):
        self.mod = _load_feishu_ctl()

    def test_feishu_flags_conf_enables_ephemeral_cdp(self):
        text = FEISHU_FLAGS_PATH.read_text(encoding="utf-8")
        flags = [line.strip() for line in text.splitlines() if line.strip() and not line.startswith("#")]
        self.assertIn("--saman-shell-api-local-debug", flags)
        self.assertIn("--remote-debugging-port=0", flags)

    def test_find_quit_menu_item_id_matches_feishu_sni_layout(self):
        # Real Feishu GetLayout tree captured from org.kde.StatusNotifierItem-<pid>-1.
        real_tree = (0, {}, [(1, {"label": "打开飞书"}, []), (2, {"label": "退出飞书"}, [])])
        self.assertEqual(self.mod.find_quit_menu_item_id(real_tree), 2)

        en_tree = (0, {}, [(1, {"label": "Open Feishu"}, []), (7, {"label": "_Quit Feishu"}, [])])
        self.assertEqual(self.mod.find_quit_menu_item_id(en_tree), 7)

        nested_tree = (0, {}, [(1, {"label": "More"}, [(9, {"label": "&Exit"}, [])])])
        self.assertEqual(self.mod.find_quit_menu_item_id(nested_tree), 9)

        no_quit_tree = (0, {}, [(1, {"label": "打开飞书"}, [])])
        self.assertIsNone(self.mod.find_quit_menu_item_id(no_quit_tree))

    def test_is_feishu_pid_verifies_install_prefix(self):
        with mock.patch.object(
            self.mod.os,
            "readlink",
            side_effect=lambda p: {
                "/proc/101/exe": "/opt/bytedance/feishu/feishu",
                "/proc/102/exe": "/usr/bin/google-chrome",
            }[p],
        ):
            self.assertTrue(self.mod.is_feishu_pid(101))
            self.assertFalse(self.mod.is_feishu_pid(102))
            self.assertFalse(self.mod.is_feishu_pid(0))
            self.assertFalse(self.mod.is_feishu_pid(None))

    def test_cmd_quit_fallback_chain_and_pid_safety(self):
        # 1. Non-Feishu PID fails closed without calling D-Bus/CDP/SIGTERM.
        with (
            mock.patch.object(self.mod, "is_feishu_pid", return_value=False),
            mock.patch.object(self.mod, "quit_via_dbus_menu") as m_dbus,
            mock.patch.object(self.mod, "quit_via_cdp") as m_cdp,
            mock.patch.object(self.mod.os, "kill") as m_kill,
        ):
            self.assertEqual(self.mod.cmd_quit(99999), 1)
            m_dbus.assert_not_called()
            m_cdp.assert_not_called()
            m_kill.assert_not_called()

        # 2. D-Bus SNI menu succeeds first; skips CDP and SIGTERM.
        with (
            mock.patch.object(self.mod, "is_feishu_pid", return_value=True),
            mock.patch.object(self.mod, "quit_via_dbus_menu", return_value=True) as m_dbus,
            mock.patch.object(self.mod, "quit_via_cdp") as m_cdp,
            mock.patch.object(self.mod.os, "kill") as m_kill,
        ):
            self.assertEqual(self.mod.cmd_quit(12345), 0)
            m_dbus.assert_called_once_with(pid=12345)
            m_cdp.assert_not_called()
            m_kill.assert_not_called()

        # 3. D-Bus fails -> CDP ShellAPI.app.quitApp() succeeds.
        with (
            mock.patch.object(self.mod, "is_feishu_pid", return_value=True),
            mock.patch.object(self.mod, "quit_via_dbus_menu", return_value=False),
            mock.patch.object(self.mod, "quit_via_cdp", return_value=True) as m_cdp,
            mock.patch.object(self.mod.os, "kill") as m_kill,
        ):
            self.assertEqual(self.mod.cmd_quit(12345), 0)
            m_cdp.assert_called_once()
            m_kill.assert_not_called()

        # 4. Both D-Bus and CDP fail -> graceful SIGTERM to verified Feishu PID.
        with (
            mock.patch.object(self.mod, "is_feishu_pid", return_value=True),
            mock.patch.object(self.mod, "quit_via_dbus_menu", return_value=False),
            mock.patch.object(self.mod, "quit_via_cdp", return_value=False),
            mock.patch.object(self.mod.os, "kill") as m_kill,
        ):
            self.assertEqual(self.mod.cmd_quit(12345), 0)
            m_kill.assert_called_once_with(12345, signal.SIGTERM)

    def test_prioritize_cdp_targets_orders_messenger_before_main_window(self):
        targets = [
            {"type": "service_worker", "url": "https://feishu.cn/sw.js", "webSocketDebuggerUrl": "ws://127.0.0.1:1/sw"},
            {"type": "page", "url": "lark://main-window/index.html", "title": "飞书", "webSocketDebuggerUrl": "ws://127.0.0.1:1/main"},
            {"type": "webview", "url": "lark://messenger/index.html", "title": "Messenger", "webSocketDebuggerUrl": "ws://127.0.0.1:1/msg"},
        ]
        ordered = self.mod.prioritize_cdp_targets(targets)
        self.assertEqual(
            [t["webSocketDebuggerUrl"] for t in ordered],
            ["ws://127.0.0.1:1/msg", "ws://127.0.0.1:1/main"],
        )

    def test_cmd_next_unread_cdp_roundtrip_and_cross_target_tab_switch(self):
        calls = []

        def build_targets(port):
            return [
                {
                    "type": "page",
                    "url": "lark://main-window/index.html",
                    "title": "飞书",
                    "webSocketDebuggerUrl": f"ws://127.0.0.1:{port}/main",
                },
                {
                    "type": "webview",
                    "url": "lark://messenger/index.html",
                    "title": "Messenger",
                    "webSocketDebuggerUrl": f"ws://127.0.0.1:{port}/msg",
                },
            ]

        def ws_handler(path, msg):
            calls.append(path)
            if path == "/msg":
                if calls.count("/msg") == 1:
                    return {
                        "status": "found_unclickable",
                        "feedId": "oc_unread_1",
                        "needSwitchTab": True,
                    }
                return {"status": "activated", "feedId": "oc_unread_1", "needSwitchTab": False}
            if path == "/main":
                return {"ok": True, "switched": True}
            return {"status": "not_messenger_target"}

        with _MockCDPServer(build_targets, ws_handler) as server:
            with tempfile.TemporaryDirectory() as tmpdir:
                port_file = Path(tmpdir) / "DevToolsActivePort"
                port_file.write_text(f"{server.port}\n/devtools/browser/test-id\n", encoding="utf-8")
                with (
                    mock.patch.dict(os.environ, {"FEISHU_DEVTOOLS_PORT_FILE": str(port_file)}),
                    mock.patch.object(self.mod, "_fallback_x11_next_unread") as m_fallback,
                ):
                    self.assertEqual(self.mod.cmd_next_unread(0x6600004), 0)
                    m_fallback.assert_not_called()
        # First probes /msg, switches tab on /main, then retries /msg to click.
        self.assertEqual(calls, ["/msg", "/main", "/msg"])

    def test_cmd_next_unread_no_unread_does_not_switch_tabs_or_fallback(self):
        calls = []

        def build_targets(port):
            return [
                {
                    "type": "webview",
                    "url": "lark://messenger/index.html",
                    "webSocketDebuggerUrl": f"ws://127.0.0.1:{port}/msg",
                },
                {
                    "type": "page",
                    "url": "lark://main-window/index.html",
                    "webSocketDebuggerUrl": f"ws://127.0.0.1:{port}/main",
                },
            ]

        def ws_handler(path, _msg):
            calls.append(path)
            return {"status": "no_unread"}

        with _MockCDPServer(build_targets, ws_handler) as server:
            with tempfile.TemporaryDirectory() as tmpdir:
                port_file = Path(tmpdir) / "DevToolsActivePort"
                port_file.write_text(f"{server.port}\n/devtools/browser/test-id\n", encoding="utf-8")
                with (
                    mock.patch.dict(os.environ, {"FEISHU_DEVTOOLS_PORT_FILE": str(port_file)}),
                    mock.patch.object(self.mod, "_fallback_x11_next_unread") as m_fallback,
                ):
                    self.assertEqual(self.mod.cmd_next_unread(0x6600004), 0)
                    m_fallback.assert_not_called()
        self.assertEqual(calls, ["/msg"])

    def test_x11_fallback_requires_matching_active_window(self):
        with (
            mock.patch.object(self.mod, "read_devtools_port", return_value=None),
            mock.patch.object(self.mod.shutil, "which", return_value="/usr/bin/xdotool"),
            mock.patch.object(self.mod.subprocess, "check_output", return_value=b"9999\n"),
            mock.patch.object(self.mod.subprocess, "run") as m_run,
        ):
            self.assertEqual(self.mod.cmd_next_unread(1234), 1)
            m_run.assert_not_called()

        with (
            mock.patch.object(self.mod, "read_devtools_port", return_value=None),
            mock.patch.object(self.mod.shutil, "which", return_value="/usr/bin/xdotool"),
            mock.patch.object(self.mod.subprocess, "check_output", return_value=b"1234\n"),
            mock.patch.object(self.mod.subprocess, "run") as m_run,
        ):
            self.assertEqual(self.mod.cmd_next_unread(1234), 0)
            m_run.assert_called_once()
            self.assertEqual(
                m_run.call_args.args[0],
                ["/usr/bin/xdotool", "key", "--clearmodifiers", "ctrl+shift+Down"],
            )


if __name__ == "__main__":
    unittest.main()
