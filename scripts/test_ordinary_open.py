#!/usr/bin/env python3

import importlib.util
import io
import json
import os
import pathlib
import queue
import select
import socket
import subprocess
import sys
import tempfile
import threading
import time
import unittest
from unittest import mock

ROOT = pathlib.Path(__file__).resolve().parents[1]
HOST_PATH = ROOT / "chromium/external-links/host.py"
spec = importlib.util.spec_from_file_location("ordinary_open_host", HOST_PATH)
host = importlib.util.module_from_spec(spec)
spec.loader.exec_module(host)


def temporary_directory(test):
    worktrees = next((path for path in ROOT.parents if path.name == ".worktrees"), None)
    if worktrees is None:
        common = subprocess.check_output(
            ["git", "rev-parse", "--path-format=absolute", "--git-common-dir"],
            cwd=ROOT, text=True, timeout=2,
        ).strip()
        worktrees = pathlib.Path(common).parent / ".worktrees"
    temporary_root = worktrees / ".tmp"
    temporary_root.mkdir(parents=True, mode=0o700, exist_ok=True)
    directory = tempfile.TemporaryDirectory(prefix="o-", dir=temporary_root)
    test.addCleanup(directory.cleanup)
    return pathlib.Path(directory.name)


def track_server(test, server):
    def close():
        server.close()
        if server.thread is not None:
            test.assertFalse(server.thread.is_alive(), "ordinary server did not stop")
        with server.lock:
            test.assertFalse(any(worker.is_alive() for worker in server.workers),
                             "ordinary server worker did not stop")

    test.addCleanup(close)
    return server


def start_worker(test, target):
    errors = queue.Queue()

    def run():
        try:
            target()
        except BaseException:
            errors.put(sys.exc_info())

    worker = threading.Thread(target=run, daemon=True)

    def finish():
        worker.join(timeout=2)
        test.assertFalse(worker.is_alive(), "fixture worker did not stop")
        if not errors.empty():
            _, error, traceback = errors.get_nowait()
            raise error.with_traceback(traceback)

    test.addCleanup(finish)
    worker.start()
    return finish


def readiness_barrier(test, path):
    os.mkfifo(path, 0o600)
    descriptor = os.open(path, os.O_RDWR | os.O_NONBLOCK)
    test.addCleanup(os.close, descriptor)

    def wait():
        readable, _, _ = select.select([descriptor], [], [], 2)
        test.assertEqual(readable, [descriptor], "fixture readiness barrier timed out")
        test.assertEqual(os.read(descriptor, 1), b"1")

    return wait


class OrdinaryOpenSocketTest(unittest.TestCase):
    def setUp(self):
        self.runtime = temporary_directory(self)
        self.path = self.runtime / "s"
        self.outbound = queue.Queue()
        self.server = track_server(self, host.OrdinaryOpenServer(
            self.outbound, path=self.path, timeout=1,
        ))
        self.server.start()

    def request(self, request_id="request-one"):
        return {
            "version": 1,
            "request_id": request_id,
            "operation": "ordinary_open",
            "url": "https://example.test/path",
            "focus": True,
            "deadline_ms": 2_000_000_000_000,
        }

    def connect(self, request):
        client = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        self.addCleanup(client.close)
        client.settimeout(2)
        client.connect(str(self.path))
        client.sendall(host.encode_ordinary_open_message(request))
        return client

    def test_exact_request_correlation_and_permissions(self):
        client = self.connect(self.request())
        event = self.outbound.get(timeout=1)
        self.assertEqual(event["payload"]["request_id"], "request-one")
        self.assertEqual(event["payload"], self.request())
        completion = host.ordinary_open_response("request-one", "applied")
        self.server.complete(completion)
        self.assertEqual(host.read_ordinary_open_message(client), completion)
        client.close()
        self.assertEqual(self.path.stat().st_mode & 0o777, 0o600)
        self.assertEqual(self.path.parent.stat().st_mode & 0o777, 0o700)

    def test_strict_deadline_is_required_for_native_ordinary_mutations(self):
        identity = ["system-boot", 4242, "123"]
        broker = host.BrowserBroker(outbound=queue.Queue(),
                                    browser={"pid": 4242, "starttime": "123"})
        binding = mock.Mock()
        binding.browser_incarnation.return_value = identity
        binding.prepare_ordinary_window.return_value = {"xid": 42, "nonce": "a" * 32}
        broker.x11_binding = mock.Mock(return_value=binding)
        envelope = {
            "version": 1,
            "id": "deadline-native",
            "service": "ordinary_open",
            "operation": "prepare",
            "payload": {"nonce": "a" * 32},
        }
        with self.assertRaisesRegex(ValueError, "payload"):
            broker.handle_request(envelope)
        with self.assertRaisesRegex(TimeoutError, "deadline"):
            broker.handle_request({**envelope, "payload": {
                "nonce": "a" * 32, "deadline_ms": int(time.time() * 1000) - 1,
            }})
        deadline = int(time.time() * 1000) + 30_000
        self.assertEqual(broker.handle_request({**envelope, "payload": {
            "nonce": "a" * 32, "deadline_ms": deadline,
        }}), {"xid": 42, "nonce": "a" * 32})
        binding.prepare_ordinary_window.assert_called_once_with(
            {"nonce": "a" * 32}, expected_identity=identity, deadline=mock.ANY)
        self.assertLessEqual(binding.prepare_ordinary_window.call_args.kwargs["deadline"],
                             time.monotonic() + 30)

    def test_native_prepare_preserves_caller_budget_across_identity_discovery_and_probe(self):
        spec = importlib.util.spec_from_file_location(
            "deadline_x11", ROOT / "chromium/external-links/x11_binding.py")
        binding = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(binding)
        for phase in ("identity", "discovery", "probe"):
            with self.subTest(phase=phase):
                clock = [10.0]
                nonce = "a" * 32
                identity = ["boot", 4242, "123"]
                values = {}
                adapter = mock.Mock()
                adapter.windows.return_value = [42]
                adapter.title.return_value = f"__ABUSH_ORDINARY__:{nonce}"
                adapter.wm_class.return_value = ["chromium"]
                adapter.pid.return_value = 4242
                adapter.property.side_effect = lambda _window, name, *_args: values.get(name, "")
                adapter.set_text.side_effect = lambda _window, name, value: values.update({name: value})

                def incarnation(_pid):
                    if phase == "identity":
                        clock[0] = 10.125
                    return identity

                def discover():
                    if phase == "discovery":
                        clock[0] = 10.125
                    return [42]

                adapter.windows.side_effect = discover
                calls = []

                def ipc(selectors, function, arguments=(), deadline=None):
                    calls.append(function)
                    self.assertIn(function, {"doc", "info"}, "late prepare must never be dispatched")
                    self.assertEqual(deadline, 10.125)
                    if function == "doc":
                        return "prepare_ordinary_window(manager, xid: int, expected_json: str = '')\n"
                    clock[0] = 10.125
                    return {"id": 42, "group": "e", "name": adapter.title(42)}

                broker = host.BrowserBroker(browser={"pid": 4242, "starttime": "123"})
                broker.x11_binding = mock.Mock(return_value=binding)
                native = host.NativeBrokerHost(ordinary_open_factory=None, browser={
                    "pid": 4242, "starttime": "123", "profile": pathlib.Path(),
                    "browser_boot_id": "test-boot"})
                native.broker = broker
                request = {
                    "version": 1, "id": "deadline-native", "service": "ordinary_open",
                    "operation": "prepare", "payload": {"nonce": nonce, "deadline_ms": 1_000_125},
                }
                with mock.patch.object(host.time, "time", return_value=1000.0), \
                        mock.patch.object(host.time, "monotonic", side_effect=lambda: clock[0]), \
                        mock.patch.object(binding, "XcffibAdapter", return_value=adapter), \
                        mock.patch.object(binding, "browser_process", return_value=True), \
                        mock.patch.object(binding, "browser_incarnation", side_effect=incarnation), \
                        mock.patch.object(binding, "qtile_ipc_call", side_effect=ipc), \
                        mock.patch.object(host.logging, "warning") as warning:
                    native._respond(request)
                response = native.outbound.get_nowait()
                self.assertIn("deadline expired", response["error"])
                warning.assert_called_once()
                self.assertNotIn(nonce, str(warning.call_args))
                self.assertEqual(calls, ["doc", "info"] if phase == "probe" else [])
                if phase != "probe":
                    adapter.set_text.assert_not_called()
                    adapter.finish.assert_not_called()

    def test_native_activate_forwards_explicit_caller_deadline(self):
        binding = mock.Mock()
        binding.activate_ordinary_window.return_value = {"xid": 42, "nonce": "a" * 32}
        broker = host.BrowserBroker()
        broker.x11_binding = mock.Mock(return_value=binding)
        with mock.patch.object(host.time, "time", return_value=1000.0), \
                mock.patch.object(host.time, "monotonic", return_value=10.0):
            result = broker.handle_request({
                "version": 1, "id": "deadline-native", "service": "ordinary_open",
                "operation": "activate", "payload": {
                    "nonce": "a" * 32, "xid": 42, "deadline_ms": 1_000_125},
            })
        self.assertEqual(result, {"xid": 42, "nonce": "a" * 32})
        binding.activate_ordinary_window.assert_called_once_with(
            {"nonce": "a" * 32, "xid": 42}, deadline=10.125)

    def test_native_activate_shares_budget_through_lookup_identity_doc_and_final_info(self):
        import test_abush_browser_x11_unit as native_tests

        binding = native_tests.binding
        compatibility = native_tests.OrdinaryIPCCompatibilityTest()
        for legacy in (False, True):
            for phase in ("lookup", "identity", "doc", "info", "complete"):
                with self.subTest(legacy=legacy, phase=phase):
                    clock = [10.0]
                    nonce, adapter = compatibility.fixture()
                    adapter.active_window = lambda: 22

                    def lookup():
                        clock[0] = 10.125 if phase == "lookup" else 10.03125
                        return binding

                    def incarnation(_pid):
                        if phase == "identity":
                            clock[0] = 10.125
                        return ["boot", 4242, "start"]

                    def observe(name, _adapter):
                        if name == "doc":
                            clock[0] = 10.125 if phase == "doc" else 10.0625
                        elif name == "info":
                            clock[0] = 10.125 if phase == "info" else 10.09375

                    broker = host.BrowserBroker()
                    broker.x11_binding = mock.Mock(side_effect=lookup)
                    native = host.NativeBrokerHost(ordinary_open_factory=None, browser={
                        "pid": 4242, "starttime": "start", "profile": pathlib.Path(),
                        "browser_boot_id": "test-boot"})
                    native.broker = broker
                    request = {
                        "version": 1, "id": "deadline-native", "service": "ordinary_open",
                        "operation": "activate", "payload": {
                            "nonce": nonce, "xid": 22, "deadline_ms": 1_000_125},
                    }
                    with mock.patch.object(host.time, "time", return_value=1000.0), \
                            mock.patch.object(host.time, "monotonic", side_effect=lambda: clock[0]), \
                            mock.patch.object(binding, "XcffibAdapter", return_value=adapter), \
                            mock.patch.object(binding, "browser_process", return_value=True), \
                            mock.patch.object(binding, "browser_incarnation", side_effect=incarnation), \
                            compatibility.transport(adapter, legacy=legacy, hook=observe) as state:
                        native._respond(request)
                    response = native.outbound.get_nowait()
                    calls, window, root = state
                    names = [data[1] for data in calls]
                    expected = {
                        "lookup": [], "identity": [], "doc": ["doc"],
                        "info": ["doc", "activate_ordinary_window", "info"],
                        "complete": ["doc", "activate_ordinary_window", "info"],
                    }
                    self.assertEqual(names, expected[phase])
                    if phase == "complete":
                        self.assertEqual(response["payload"], {"xid": 22, "nonce": nonce})
                        self.assertNotIn("error", response)
                    else:
                        self.assertIn("deadline expired", response["error"])
                        self.assertNotIn("payload", response)
                    if phase in {"info", "complete"}:
                        window.focus.assert_called_once_with(warp=False)
                        root.groups_map["f"].toscreen.assert_called_once_with()
                    else:
                        window.focus.assert_not_called()
                        root.groups_map["f"].toscreen.assert_not_called()
                    self.assertFalse(adapter.finished)

    def test_native_ordinary_prepare_requires_current_browser_incarnation(self):
        binding = mock.Mock()
        request = {
            "version": 1, "id": "ordinary-identity", "service": "ordinary_open",
            "operation": "prepare",
            "payload": {"nonce": "a" * 32, "deadline_ms": int(time.time() * 1000) + 30_000},
        }
        broker = host.BrowserBroker(outbound=queue.Queue())
        broker.x11_binding = mock.Mock(return_value=binding)
        with self.assertRaisesRegex(ValueError, "trusted ordinary browser identity"):
            broker.handle_request(request)
        broker.browser = {"pid": 4242, "starttime": "123"}
        for identity in (None, ["system-boot", 4242, "456"]):
            binding.browser_incarnation.return_value = identity
            with self.subTest(identity=identity), self.assertRaisesRegex(
                    ValueError, "ordinary browser incarnation changed"):
                broker.handle_request(request)
        binding.prepare_ordinary_window.assert_not_called()

    def test_validate_request_rejects_non_web_and_non_file_schemes(self):
        request = self.request("scheme-check")
        for url in (
            "chrome-extension://id/page", "javascript:alert(1)", "data:text/plain,x",
            "file://remote/share", "https:///missing-host",
        ):
            with self.subTest(url=url), self.assertRaisesRegex(ValueError, "URL"):
                host.validate_ordinary_open_request({**request, "url": url})
        validated = host.validate_ordinary_open_request({
            **request, "url": "file:///home/amos/a.txt",
        })
        self.assertEqual(validated["url"], "file:///home/amos/a.txt")

    def test_duplicate_request_reuses_one_event_and_terminal_completion(self):
        first = self.connect(self.request())
        second = self.connect(self.request())
        self.assertEqual(self.outbound.get(timeout=1)["payload"], self.request())
        with self.assertRaises(queue.Empty):
            self.outbound.get(timeout=0.05)
        completion = host.ordinary_open_response("request-one", "unknown")
        self.server.complete(completion)
        self.assertEqual(host.read_ordinary_open_message(first), completion)
        self.assertEqual(host.read_ordinary_open_message(second), completion)
        first.close()
        second.close()

    def test_duplicate_disconnect_leaves_other_waiter_and_broadcasts_terminal(self):
        first = self.connect(self.request("shared-disconnect"))
        second = self.connect(self.request("shared-disconnect"))
        self.assertEqual(self.outbound.get(timeout=1)["payload"]["request_id"],
                         "shared-disconnect")
        deadline = time.monotonic() + 1
        while time.monotonic() < deadline:
            with self.server.lock:
                state = self.server.requests.get("shared-disconnect")
                if state and len(state["active_waiters"]) == 2:
                    break
            time.sleep(0.01)
        else:
            self.fail("duplicate waiters were not both registered")
        first.close()
        deadline = time.monotonic() + 1
        while time.monotonic() < deadline:
            with self.server.lock:
                if len(state["active_waiters"]) == 1:
                    break
            time.sleep(0.01)
        else:
            self.fail("disconnected waiter was not released")
        with self.assertRaises(queue.Empty):
            self.outbound.get(timeout=0.1)
        completion = host.ordinary_open_response("shared-disconnect", "applied")
        self.server.complete(completion)
        self.assertEqual(host.read_ordinary_open_message(second), completion)
        second.close()
        with self.assertRaises(queue.Empty):
            self.outbound.get(timeout=0.1)

    def test_conflicting_duplicate_is_rejected_without_second_event(self):
        first = self.connect(self.request())
        self.assertEqual(self.outbound.get(timeout=1)["payload"], self.request())
        conflicting = self.request()
        conflicting["url"] = "https://different.test/"
        second = self.connect(conflicting)
        with self.assertRaises((EOFError, ConnectionResetError, socket.timeout)):
            host.read_ordinary_open_message(second)
        completion = host.ordinary_open_response("request-one", "applied")
        self.server.complete(completion)
        self.assertEqual(host.read_ordinary_open_message(first), completion)
        first.close()
        second.close()

    def test_deadline_timeout_publishes_typed_cancel_and_never_extends(self):
        request = {**self.request("deadline"),
                   "deadline_ms": int(time.time() * 1000) + 120}
        client = self.connect(request)
        opened = self.outbound.get(timeout=1)
        self.assertEqual(opened["payload"]["deadline_ms"], request["deadline_ms"])
        cancel = self.outbound.get(timeout=1)
        self.assertEqual(cancel, {
            "version": 1,
            "event": "ordinary_open_cancel",
            "service": "ordinary_open",
            "payload": {
                "version": 1,
                "request_id": "deadline",
                "operation": "ordinary_open_cancel",
            },
        })
        with self.assertRaises((EOFError, ConnectionResetError, socket.timeout)):
            host.read_ordinary_open_message(client)
        client.close()

    def test_client_disconnect_publishes_typed_cancel(self):
        client = self.connect(self.request("disconnect"))
        self.assertEqual(self.outbound.get(timeout=1)["event"], "ordinary_open")
        client.close()
        cancel = self.outbound.get(timeout=1)
        self.assertEqual(cancel["event"], "ordinary_open_cancel")
        self.assertEqual(cancel["payload"]["request_id"], "disconnect")

    def test_internal_submit_waits_for_terminal_completion(self):
        result = queue.Queue()

        def submit():
            result.put(self.server.submit(
                "https://example.test/from-extension", request_id="internal-request"))

        finish = start_worker(self, submit)
        event = self.outbound.get(timeout=1)
        self.assertEqual(event["payload"]["request_id"], "internal-request")
        self.assertTrue(result.empty(), "accepted is not a terminal applied result")
        self.server.complete(host.ordinary_open_response("internal-request", "unknown"))
        finish()
        self.assertEqual(result.get_nowait(), "unknown")

    def test_real_peer_credentials_are_read_from_connected_socket(self):
        client = self.connect(self.request("peer-credentials"))
        event = self.outbound.get(timeout=1)
        self.assertEqual(event["payload"]["request_id"], "peer-credentials")
        self.server.complete(host.ordinary_open_response("peer-credentials", "not_applied"))
        self.assertEqual(host.read_ordinary_open_message(client)["completion"], "not_applied")
        client.close()

    def test_active_socket_is_never_unlinked(self):
        other = track_server(self, host.OrdinaryOpenServer(
            self.outbound, path=self.path, timeout=1,
        ))
        with self.assertRaisesRegex(ValueError, "already active"):
            other.start()
        self.assertTrue(self.path.exists())
        client = self.connect(self.request("still-active"))
        self.assertEqual(self.outbound.get(timeout=1)["payload"]["request_id"], "still-active")
        self.server.complete(host.ordinary_open_response("still-active", "applied"))
        self.assertEqual(host.read_ordinary_open_message(client)["completion"], "applied")
        client.close()

    def test_peer_uid_is_checked_before_request_delivery(self):
        with mock.patch.object(host.os, "getuid", return_value=os.getuid() + 1):
            other = track_server(self, host.OrdinaryOpenServer(
                self.outbound, path=self.runtime / "other.sock", uid=os.getuid() + 1,
            ))
            with self.assertRaises(ValueError):
                other.start()

    def test_main_profile_detection_walks_parent_chain(self):
        proc = self.runtime / "proc"
        for pid, parent, arguments in (
            (30, 20, [b"host.py"]),
            (20, 10, [b"chrome", b"--user-data-dir=/profiles/main"]),
            (10, 1, [b"init"]),
        ):
            directory = proc / str(pid)
            directory.mkdir(parents=True)
            (directory / "cmdline").write_bytes(b"\0".join(arguments) + b"\0")
            (directory / "stat").write_text(f"{pid} (process) S {parent} 0 0 0\n")
        self.assertEqual(host.native_host_profile(30, proc), pathlib.Path("/profiles/main"))
        self.assertTrue(host.is_main_profile_host("/profiles/main", 30, proc))
        self.assertFalse(host.is_main_profile_host("/profiles/other", 30, proc))

    def test_browser_boot_id_uses_browser_pid_starttime_and_profile(self):
        proc = self.runtime / "boot-proc"
        for pid, parent, arguments, starttime in (
            (30, 20, [b"host.py"], 300),
            (20, 10, [b"chrome", b"--user-data-dir=/profiles/main"], 200),
            (10, 1, [b"init"], 100),
        ):
            directory = proc / str(pid)
            directory.mkdir(parents=True)
            (directory / "cmdline").write_bytes(b"\0".join(arguments) + b"\0")
            fields = ["S", str(parent), *(["0"] * 17), str(starttime), "0"]
            (directory / "stat").write_text(f"{pid} (process) {' '.join(fields)}\n")
        first = host.native_host_browser(30, proc)
        second = host.native_host_browser(30, proc)
        self.assertEqual(first, second)
        self.assertEqual(first["pid"], 20)
        self.assertEqual(first["starttime"], "200")
        self.assertEqual(first["profile"], pathlib.Path("/profiles/main"))
        self.assertRegex(first["browser_boot_id"], r"^chrome-[0-9a-f]{64}$")
        restarted = host.native_host_browser(30, proc)
        self.assertEqual(restarted["browser_boot_id"], first["browser_boot_id"],
                         "native host restart in one browser boot must keep the same ID")
        stat_path = proc / "20/stat"
        fields = stat_path.read_text().split()
        fields[-2] = "201"
        stat_path.write_text(" ".join(fields) + "\n")
        self.assertNotEqual(host.native_host_browser(30, proc)["browser_boot_id"],
                            first["browser_boot_id"])

    def test_browser_identity_accepts_chrome_packed_cmdline_and_rejects_child_type(self):
        proc = self.runtime / "packed-proc"
        for pid, parent, command, starttime in (
            (30, 20, b"host.py\0", 300),
            (20, 10, b"native-host-launcher\0", 250),
            (10, 1, b"/opt/google/chrome/chrome --user-data-dir=/profiles/main "
             b"--remote-debugging-port=9222\0", 200),
        ):
            directory = proc / str(pid)
            directory.mkdir(parents=True)
            (directory / "cmdline").write_bytes(command)
            fields = ["S", str(parent), *(["0"] * 17), str(starttime), "0"]
            (directory / "stat").write_text(f"{pid} (process) {' '.join(fields)}\n")

        browser = host.native_host_browser(30, proc)

        self.assertEqual(browser["pid"], 10)
        self.assertEqual(browser["profile"], pathlib.Path("/profiles/main"))
        packed_child = [b"/opt/google/chrome/chrome --type=renderer "
                        b"--user-data-dir=/profiles/main", b""]
        self.assertFalse(host.browser_process_arguments(packed_child))
        with self.assertRaisesRegex(ValueError, "conflicting"):
            host.command_profile([
                b"chrome --user-data-dir=/profiles/a --user-data-dir=/profiles/b", b"",
            ])

    def test_launch_lease_claim_is_secure_exact_and_expiring(self):
        profile = self.runtime / "profile"
        profile.mkdir()
        root = self.runtime / "leases"
        root.mkdir(mode=0o700)
        now_ms = int(time.time() * 1000)

        def lease(request_id, deadline_ms=None):
            url = "https://example.test/cold"
            return {
                "version": 1,
                "request_id": request_id,
                "url": url,
                "url_hash": host.hashlib.sha256(url.encode()).hexdigest(),
                "deadline_ms": deadline_ms or now_ms + 30_000,
                "profile_hash": host._lease_profile_hash(profile),
                "boot_target": "next",
            }

        request_id = "a" * 32
        path = root / f"{request_id}.json"
        path.write_text(json.dumps(lease(request_id)))
        path.chmod(0o600)
        claimed = host.claim_ordinary_launch_leases(
            profile, root=root, now_ms=now_ms)
        self.assertEqual([item["lease"] for item in claimed], [lease(request_id)])
        self.assertFalse(path.exists())
        self.assertTrue(claimed[0]["claim_path"].exists())
        claimed[0]["claim_path"].unlink()

        expired_id = "b" * 32
        expired = root / f"{expired_id}.json"
        expired.write_text(json.dumps(lease(expired_id, now_ms - 1)))
        expired.chmod(0o600)
        self.assertEqual(host.claim_ordinary_launch_leases(
            profile, root=root, now_ms=now_ms), [])
        self.assertFalse(expired.exists())

        target = self.runtime / "target"
        target.write_text("keep")
        symlink = root / f"{'c' * 32}.json"
        symlink.symlink_to(target)
        self.assertEqual(host.claim_ordinary_launch_leases(
            profile, root=root, now_ms=now_ms), [])
        self.assertEqual(target.read_text(), "keep")

        unsafe = root / f"{'d' * 32}.json"
        unsafe.write_text(json.dumps(lease("d" * 32)))
        unsafe.chmod(0o644)
        self.assertEqual(host.claim_ordinary_launch_leases(
            profile, root=root, now_ms=now_ms), [])
        self.assertFalse(unsafe.exists())

        wrong_uid = root / f"{'e' * 32}.json"
        wrong_uid.write_text(json.dumps(lease("e" * 32)))
        wrong_uid.chmod(0o600)
        with mock.patch.object(host.os, "getuid", return_value=os.getuid() + 1):
            with self.assertRaises(ValueError):
                host.claim_ordinary_launch_leases(profile, root=root)
        self.assertTrue(wrong_uid.exists(), "UID mismatch must not consume another user's lease")

    def test_client_failure_preserves_claim_for_new_host_bootstrap(self):
        profile = self.runtime / "client-failure-profile"
        profile.mkdir()
        request_id = "9" * 32
        deadline_ms = int(time.time() * 1000) + 30_000
        url = "https://example.test/recover-client-failure"
        root = self.runtime / "client-failure-leases"
        root.mkdir(mode=0o700)
        lease = {
            "version": 1,
            "request_id": request_id,
            "url": url,
            "url_hash": host.hashlib.sha256(url.encode()).hexdigest(),
            "deadline_ms": deadline_ms,
            "profile_hash": host._lease_profile_hash(profile),
            "boot_target": "next",
        }
        lease_path = root / f"{request_id}.json"
        lease_path.write_text(json.dumps(lease))
        lease_path.chmod(0o600)
        claimed = host.claim_ordinary_launch_leases(profile, root=root)
        claim = claimed[0]["claim_path"]
        self.assertFalse(lease_path.exists())
        self.assertTrue(claim.exists())

        client_path = ROOT / "scripts/ordinary-open-client.py"
        spec = importlib.util.spec_from_file_location("ordinary_open_client", client_path)
        client_module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(client_module)
        client_module.remove_launch_lease(lease_path)
        self.assertTrue(claim.exists(),
                        "client EOF/timeout cleanup must never delete a host-owned claim")

        recovered = host.claim_ordinary_launch_leases(profile, root=root)
        self.assertEqual([entry["lease"] for entry in recovered], [lease])
        request = host.ordinary_open_request(
            url, request_id=request_id, deadline_ms=deadline_ms)
        outbound = queue.Queue()
        reopened = track_server(self, host.OrdinaryOpenServer(
            outbound, path=self.runtime / "recover.sock", timeout=1,
            bootstrap_requests=[request], bootstrap_claims={request_id: claim},
        ))
        reopened.start()
        try:
            with self.assertRaises(queue.Empty):
                outbound.get(timeout=0.1)
            reopened.complete(host.ordinary_open_response(request_id, "applied"))
            self.assertFalse(claim.exists(),
                             "the recovering host owns terminal claim removal")
        finally:
            reopened.close()

    def test_server_close_preserves_nonterminal_claim_for_next_host(self):
        profile = self.runtime / "claim-profile"
        profile.mkdir()
        request_id = "f" * 32
        deadline_ms = int(time.time() * 1000) + 30_000
        lease = {
            "version": 1,
            "request_id": request_id,
            "url": "https://example.test/recover-claim",
            "url_hash": host.hashlib.sha256(
                b"https://example.test/recover-claim").hexdigest(),
            "deadline_ms": deadline_ms,
            "profile_hash": host._lease_profile_hash(profile),
            "boot_target": "next",
        }
        root = self.runtime / "claim-leases"
        root.mkdir(mode=0o700)
        lease_path = root / f"{request_id}.json"
        lease_path.write_text(json.dumps(lease))
        lease_path.chmod(0o600)
        claimed = host.claim_ordinary_launch_leases(profile, root=root)
        request = host.ordinary_open_request(
            lease["url"], request_id=request_id, deadline_ms=deadline_ms)
        claim = claimed[0]["claim_path"]
        server = track_server(self, host.OrdinaryOpenServer(
            queue.Queue(), path=self.runtime / "claimed.sock", timeout=1,
            bootstrap_requests=[request], bootstrap_claims={request_id: claim},
        ))
        server.start()
        server.close()
        self.assertTrue(claim.exists(), "nonterminal close must preserve the durable claim")
        recovered = host.claim_ordinary_launch_leases(profile, root=root)
        self.assertEqual([entry["lease"] for entry in recovered], [lease])
        outbound = queue.Queue()
        reopened = track_server(self, host.OrdinaryOpenServer(
            outbound, path=self.runtime / "reopened.sock", timeout=1,
            bootstrap_requests=[request], bootstrap_claims={request_id: claim},
        ))
        reopened.start()
        try:
            with self.assertRaises(queue.Empty):
                outbound.get(timeout=0.1)
            reopened.complete(host.ordinary_open_response(request_id, "applied"))
            self.assertFalse(claim.exists(), "terminal completion must consume the claim")
        finally:
            reopened.close()


class FakeWebSocket:
    def __init__(self, responses):
        self.responses = list(responses)
        self.sent = []

    def __enter__(self):
        return self

    def __exit__(self, *_args):
        return False

    def send(self, message):
        self.sent.append(json.loads(message))

    def recv(self, timeout=None):
        if not self.responses:
            raise TimeoutError("no response")
        response = self.responses.pop(0)
        if isinstance(response, BaseException):
            raise response
        return json.dumps(response)


class OrdinaryFileNavigationTest(unittest.TestCase):
    nonce = "a" * 32
    url = "file:///home/amos/file%20with%20space.txt#section"

    def target(self, *, target_id="target-one", nonce=None, url=None, title=None):
        nonce = nonce or self.nonce
        return {
            "id": target_id,
            "type": "page",
            "url": url or host.ordinary_staging_url(nonce),
            "title": title or f"__ABUSH_ORDINARY__:{nonce}",
            "webSocketDebuggerUrl": f"ws://127.0.0.1:9222/devtools/page/{target_id}",
        }

    @staticmethod
    def opener_for(*target_lists):
        responses = iter(target_lists)

        def open_targets(request_url, timeout):
            if request_url != "http://127.0.0.1:9222/json" or timeout != 1:
                raise AssertionError((request_url, timeout))
            return io.BytesIO(json.dumps(next(responses)).encode())

        return open_targets

    def payload(self, url=None):
        return {"nonce": self.nonce, "xid": 42, "url": url or self.url}

    def test_unique_nonce_title_and_url_target_navigates_exact_file_uri(self):
        websocket = FakeWebSocket([
            {"method": "Page.frameNavigated"},
            {"id": 1, "result": {"frameId": "frame-one"}},
        ])
        staging = self.target()
        navigated = self.target(url=self.url, title="file with space.txt")
        verifier = mock.Mock(return_value=True)
        connect = mock.Mock(return_value=websocket)

        result = host.navigate_ordinary_file(
            self.payload(), verifier, opener=self.opener_for([staging], [navigated]),
            websocket_connect=connect, verify_attempts=1,
        )

        self.assertEqual(result, {**self.payload(), "completion": "applied"})
        verifier.assert_called_once_with({"nonce": self.nonce, "xid": 42})
        connect.assert_called_once_with(
            staging["webSocketDebuggerUrl"], open_timeout=1, close_timeout=1)
        self.assertEqual(websocket.sent, [{
            "id": 1,
            "method": "Page.navigate",
            "params": {"url": self.url},
        }])

    def test_ambiguous_staging_target_is_not_applied_without_websocket(self):
        connect = mock.Mock()
        result = host.navigate_ordinary_file(
            self.payload(), lambda _identity: True,
            opener=self.opener_for([self.target(), self.target(target_id="target-two")]),
            websocket_connect=connect,
        )
        self.assertEqual(result["completion"], "not_applied")
        connect.assert_not_called()

    def test_nonce_title_and_extension_url_must_all_correlate(self):
        wrong_nonce = "b" * 32
        candidates = [
            self.target(nonce=wrong_nonce),
            self.target(title="wrong title"),
            self.target(url=host.ordinary_staging_url(wrong_nonce)),
        ]
        connect = mock.Mock()
        result = host.navigate_ordinary_file(
            self.payload(), lambda _identity: True,
            opener=self.opener_for(candidates), websocket_connect=connect,
        )
        self.assertEqual(result["completion"], "not_applied")
        connect.assert_not_called()

    def test_target_url_must_be_strict_local_file_uri(self):
        for url in (
            "https://example.test/",
            "file://server/share",
            "file:///home/amos/file.txt?query=1",
            "FILE:///home/amos/file.txt",
        ):
            with self.subTest(url=url):
                opener = mock.Mock()
                result = host.navigate_ordinary_file(
                    self.payload(url), lambda _identity: True, opener=opener)
                self.assertEqual(result["completion"], "not_applied")
                opener.assert_not_called()

    def test_strict_file_url_accepts_file_fragments_but_not_remote_authorities(self):
        self.assertTrue(host._strict_file_url(self.url))
        self.assertFalse(host._strict_file_url("file://localhost/home/amos/file.txt"))

    def test_debug_port_can_be_injected(self):
        target = self.target()
        target["webSocketDebuggerUrl"] = "ws://127.0.0.1:9333/devtools/page/target-one"
        websocket = FakeWebSocket([{"id": 1, "result": {"frameId": "frame"}}])

        def opener(request_url, timeout):
            self.assertEqual(request_url, "http://127.0.0.1:9333/json")
            targets = [target] if not websocket.sent else [self.target(url=self.url)]
            targets[0]["webSocketDebuggerUrl"] = target["webSocketDebuggerUrl"]
            return io.BytesIO(json.dumps(targets).encode())

        result = host.navigate_ordinary_file(
            self.payload(), lambda _identity: True, debug_port="9333", opener=opener,
            websocket_connect=lambda *_args, **_kwargs: websocket, verify_attempts=1,
        )
        self.assertEqual(result["completion"], "applied")

    def test_failure_during_page_navigate_send_is_unknown(self):
        websocket = FakeWebSocket([])
        websocket.send = mock.Mock(side_effect=OSError("send result unknown"))
        result = host.navigate_ordinary_file(
            self.payload(), lambda _identity: True,
            opener=self.opener_for([self.target()]),
            websocket_connect=lambda *_args, **_kwargs: websocket,
        )
        self.assertEqual(result["completion"], "unknown")

    def test_failure_after_page_navigate_send_is_unknown(self):
        websocket = FakeWebSocket([TimeoutError("response lost")])
        result = host.navigate_ordinary_file(
            self.payload(), lambda _identity: True,
            opener=self.opener_for([self.target()]),
            websocket_connect=lambda *_args, **_kwargs: websocket,
        )
        self.assertEqual(result["completion"], "unknown")
        self.assertEqual(websocket.sent[0]["params"]["url"], self.url)


class LauncherTest(unittest.TestCase):
    def setUp(self):
        self.base = temporary_directory(self)
        self.home = self.base / "home"
        self.bin = self.base / "bin"
        self.proc = self.base / "proc"
        self.home.mkdir()
        self.bin.mkdir()
        self.proc.mkdir()
        self.log = self.base / "log"
        self.chrome_ready = self.base / "chrome-ready"
        self.fake_chrome = self.bin / "chrome"
        self.fake_chrome.write_text(
            "#!/usr/bin/env bash\nprintf '%s\\0' \"$@\" > \"$ABUSH_TEST_CHROME_LOG\"\n"
            "touch \"$ABUSH_TEST_CHROME_READY\"\n"
        )
        self.fake_chrome.chmod(0o755)
        self.fake_client = self.base / "root/scripts/ordinary-open-client.py"
        self.fake_client.parent.mkdir(parents=True)
        self.fake_scanner = self.base / "root/scripts/chrome-profile-running.py"
        self.fake_scanner.write_text(
            (ROOT / "scripts/chrome-profile-running.py").read_text())
        self.fake_scanner.chmod(0o755)
        self.fake_client.write_text(
            "import json,os,sys,pathlib\n"
            "if sys.argv[1:] == ['--focus-desktop']:\n"
            " pathlib.Path(os.environ['ABUSH_TEST_FOCUS_LOG']).write_text('focused')\n"
            " raise SystemExit(0)\n"
            "pathlib.Path(os.environ['ABUSH_TEST_CLIENT_LOG']).write_text(sys.argv[1])\n"
            "metadata=os.environ.get('ABUSH_ORDINARY_OPEN_LEASE_METADATA')\n"
            "request_id=os.environ.get('ABUSH_ORDINARY_OPEN_REQUEST_ID','test')\n"
            "if metadata:\n"
            " pathlib.Path(metadata).write_text(json.dumps({\n"
            "  'request_id':request_id,'deadline_ms':1,\n"
            "  'lease_path':str(pathlib.Path(os.environ['XDG_RUNTIME_DIR']) /\n"
            "   'abush/ordinary-launch' / f'{request_id}.json')}))\n"
        )
        self.update_log = self.base / "update-log"
        self.fake_updater = self.base / "root/scripts/update-external-links-profile"
        self.fake_updater.write_text(
            "#!/usr/bin/env bash\n"
            "[[ ! -e $ABUSH_TEST_CHROME_READY ]] || exit 9\n"
            "printf '%s' \"$1\" > \"$ABUSH_TEST_UPDATE_LOG\"\n"
        )
        self.fake_updater.chmod(0o755)

    def environment(self):
        environment = {
            key: value for key, value in os.environ.items()
            if not key.startswith(("ABUSH_ORDINARY_OPEN_", "ABUSH_ORDINARY_LAUNCH_"))
        }
        return {
            **environment,
            "HOME": str(self.home),
            "XDG_RUNTIME_DIR": str(self.base / "runtime"),
            "ABUSH_CHROME_PROFILE": str(self.base / "profile"),
            "ABUSH_CHROME_BIN": str(self.fake_chrome),
            "ABUSH_PROC_ROOT": str(self.proc),
            "ABUSH_SERVERCONFIG_ROOT": str(self.base / "root"),
            "ABUSH_TEST_CHROME_LOG": str(self.log),
            "ABUSH_TEST_CHROME_READY": str(self.chrome_ready),
            "ABUSH_TEST_CLIENT_LOG": str(self.base / "client"),
            "ABUSH_TEST_FOCUS_LOG": str(self.base / "focus"),
            "ABUSH_TEST_UPDATE_LOG": str(self.update_log),
        }

    def no_argument_environment(self):
        environment = self.environment()
        environment["ABUSH_CHROMIUM_LAUNCHER"] = str(ROOT / "scripts/chromium")
        environment["PATH"] = f"{self.bin}:{environment['PATH']}"
        self.remote_log = self.base / "remote-log"
        environment["ABUSH_TEST_REMOTE_LOG"] = str(self.remote_log)
        remote = self.bin / "chromium-remote"
        remote.write_text(
            "#!/usr/bin/env bash\n"
            "printf '%s' ACK > \"$ABUSH_TEST_REMOTE_LOG\"\n"
        )
        remote.chmod(0o755)
        return environment

    def test_windowless_running_profile_with_pending_upgrade_reaches_native_chrome(self):
        environment = self.no_argument_environment()
        profile = self.base / "profile"
        process = self.proc / "42"
        process.mkdir()
        (process / "cmdline").write_bytes(
            b"/opt/google/chrome/chrome --user-data-dir=" + os.fsencode(profile) +
            b" --remote-debugging-port=9222\0"
        )
        extension_id = ExternalLinksProfileUpdateTest.extension_id
        preferences = profile / "Default/Preferences"
        old_extension = profile / "Default/Extensions" / extension_id / "1.0_0"
        old_extension.mkdir(parents=True)
        marker = old_extension / "marker"
        marker.write_bytes(b"old extension remains installed")
        preferences.write_text(json.dumps({
            "extensions": {"settings": {extension_id: {"manifest": {"version": "1.0"}}}},
        }))
        original = preferences.read_bytes()
        crx = self.base / "extension.crx"
        crx.write_bytes(b"test-crx")
        declaration = self.base / "external-extension.json"
        declaration.write_text(json.dumps({"external_crx": str(crx), "external_version": "2.0"}))
        environment["ABUSH_EXTERNAL_LINKS_DECLARATION"] = str(declaration)
        self.fake_updater.write_text((ROOT / "scripts/update-external-links-profile").read_text())

        result = subprocess.run([ROOT / "scripts/luakit"], env=environment,
                                capture_output=True, text=True, timeout=3)

        self.assertEqual(result.returncode, 0, result.stderr)
        arguments = self.log.read_bytes().split(b"\0")
        self.assertIn(b"--user-data-dir=" + os.fsencode(profile), arguments)
        self.assertFalse(self.remote_log.exists(), "a singleton ACK is not a visible window")
        self.assertFalse((self.base / "client").exists())
        self.assertEqual((self.base / "focus").read_text(), "focused")
        self.assertEqual(preferences.read_bytes(), original)
        self.assertEqual(marker.read_bytes(), b"old extension remains installed")
        self.assertFalse((profile / "external-links-backups").exists())

    def test_cold_no_argument_launch_updates_before_native_chrome(self):
        environment = self.no_argument_environment()
        result = subprocess.run([ROOT / "scripts/luakit"], env=environment,
                                capture_output=True, text=True, timeout=3)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.update_log.read_text(), str(self.base / "profile"))
        self.assertTrue(self.log.is_file())
        self.assertFalse(self.remote_log.exists())
        self.assertFalse((self.base / "client").exists())
        self.assertEqual((self.base / "focus").read_text(), "focused")

    def test_cold_no_argument_update_failure_stays_visible_without_launch(self):
        environment = self.no_argument_environment()
        self.fake_updater.write_text(
            "#!/usr/bin/env bash\nprintf '%s\\n' 'profile update failed' >&2\nexit 7\n")
        result = subprocess.run([ROOT / "scripts/luakit"], env=environment,
                                capture_output=True, text=True, timeout=3)
        self.assertEqual(result.returncode, 7, result.stderr)
        self.assertIn("profile update failed", result.stderr)
        self.assertFalse(self.log.exists())
        self.assertFalse(self.remote_log.exists())

    def test_no_argument_profile_scan_failure_blocks_launch_and_mutation(self):
        environment = self.no_argument_environment()
        environment["ABUSH_PROC_ROOT"] = str(self.base / "missing-proc")
        result = subprocess.run([ROOT / "scripts/luakit"], env=environment,
                                capture_output=True, text=True, timeout=3)
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn("unable to inspect Chrome profile processes", result.stderr)
        self.assertFalse(self.update_log.exists())
        self.assertFalse(self.log.exists())
        self.assertFalse(self.remote_log.exists())

    def test_chrome_start_argv_never_contains_url(self):
        url = "https://example.test/secret"
        result = subprocess.run([ROOT / "scripts/chromium", url], env=self.environment(),
                                capture_output=True, text=True, timeout=2)
        self.assertEqual(result.returncode, 0, result.stderr)
        deadline = time.monotonic() + 1
        while time.monotonic() < deadline and not self.log.exists():
            time.sleep(0.01)
        arguments = self.log.read_bytes().split(b"\0")
        self.assertNotIn(url.encode(), arguments)
        self.assertIn(b"--remote-debugging-port=9222", arguments)
        self.assertEqual(self.update_log.read_text(), str(self.base / "profile"))
        self.assertEqual((self.base / "client").read_text(), url)

    def test_cold_wrapper_writes_secure_lease_before_chrome_without_url_argv(self):
        url = "https://example.test/private-cold"
        runtime = self.base / "runtime"
        client = self.fake_client
        original_write_lease = (ROOT / "scripts/ordinary-open-client.py").read_text()
        lease_return = "    return final\n\n\ndef remove_launch_lease"
        self.assertIn(lease_return, original_write_lease)
        client.write_text(original_write_lease.replace(
            lease_return,
            "    with open(os.environ['ABUSH_TEST_LEASE_READY'], 'w') as ready:\n"
            "        ready.write('1')\n"
            "    return final\n\n\ndef remove_launch_lease",
        ))
        client.chmod(0o755)
        environment = self.environment()
        environment["ABUSH_ORDINARY_OPEN_TIMEOUT"] = "5"
        lease_ready_path = self.base / "lease-ready"
        wait_for_lease = readiness_barrier(self, lease_ready_path)
        environment["ABUSH_TEST_LEASE_READY"] = str(lease_ready_path)
        socket_path = self.base / "s"
        environment["ABUSH_ORDINARY_OPEN_SOCKET"] = str(socket_path)
        outbound = queue.Queue()
        server = track_server(self, host.OrdinaryOpenServer(
            outbound, path=socket_path, timeout=1,
        ))

        def delayed_server():
            wait_for_lease()
            claimed = list((runtime / "abush/ordinary-launch").glob("*.json"))
            self.assertTrue(claimed, "cold lease was not written before Chrome start")
            lease = json.loads(claimed[0].read_text())
            self.assertEqual(lease["url"], url)
            self.assertEqual(claimed[0].stat().st_mode & 0o777, 0o600)
            self.assertEqual(claimed[0].parent.stat().st_mode & 0o777, 0o700)
            server.start()
            opened = outbound.get(timeout=1)
            self.assertEqual(opened["payload"]["request_id"], lease["request_id"])
            server.complete(host.ordinary_open_response(lease["request_id"], "applied"))

        finish = start_worker(self, delayed_server)
        result = subprocess.run([ROOT / "scripts/chromium", "--current-group", url], env=environment,
                                capture_output=True, text=True, timeout=8)
        finish()
        self.assertEqual(result.returncode, 0, result.stderr)
        arguments = self.log.read_bytes().split(b"\0")
        self.assertNotIn(url.encode(), arguments)
        self.assertEqual(list((runtime / "abush/ordinary-launch").glob("*")), [],
                         "client completion must remove every launch lease artifact")

    def test_running_chrome_skips_start_and_still_submits_socket_client(self):
        process = self.proc / "42"
        process.mkdir()
        profile = self.base / "profile"
        (process / "cmdline").write_bytes(
            b"chrome\0--user-data-dir=" + os.fsencode(profile) + b"\0"
        )
        url = "https://example.test/running"
        result = subprocess.run([ROOT / "scripts/chromium", url], env=self.environment(),
                                capture_output=True, text=True, timeout=2)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.log.exists())
        self.assertFalse(self.update_log.exists())
        self.assertEqual((self.base / "client").read_text(), url)

    def test_packed_running_chrome_skips_start_and_profile_updater_mutation(self):
        process = self.proc / "43"
        process.mkdir()
        profile = self.base / "profile"
        (process / "cmdline").write_bytes(
            b"/opt/google/chrome/chrome --user-data-dir=" + os.fsencode(profile) +
            b" --remote-debugging-port=9222\0"
        )
        url = "https://example.test/packed-running"

        result = subprocess.run([ROOT / "scripts/chromium", url], env=self.environment(),
                                capture_output=True, text=True, timeout=2)

        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertFalse(self.log.exists())
        self.assertFalse(self.update_log.exists())
        self.assertEqual((self.base / "client").read_text(), url)

    def test_updater_failure_blocks_chrome_and_socket_submission(self):
        self.fake_updater.write_text("#!/usr/bin/env bash\nexit 7\n")
        result = subprocess.run(
            [ROOT / "scripts/chromium", "https://example.test/update-failed"],
            env=self.environment(), capture_output=True, text=True, timeout=2,
        )
        self.assertEqual(result.returncode, 7, result.stderr)
        self.assertFalse(self.log.exists())
        self.assertFalse((self.base / "client").exists())

    def test_missing_socket_client_failure_is_nonzero_without_fallback(self):
        missing_root = self.base / "missing-root"
        missing_root.mkdir()
        environment = self.environment()
        environment["ABUSH_SERVERCONFIG_ROOT"] = str(missing_root)
        result = subprocess.run(
            [ROOT / "scripts/chromium", "https://example.test/no-socket"],
            env=environment, capture_output=True, text=True, timeout=2)
        self.assertNotEqual(result.returncode, 0)
        self.assertNotIn("chromium-remote", result.stderr)

    def test_unsupported_scheme_is_rejected_before_start_or_socket_submission(self):
        result = subprocess.run(
            [ROOT / "scripts/chromium", "chrome-extension://id/page.html"],
            env=self.environment(), capture_output=True, text=True, timeout=2,
        )
        self.assertEqual(result.returncode, 2)
        self.assertIn("unsupported URL scheme", result.stderr)
        self.assertFalse(self.log.exists())
        self.assertFalse((self.base / "client").exists())

    def test_flagged_or_app_launches_are_rejected_without_singleton_forwarding(self):
        remote_log = self.base / "remote"
        remote = self.bin / "chromium-remote"
        remote.write_text(
            "#!/usr/bin/env bash\nprintf '%s\\0' \"$@\" > \"$ABUSH_TEST_REMOTE_LOG\"\n"
        )
        remote.chmod(0o755)
        environment = self.environment()
        environment["PATH"] = f"{self.bin}:{environment['PATH']}"
        environment["ABUSH_TEST_REMOTE_LOG"] = str(remote_log)
        for arguments in (
            ["--current-group", "--app=chrome-extension://id/bookmarks.html"],
            ["--class=jupyterlab", "https://example.test/app"],
        ):
            with self.subTest(arguments=arguments):
                result = subprocess.run(
                    [ROOT / "scripts/chromium", *arguments], env=environment,
                    capture_output=True, text=True, timeout=2,
                )
                self.assertEqual(result.returncode, 2)
                self.assertIn("dedicated profile launcher", result.stderr)
                self.assertFalse((self.base / "client").exists())
                self.assertFalse(remote_log.exists())
                self.assertFalse(self.log.exists())

    def test_real_client_waits_for_delayed_server_and_reports_terminal_states(self):
        url = "https://example.test/delayed-server"
        for completion, expected in (("applied", 0), ("unknown", 1)):
            with self.subTest(completion=completion):
                socket_path = self.base / "s"
                environment = self.environment()
                environment["ABUSH_SERVERCONFIG_ROOT"] = str(ROOT)
                environment["ABUSH_ORDINARY_OPEN_SOCKET"] = str(socket_path)
                environment["ABUSH_ORDINARY_OPEN_TIMEOUT"] = "2"
                outbound = queue.Queue()
                server = track_server(self, host.OrdinaryOpenServer(
                    outbound, path=socket_path, timeout=2,
                ))
                chrome_barrier = self.base / "chrome-barrier"
                wait_for_chrome = readiness_barrier(self, chrome_barrier)
                self.fake_chrome.write_text(
                    "#!/usr/bin/env bash\nprintf '%s\\0' \"$@\" > \"$ABUSH_TEST_CHROME_LOG\"\n"
                    "touch \"$ABUSH_TEST_CHROME_READY\"\n"
                    "printf 1 > \"$ABUSH_TEST_CHROME_BARRIER\"\n"
                )
                environment["ABUSH_TEST_CHROME_BARRIER"] = str(chrome_barrier)

                def delayed_server():
                    wait_for_chrome()
                    server.start()
                    event = outbound.get(timeout=1)
                    server.complete(host.ordinary_open_response(
                        event["payload"]["request_id"], completion))

                finish = start_worker(self, delayed_server)
                result = subprocess.run(
                    [ROOT / "scripts/chromium", "--current-group", url], env=environment,
                    capture_output=True, text=True, timeout=3,
                )
                finish()
                server.close()
                chrome_barrier.unlink()
                self.assertEqual(result.returncode, expected, result.stderr)
                arguments = self.log.read_bytes().split(b"\0")
                self.assertNotIn(url.encode(), arguments)
                self.log.unlink()
                self.chrome_ready.unlink(missing_ok=True)

    def test_luakit_zero_argument_launch_and_file_uri_encoding(self):
        env = self.environment()
        capture = self.base / "capture"
        count = self.base / "count"
        launcher = self.bin / "capture"
        launcher.write_text(
            "#!/usr/bin/env bash\n"
            "printf '%s' \"$#\" > \"$ABUSH_TEST_COUNT\"\n"
            "if [[ $# -eq 1 ]]; then printf '%s' \"$1\" > \"$ABUSH_TEST_CAPTURE\"; fi\n"
        )
        launcher.chmod(0o755)
        env.update({"ABUSH_CHROMIUM_LAUNCHER": str(launcher),
                    "ABUSH_TEST_CAPTURE": str(capture),
                    "ABUSH_TEST_COUNT": str(count)})

        result = subprocess.run([ROOT / "scripts/luakit"], env=env,
                                capture_output=True, text=True, timeout=2)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(count.read_text(), "0")
        self.assertFalse(capture.exists())

        result = subprocess.run([ROOT / "scripts/luakit", "one", "two"], env=env,
                                capture_output=True, text=True, timeout=2)
        self.assertEqual(result.returncode, 2)
        self.assertIn("usage: luakit [URL_OR_PATH]", result.stderr)

        target = self.base / "file with space#hash.txt"
        target.write_text("x")
        result = subprocess.run([ROOT / "scripts/luakit", str(target)], env=env,
                                capture_output=True, text=True)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(count.read_text(), "1")
        self.assertEqual(capture.read_text(), target.resolve().as_uri())

    def test_chromium_converts_existing_local_path_to_file_uri_and_rejects_missing_path(self):
        process = self.proc / "44"
        process.mkdir()
        profile = self.base / "profile"
        (process / "cmdline").write_bytes(
            b"chrome\0--user-data-dir=" + os.fsencode(profile) + b"\0"
        )
        target = self.base / "local page#frag.html"
        target.write_text("<h1>ok</h1>")

        result = subprocess.run([ROOT / "scripts/chromium", str(target)], env=self.environment(),
                                capture_output=True, text=True, timeout=2)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual((self.base / "client").read_text(), target.resolve().as_uri())

        missing = subprocess.run(
            [ROOT / "scripts/chromium", str(self.base / "missing.html")],
            env=self.environment(), capture_output=True, text=True, timeout=2,
        )
        self.assertEqual(missing.returncode, 2)
        self.assertIn("unsupported URL scheme", missing.stderr)


class ExternalLinksProfileUpdateTest(unittest.TestCase):
    extension_id = "ahonjbfnmpjgjgaabbppofphidfomgcj"

    def setUp(self):
        self.base = temporary_directory(self)
        self.profile = self.base / "google-chrome-main"
        self.preferences = self.profile / "Default/Preferences"
        self.extension = self.profile / "Default/Extensions" / self.extension_id
        self.proc = self.base / "proc"
        self.bin = self.base / "bin"
        self.crx = self.base / "extension.crx"
        self.declaration = self.base / "external-extension.json"
        self.extension.mkdir(parents=True, mode=0o700)
        self.proc.mkdir()
        self.bin.mkdir()
        fake_ps = self.bin / "ps"
        fake_ps.write_text(
            "#!/usr/bin/env bash\n"
            f"printf '%s\\n' 'grep -- --user-data-dir={self.profile} /chrome'\n"
        )
        fake_ps.chmod(0o755)
        (self.extension / "old-version").mkdir()
        self.preferences.write_text(json.dumps({
            "extensions": {"settings": {self.extension_id: {
                "manifest": {"version": "1.0"},
                "path": f"{self.extension_id}/1.0_0",
            }}},
        }))
        self.crx.write_bytes(b"test-crx")
        self.declaration.write_text(json.dumps({
            "external_crx": str(self.crx),
            "external_version": "2.0",
        }))

    def environment(self):
        return {
            **os.environ,
            "ABUSH_PROC_ROOT": str(self.proc),
            "ABUSH_EXTERNAL_LINKS_DECLARATION": str(self.declaration),
            "PATH": f"{self.bin}:{os.environ['PATH']}",
        }

    def run_updater(self):
        return subprocess.run(
            [ROOT / "scripts/update-external-links-profile", str(self.profile)],
            env=self.environment(), capture_output=True, text=True, timeout=2,
        )

    def test_stopped_profile_is_backed_up_and_old_extension_is_removed(self):
        result = self.run_updater()
        self.assertEqual(result.returncode, 0, result.stderr)
        settings = json.loads(self.preferences.read_text())["extensions"]["settings"]
        self.assertNotIn(self.extension_id, settings)
        backup = self.profile / "external-links-backups/1.0"
        self.assertTrue((backup / "Preferences").is_file())
        self.assertTrue((backup / self.extension_id / "old-version").is_dir())
        self.assertFalse(self.extension.exists())

    def test_exact_running_chrome_process_blocks_profile_mutation(self):
        process = self.proc / "42"
        process.mkdir()
        (process / "cmdline").write_bytes(
            b"/opt/google/chrome/chrome\0--user-data-dir="
            + os.fsencode(self.profile) + b"\0"
        )
        original = self.preferences.read_bytes()
        result = self.run_updater()
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("exit Chrome and retry", result.stderr)
        self.assertEqual(self.preferences.read_bytes(), original)
        self.assertTrue(self.extension.exists())
        self.assertFalse((self.profile / "external-links-backups").exists())

    def test_packed_running_chrome_process_blocks_profile_mutation(self):
        process = self.proc / "43"
        process.mkdir()
        (process / "cmdline").write_bytes(
            b"/opt/google/chrome/chrome --user-data-dir=" + os.fsencode(self.profile) +
            b" --remote-debugging-port=9222\0"
        )
        original = self.preferences.read_bytes()

        result = self.run_updater()

        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("exit Chrome and retry", result.stderr)
        self.assertEqual(self.preferences.read_bytes(), original)
        self.assertTrue(self.extension.exists())
        self.assertFalse((self.profile / "external-links-backups").exists())


if __name__ == "__main__":
    unittest.main()
