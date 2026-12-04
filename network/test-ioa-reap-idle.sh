#!/usr/bin/env bash
# Offline regression test for network/ioa-reap-idle.
#
# Runs inside an unprivileged isolated network namespace with real kernel TCP sockets and real
# `ss -K`: verifies that only idle (Recv-Q=0, Send-Q=0, lastsnd/lastrcv >= threshold) external
# connections owned exclusively by the target process ("iOA") are closed — including sockets
# kept alive by frequent TCP keepalive probes — while active, one-way-recent, unread-data,
# loopback IPC (IPv4/IPv6/v4-mapped), and other processes ("SmartGateAgent", "iOALinux") stay
# untouched.

set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
SCRIPT="$ROOT/network/ioa-reap-idle"

unshare -Unr env \
    HOST_NETNS_LINK="$(readlink /proc/self/ns/net)" \
    HOST_NETNS_INODE="$(stat -Lc %i /proc/self/ns/net)" \
    SCRIPT="$SCRIPT" bash -s <<'INNER'
set -euo pipefail

current_link=$(readlink /proc/self/ns/net)
current_inode=$(stat -Lc %i /proc/self/ns/net)
if [ "$current_link" = "$HOST_NETNS_LINK" ] || [ "$current_inode" = "$HOST_NETNS_INODE" ]; then
    echo "REFUSE verified host network namespace" >&2
    exit 1
fi

ip link set lo up
ip addr add 198.18.170.2/30 dev lo
ip addr add fd00::2/128 dev lo

# Missing netns must exit cleanly; invalid threshold must fail closed.
IOA_REAP_NETNS="nonexistent-ioa-test-$$" IOA_REAP_LOG=0 "$SCRIPT"
if IOA_REAP_NETNS="" IOA_REAP_IDLE_SEC=0 IOA_REAP_LOG=0 "$SCRIPT" 2>/dev/null; then
    echo "FAIL invalid IOA_REAP_IDLE_SEC=0 was accepted" >&2
    exit 1
fi

python3 - "$SCRIPT" <<'PY'
import ctypes
import json
import os
import select
import signal
import socket
import subprocess
import sys
import time

script = sys.argv[1]
libc = ctypes.CDLL("libc.so.6")
PR_SET_NAME = 15


def set_comm(name: str) -> None:
    raw = name.encode("ascii")[:15] + b"\x00"
    if libc.prctl(PR_SET_NAME, ctypes.c_char_p(raw), 0, 0, 0) != 0:
        raise OSError("prctl(PR_SET_NAME) failed")


def spawn_server():
    r_ports, w_ports = os.pipe()
    pid = os.fork()
    if pid == 0:
        os.close(r_ports)
        set_comm("reap-peer")

        def make_listener(family, addr):
            s = socket.socket(family, socket.SOCK_STREAM)
            s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
            if family == socket.AF_INET6:
                s.setsockopt(socket.IPPROTO_IPV6, socket.IPV6_V6ONLY, 1)
            s.bind((addr, 0))
            s.listen(32)
            return s, s.getsockname()[1]

        srv_v4, p_v4 = make_listener(socket.AF_INET, "198.18.170.2")
        srv_v6, p_v6 = make_listener(socket.AF_INET6, "fd00::2")
        srv_lo4, p_lo4 = make_listener(socket.AF_INET, "127.0.0.1")
        srv_lo6, p_lo6 = make_listener(socket.AF_INET6, "::1")
        listeners = [srv_v4, srv_v6, srv_lo4, srv_lo6]
        accepted = []
        delayed = []  # (due_monotonic, sock, payload)

        ports = {"v4": p_v4, "v6": p_v6, "lo4": p_lo4, "lo6": p_lo6}
        os.write(w_ports, (json.dumps(ports) + "\n").encode())
        os.close(w_ports)

        while True:
            now = time.monotonic()
            still_delayed = []
            for due, sock, payload in delayed:
                if now >= due:
                    try:
                        sock.sendall(payload)
                    except OSError:
                        pass
                else:
                    still_delayed.append((due, sock, payload))
            delayed = still_delayed

            rlist, _, _ = select.select(listeners + accepted, [], [], 0.05)
            for sock in rlist:
                if sock in listeners:
                    conn, _ = sock.accept()
                    conn.setblocking(True)
                    accepted.append(conn)
                else:
                    try:
                        data = sock.recv(64)
                    except OSError:
                        data = b""
                    if not data:
                        accepted.remove(sock)
                        sock.close()
                        continue
                    if data == b"SILENT":
                        continue
                    if data == b"DELAY":
                        delayed.append((time.monotonic() + 1.4, sock, b"D"))
                        continue
                    if data == b"STUFF":
                        sock.sendall(b"OK" + b"X" * 32)
                        continue
                    sock.sendall(data)

    os.close(w_ports)
    buf = b""
    while not buf.endswith(b"\n"):
        chunk = os.read(r_ports, 256)
        assert chunk, "server exited before advertising ports"
        buf += chunk
    os.close(r_ports)
    return pid, json.loads(buf.decode())


def spawn_holder(comm_name, specs):
    r_ready, w_ready = os.pipe()
    r_cmd, w_cmd = os.pipe()
    r_res, w_res = os.pipe()
    pid = os.fork()
    if pid == 0:
        os.close(r_ready)
        os.close(w_cmd)
        os.close(r_res)
        set_comm(comm_name)
        conns = {}
        active_keys = []
        send_recent_keys = []
        recv_recent_keys = []

        for spec in specs:
            kind = spec["kind"]
            if kind == "v4":
                c = socket.create_connection(
                    (spec["host"], spec["port"]),
                    source_address=(spec["src"], 0),
                )
            elif kind == "v6":
                c = socket.socket(socket.AF_INET6, socket.SOCK_STREAM)
                c.bind((spec["src"], 0))
                c.connect((spec["host"], spec["port"]))
            elif kind == "v4mapped":
                c = socket.socket(socket.AF_INET6, socket.SOCK_STREAM)
                c.setsockopt(socket.IPPROTO_IPV6, socket.IPV6_V6ONLY, 0)
                c.bind((spec["src"], 0))
                c.connect((spec["host"], spec["port"]))
            else:
                raise ValueError(kind)

            if spec.get("keepalive"):
                c.setsockopt(socket.SOL_SOCKET, socket.SO_KEEPALIVE, 1)
                c.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPIDLE, 1)
                c.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPINTVL, 1)
                c.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPCNT, 5)

            mode = spec["mode"]
            if mode == "recvq":
                c.sendall(b"STUFF")
                assert c.recv(2) == b"OK"
            elif mode == "recv_recent":
                c.sendall(b"DELAY")
                recv_recent_keys.append(spec["name"])
            else:
                c.sendall(b"P")
                assert c.recv(1) == b"P"
                if mode == "active":
                    active_keys.append(spec["name"])
                elif mode == "send_recent":
                    send_recent_keys.append(spec["name"])
            conns[spec["name"]] = c

        os.write(w_ready, b"R")
        os.close(w_ready)

        started = time.monotonic()
        sent_late = False
        while True:
            watch = [r_cmd] + [conns[k] for k in recv_recent_keys]
            rlist, _, _ = select.select(watch, [], [], 0.25)
            for k in list(recv_recent_keys):
                if conns[k] in rlist:
                    assert conns[k].recv(1) == b"D"
                    recv_recent_keys.remove(k)
            if r_cmd in rlist:
                os.read(r_cmd, 1)
                break
            if not sent_late and time.monotonic() - started >= 1.4:
                for k in send_recent_keys:
                    conns[k].sendall(b"SILENT")
                sent_late = True
            for name in active_keys:
                conns[name].sendall(b"H")
                assert conns[name].recv(1) == b"H"

        results = {}
        for spec in specs:
            name = spec["name"]
            c = conns[name]
            c.settimeout(0.5)
            try:
                if spec["mode"] == "recvq":
                    rest = c.recv(32)
                    assert len(rest) == 32, len(rest)
                c.sendall(b"Z")
                got = c.recv(1)
                alive = got == b"Z"
            except OSError as exc:
                results[name] = f"closed:{exc.errno}"
                continue
            results[name] = "alive" if alive else "closed:eof"

        os.write(w_res, json.dumps(results).encode())
        os.close(w_res)
        os.close(r_cmd)
        os._exit(0)

    os.close(w_ready)
    os.close(r_cmd)
    os.close(w_res)
    assert os.read(r_ready, 1) == b"R"
    os.close(r_ready)
    return pid, w_cmd, r_res


srv_pid, ports = spawn_server()
p_v4, p_v6, p_lo4, p_lo6 = ports["v4"], ports["v6"], ports["lo4"], ports["lo6"]

ioa_specs = [
    {"name": "idle_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "idle"},
    {"name": "idle_keepalive_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "idle", "keepalive": True},
    {"name": "idle_v6", "kind": "v6", "src": "fd00::2", "host": "fd00::2", "port": p_v6, "mode": "idle"},
    {"name": "idle_v4mapped", "kind": "v4mapped", "src": "::ffff:198.18.170.2", "host": "::ffff:198.18.170.2", "port": p_v4, "mode": "idle"},
    {"name": "active_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "active"},
    {"name": "send_recent_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "send_recent"},
    {"name": "recv_recent_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "recv_recent"},
    {"name": "recvq_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "recvq"},
    {"name": "loopback_v4", "kind": "v4", "src": "127.0.0.1", "host": "127.0.0.1", "port": p_lo4, "mode": "idle"},
    {"name": "loopback_v6", "kind": "v6", "src": "::1", "host": "::1", "port": p_lo6, "mode": "idle"},
    {"name": "loopback_v4mapped", "kind": "v4mapped", "src": "::ffff:127.0.0.1", "host": "::ffff:127.0.0.1", "port": p_lo4, "mode": "idle"},
]
sga_specs = [
    {"name": "sga_idle_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "idle"},
]
gui_specs = [
    {"name": "gui_idle_v4", "kind": "v4", "src": "198.18.170.2", "host": "198.18.170.2", "port": p_v4, "mode": "idle"},
]

holders = [
    ("iOA", spawn_holder("iOA", ioa_specs)),
    ("SmartGateAgent", spawn_holder("SmartGateAgent", sga_specs)),
    ("iOALinux", spawn_holder("iOALinux", gui_specs)),
]

try:
    # Exceed the 2s idle threshold while keeping the 1.4s recent events under 2s (~1.0s old).
    time.sleep(2.4)

    env = os.environ.copy()
    env["IOA_REAP_NETNS"] = ""
    env["IOA_REAP_PROC"] = "iOA"
    env["IOA_REAP_IDLE_SEC"] = "2"
    env["IOA_REAP_LOG"] = "0"
    subprocess.check_call([script], env=env)

    all_results = {}
    for _, (pid, w_cmd, r_res) in holders:
        os.write(w_cmd, b"G")
        os.close(w_cmd)
        data = b""
        while True:
            chunk = os.read(r_res, 4096)
            if not chunk:
                break
            data += chunk
        os.close(r_res)
        _, status = os.waitpid(pid, 0)
        assert status == 0, f"holder exited with {status}"
        all_results.update(json.loads(data.decode()))
finally:
    os.kill(srv_pid, signal.SIGTERM)
    os.waitpid(srv_pid, 0)

expected_closed = {"idle_v4", "idle_keepalive_v4", "idle_v6", "idle_v4mapped"}
expected_alive = {
    "active_v4",
    "send_recent_v4",
    "recv_recent_v4",
    "recvq_v4",
    "loopback_v4",
    "loopback_v6",
    "loopback_v4mapped",
    "sga_idle_v4",
    "gui_idle_v4",
}

failures = []
for name in sorted(expected_closed):
    got = all_results.get(name)
    if got and got.startswith("closed:"):
        print(f"  OK   {name} was reaped ({got})")
    else:
        failures.append(f"{name}: expected closed, got {got}")

for name in sorted(expected_alive):
    got = all_results.get(name)
    if got == "alive":
        print(f"  OK   {name} stayed alive")
    else:
        failures.append(f"{name}: expected alive, got {got}")

if failures:
    for msg in failures:
        print(f"  FAIL {msg}", file=sys.stderr)
    sys.exit(1)

print(f"\n{len(expected_closed) + len(expected_alive)} passed, 0 failed")
PY
INNER
