#!/usr/bin/env bash
# Offline regression test for scripts/network-probe-uplink-ip (non-root, loopback TLS only).
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
PROBE="$ROOT/scripts/network-probe-uplink-ip"
WORK=$(mktemp -d)
PIDS=()

cleanup() {
    local pid
    for pid in "${PIDS[@]}"; do
        kill "$pid" 2>/dev/null || true
        wait "$pid" 2>/dev/null || true
    done
    rm -rf "$WORK"
}
trap cleanup EXIT INT TERM

fail() { echo "FAIL $*" >&2; exit 1; }
ok() { echo "OK   $*"; }

# Generate a temporary self-signed cert for 127.0.0.1 (SAN IP:127.0.0.1).
openssl req -x509 -newkey rsa:2048 -nodes \
    -keyout "$WORK/key.pem" -out "$WORK/cert.pem" \
    -days 1 -subj "/CN=127.0.0.1" \
    -addext "subjectAltName=IP:127.0.0.1" >/dev/null 2>&1

# Start a local HTTPS fixture serving trace, json, plain, private, invalid, and slow routes.
cat >"$WORK/server.py" <<'PY'
import http.server
import ssl
import sys
import time

cert, key, port_file = sys.argv[1], sys.argv[2], sys.argv[3]

class Handler(http.server.BaseHTTPRequestHandler):
    def log_message(self, fmt, *args):
        return

    def do_GET(self):
        if self.path == "/trace":
            body = b"fl=1\nh=127.0.0.1\nip=202.77.118.4\nloc=ID\n"
            code = 200
        elif self.path == "/json":
            body = b'{"ip":"101.42.3.56"}'
            code = 200
        elif self.path == "/plain":
            body = b"113.108.81.189\n"
            code = 200
        elif self.path == "/oray":
            body = b"<html><head><title>Current IP Check</title></head><body>Current IP Address: 101.42.3.56</body></html>"
            code = 200
        elif self.path == "/chunked":
            self.send_response(200)
            self.send_header("Transfer-Encoding", "chunked")
            self.end_headers()
            payload = b"113.108.81.190\n"
            self.wfile.write(f"{len(payload):x}\r\n".encode("ascii") + payload + b"\r\n0\r\n\r\n")
            return
        elif self.path == "/private":
            body = b"192.168.1.1\n"
            code = 200
        elif self.path == "/cgnat":
            body = b"100.64.0.1\n"
            code = 200
        elif self.path == "/garbage":
            body = b"<html>login portal</html>"
            code = 200
        elif self.path == "/slow":
            time.sleep(2.5)
            body = b"198.51.100.9\n"
            code = 200
        else:
            body = b"not found"
            code = 404
        self.send_response(code)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

httpd = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
ctx = ssl.SSLContext(ssl.PROTOCOL_TLS_SERVER)
ctx.load_cert_chain(certfile=cert, keyfile=key)
httpd.socket = ctx.wrap_socket(httpd.socket, server_side=True)
with open(port_file, "w") as f:
    f.write(str(httpd.server_address[1]))
httpd.serve_forever()
PY

python3 "$WORK/server.py" "$WORK/cert.pem" "$WORK/key.pem" "$WORK/port" &
PIDS+=("$!")
for _ in $(seq 1 40); do
    [ -s "$WORK/port" ] && break
    sleep 0.05
done
PORT=$(cat "$WORK/port")
[ -n "$PORT" ] || fail "test HTTPS server did not start"

# 1. Parses Cloudflare trace format
out=$("$PROBE" --ca-file "$WORK/cert.pem" --endpoint "https://127.0.0.1:$PORT/trace" --timeout 2)
[ "$out" = "202.77.118.4" ] || fail "trace parse got '$out'"
ok "parses cdn-cgi/trace ip line"

# 2. Parses JSON {"ip": ...} format
out=$("$PROBE" --ca-file "$WORK/cert.pem" --endpoint "https://127.0.0.1:$PORT/json" --timeout 2)
[ "$out" = "101.42.3.56" ] || fail "json parse got '$out'"
ok "parses JSON ip field"

# 3. Parses plain text IPv4
out=$("$PROBE" --ca-file "$WORK/cert.pem" --endpoint "https://127.0.0.1:$PORT/plain" --timeout 2)
[ "$out" = "113.108.81.189" ] || fail "plain parse got '$out'"
ok "parses plain text IPv4"

# 3b. Parses Oray checkip and chunked transfer encoding
out=$("$PROBE" --ca-file "$WORK/cert.pem" --endpoint "https://127.0.0.1:$PORT/oray" --timeout 2)
[ "$out" = "101.42.3.56" ] || fail "oray parse got '$out'"
out=$("$PROBE" --ca-file "$WORK/cert.pem" --endpoint "https://127.0.0.1:$PORT/chunked" --timeout 2)
[ "$out" = "113.108.81.190" ] || fail "chunked parse got '$out'"
ok "parses Oray format and chunked responses"

# 4. Rejects RFC1918, CGNAT, and HTML garbage
for path in /private /cgnat /garbage /404; do
    rc=0
    "$PROBE" --ca-file "$WORK/cert.pem" --endpoint "https://127.0.0.1:$PORT$path" --timeout 2 >/dev/null 2>&1 || rc=$?
    [ "$rc" -eq 1 ] || fail "expected exit 1 for $path, got $rc"
done
ok "rejects private, CGNAT, garbage, and non-200 responses"

# 5. Rejects untrusted TLS certificate (captive portal MITM protection)
rc=0
"$PROBE" --endpoint "https://127.0.0.1:$PORT/plain" --timeout 2 >/dev/null 2>&1 || rc=$?
[ "$rc" -eq 1 ] || fail "untrusted cert should fail with exit 1, got $rc"
ok "rejects untrusted TLS certificate"

# 6. Races endpoints in parallel and returns immediately on first valid answer
t0=$EPOCHREALTIME
out=$("$PROBE" --ca-file "$WORK/cert.pem" \
    --endpoint "https://127.0.0.1:$PORT/slow" \
    --endpoint "https://127.0.0.1:$PORT/trace" \
    --timeout 3)
t1=$EPOCHREALTIME
[ "$out" = "202.77.118.4" ] || fail "race got '$out'"
awk -v a="$t0" -v b="$t1" 'BEGIN { exit !(b - a < 1.2) }' || fail "race waited for slow endpoint"
ok "returns immediately when fast endpoint wins race"

# 7. Nonexistent interface returns UNPLACEABLE (exit 2)
rc=0
"$PROBE" --interface nonexistent-iface-0 --source 127.0.0.1 --endpoint "https://127.0.0.1:$PORT/plain" >/dev/null 2>&1 || rc=$?
[ "$rc" -eq 2 ] || fail "expected exit 2 for missing interface, got $rc"
ok "reports unplaceable (exit 2) for missing interface"

# 8. Malformed DNS response from first resolver falls through to next resolver without hanging
python3 - "$PROBE" <<'PY' || fail "malformed DNS packet was not handled cleanly"
import importlib.machinery, importlib.util, socket, struct, sys, time

loader = importlib.machinery.SourceFileLoader("uplink_probe", sys.argv[1])
spec = importlib.util.spec_from_loader(loader.name, loader)
mod = importlib.util.module_from_spec(spec)
loader.exec_module(mod)

orig_socket = mod.socket.socket
calls = []

class FakeUdpSock:
    def __init__(self, *a, **kw):
        self.resolver = None
        self.txid = None
    def __enter__(self): return self
    def __exit__(self, *a): return False
    def setsockopt(self, *a): pass
    def bind(self, *a): pass
    def settimeout(self, t): pass
    def connect(self, addr):
        self.resolver = addr[0]
        calls.append(self.resolver)
    def send(self, data):
        self.txid = struct.unpack("!H", data[:2])[0]
    def recv(self, n):
        if self.resolver == "198.51.100.1":
            # Truncated/corrupted compression pointer causes ValueError in skip_name().
            return struct.pack("!HHHHHH", self.txid, 0x8180, 1, 1, 0, 0) + b"\xc0"
        # Valid A response pointing to 203.0.113.7
        q = b"\x04test\x07example\x00" + struct.pack("!HH", 1, 1)
        ans = b"\xc0\x0c" + struct.pack("!HHIH", 1, 1, 60, 4) + socket.inet_aton("203.0.113.7")
        return struct.pack("!HHHHHH", self.txid, 0x8180, 1, 1, 0, 0) + q + ans

mod.socket.socket = FakeUdpSock
try:
    got = mod.resolve_a_pinned("test.example", ["198.51.100.1", "198.51.100.2"], "", "", 0, time.monotonic() + 2.0)
finally:
    mod.socket.socket = orig_socket

assert got == ["203.0.113.7"], f"expected ['203.0.113.7'], got {got!r} (calls={calls})"
assert calls == ["198.51.100.1", "198.51.100.2"], f"unexpected resolver order: {calls}"
PY
ok "malformed DNS packet falls through to next resolver cleanly"
