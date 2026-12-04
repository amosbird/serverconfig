#!/usr/bin/env bash
# Offline regression test for scripts/network-resolve-a.
#
# Reproduces the overseas DHCP DNS failure (2026-12-03, XLSMART Public): an off-link non-CN
# resolver (202.152.254.65) falls through to Tailscale's table 52 when a client only binds
# its physical source address (`dig -b <ip>`), and an off-link 10/8 resolver hits rule 1150
# into iOA. `network-resolve-a` must pin SO_MARK + SO_BINDTODEVICE + source bind so queries
# leave strictly over the physical link with the physical source address.
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)

sudo -n unshare -n env \
    HOST_NETNS_LINK="$(readlink /proc/self/ns/net)" \
    HOST_NETNS_INODE="$(stat -Lc %i /proc/self/ns/net)" \
    RESOLVER="$ROOT/scripts/network-resolve-a" bash -s <<'INNER'
set -euo pipefail

current_link=$(readlink /proc/self/ns/net)
current_inode=$(stat -Lc %i /proc/self/ns/net)
if [ "$current_link" = "$HOST_NETNS_LINK" ] || [ "$current_inode" = "$HOST_NETNS_INODE" ]; then
    echo "REFUSE verified host network namespace" >&2
    exit 1
fi

WORK=$(mktemp -d)
GW_PID=''
cleanup() {
    [ -n "$GW_PID" ] && kill "$GW_PID" 2>/dev/null || true
    wait 2>/dev/null || true
    rm -rf "$WORK"
}
trap cleanup EXIT

PHYSICAL=10.36.50.246
GATEWAY=10.36.48.1
TAILNET=100.88.203.53
IOA_TUN=192.168.255.10
OFFLINK_PUB_DNS=202.152.254.65
OFFLINK_10_DNS=10.200.0.53
MARK=0x80000

cat >"$WORK/mock-dns.py" <<'PY'
import selectors
import socket
import struct
import sys

log_path = sys.argv[1]

def parse_qname(pkt, offset=12):
    labels = []
    while offset < len(pkt):
        n = pkt[offset]
        if n == 0:
            return ".".join(labels).lower(), offset + 1
        labels.append(pkt[offset + 1 : offset + 1 + n].decode("ascii", "replace"))
        offset += 1 + n
    raise ValueError("truncated qname")

def encode_name(name):
    out = bytearray()
    for part in name.split("."):
        b = part.encode("ascii")
        out.append(len(b))
        out.extend(b)
    out.append(0)
    return bytes(out)

def build_reply(req, proto):
    txid = req[:2]
    qname, qend = parse_qname(req, 12)
    question = req[12 : qend + 4]
    if qname == "nxdomain.test":
        return txid + struct.pack("!HHHHH", 0x8183, 1, 0, 0, 0) + question
    if qname == "empty.test":
        return txid + struct.pack("!HHHHH", 0x8180, 1, 0, 0, 0) + question
    if qname == "servfail.test":
        return txid + struct.pack("!HHHHH", 0x8182, 1, 0, 0, 0) + question
    if qname == "truncated.test" and proto == "udp":
        return txid + struct.pack("!HHHHH", 0x8380, 1, 0, 0, 0) + question
    if qname == "truncated.test" and proto == "tcp":
        ans = b"\xc0\x0c" + struct.pack("!HHIH", 1, 1, 60, 4) + socket.inet_aton("198.51.100.42")
        return txid + struct.pack("!HHHHH", 0x8180, 1, 1, 0, 0) + question + ans
    if qname == "portal.linkbroad.com":
        # CNAME followed by two A records (compressed pointer + explicit name)
        cname_target = encode_name("portal-edge.linkbroad.com")
        rr1 = b"\xc0\x0c" + struct.pack("!HHIH", 5, 1, 60, len(cname_target)) + cname_target
        rr2 = cname_target + struct.pack("!HHIH", 1, 1, 60, 4) + socket.inet_aton("1.1.1.5")
        rr3 = cname_target + struct.pack("!HHIH", 1, 1, 60, 4) + socket.inet_aton("1.1.1.6")
        return txid + struct.pack("!HHHHH", 0x8180, 1, 3, 0, 0) + question + rr1 + rr2 + rr3
    return txid + struct.pack("!HHHHH", 0x8183, 1, 0, 0, 0) + question

udp_socks = []
tcp_socks = []
sel = selectors.DefaultSelector()
for ip in sys.argv[3:]:
    u = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
    u.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    u.bind((ip, 53))
    udp_socks.append(u)
    sel.register(u, selectors.EVENT_READ, ("udp", u))

    t = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    t.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    t.bind((ip, 53))
    t.listen(8)
    tcp_socks.append(t)
    sel.register(t, selectors.EVENT_READ, ("tcp", t))

with open(sys.argv[2], "w") as ready:
    ready.write("ready\n")

while True:
    for key, _ in sel.select():
        proto, sock = key.data
        if proto == "udp":
            data, peer = sock.recvfrom(4096)
            qname, _ = parse_qname(data)
            with open(log_path, "a") as log:
                log.write(f"udp {peer[0]} {qname}\n")
            sock.sendto(build_reply(data, "udp"), peer)
        else:
            conn, peer = sock.accept()
            with conn:
                hdr = conn.recv(2)
                if len(hdr) == 2:
                    length = struct.unpack("!H", hdr)[0]
                    data = conn.recv(length)
                    qname, _ = parse_qname(data)
                    with open(log_path, "a") as log:
                        log.write(f"tcp {peer[0]} {qname}\n")
                    reply = build_reply(data, "tcp")
                    conn.sendall(struct.pack("!H", len(reply)) + reply)
PY

# Launch a peer network namespace for the gateway + off-link resolvers so their IPs are
# genuinely off-link (not in the client's table local).
unshare -n bash -c '
    set -euo pipefail
    while ! ip link show dev gw0 >/dev/null 2>&1; do
        sleep 0.05
    done
    ip link set lo up
    ip link set gw0 up
    ip addr add "'"$GATEWAY"'/20" dev gw0
    ip addr add "'"$OFFLINK_PUB_DNS"'/32" dev lo
    ip addr add "'"$OFFLINK_10_DNS"'/32" dev lo
    exec python3 "'"$WORK"'/mock-dns.py" "'"$WORK"'/dns.log" "'"$WORK"'/dns.ready" \
        "'"$OFFLINK_PUB_DNS"'" "'"$OFFLINK_10_DNS"'"
' &
GW_PID=$!

ip link add phys0 type veth peer name gw0
ip link set gw0 netns "$GW_PID"
ip link set phys0 up
ip addr add "$PHYSICAL/20" dev phys0
ip route add default via "$GATEWAY" dev phys0

ip link add net0 type dummy
ip link set net0 up
ip addr add "$TAILNET/32" dev net0
ip route add default dev net0 table 52

ip link add tun0 type dummy
ip link set tun0 up
ip addr add "$IOA_TUN/24" dev tun0
ip route add default dev tun0 table 400

# Deployed host policy layout:
# - pref 500: mark 0x80000 escapes to main
# - pref 1000: on-link routes in main
# - pref 1150: 10/8 unmarked goes to iOA (table 400)
# - pref 5270: everything else goes to Tailscale exit node (table 52)
ip rule add pref 500 fwmark "$MARK/0xff0000" lookup main
ip rule add pref 1000 lookup main suppress_prefixlength 0
ip rule add pref 1150 to 10.0.0.0/8 fwmark 0 lookup 400
ip rule add pref 5270 lookup 52

for _ in $(seq 1 50); do
    [ -s "$WORK/dns.ready" ] && break
    sleep 0.05
done
[ -s "$WORK/dns.ready" ] || { echo "FAIL mock DNS server did not start" >&2; exit 1; }

# 1. Control: bind(source) alone (what `dig -b <ip>` does) must fail to reach the off-link
#    public resolver because table 52 captures it onto net0.
set +e
python3 - "$OFFLINK_PUB_DNS" "$PHYSICAL" >/dev/null 2>&1 <<'PY'
import socket, struct, sys
s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
s.bind((sys.argv[2], 0))
s.settimeout(0.5)
q = struct.pack("!HHHHHH", 0x1234, 0x0100, 1, 0, 0, 0) + b"\x06portal\x09linkbroad\x03com\x00\x00\x01\x00\x01"
s.sendto(q, (sys.argv[1], 53))
s.recv(512)
PY
control_rc=$?
set -e
if [ "$control_rc" -eq 0 ] || [ -s "$WORK/dns.log" ]; then
    echo "INCONCLUSIVE control unexpectedly reached off-link resolver with bind-only" >&2
    exit 1
fi
echo "OK   control: bind-only query to off-link $OFFLINK_PUB_DNS is swallowed by table 52"

# 2. Off-link public DHCP resolver (202.152.254.65) with CNAME + multiple A records.
out=$("$RESOLVER" --server "$OFFLINK_PUB_DNS" --name portal.linkbroad.com \
    --source "$PHYSICAL" --interface phys0 --mark "$MARK" --timeout 2)
if [ "$out" != $'1.1.1.5\n1.1.1.6' ]; then
    echo "FAIL unexpected A records via $OFFLINK_PUB_DNS: $out" >&2
    exit 1
fi
grep -Fqx "udp $PHYSICAL portal.linkbroad.com" "$WORK/dns.log" || {
    echo "FAIL mock DNS saw wrong source/query: $(cat "$WORK/dns.log")" >&2
    exit 1
}
echo "OK   off-link non-CN resolver answers via phys0 with source $PHYSICAL (CNAME+A)"

# 3. Off-link 10/8 resolver (10.200.0.53) must bypass pref 1150 (table 400 / iOA).
out=$("$RESOLVER" --server "$OFFLINK_10_DNS" --name portal.linkbroad.com \
    --source "$PHYSICAL" --interface phys0 --mark "$MARK" --timeout 2)
[ "$out" = $'1.1.1.5\n1.1.1.6' ] || {
    echo "FAIL off-link 10/8 resolver failed: $out" >&2
    exit 1
}
echo "OK   off-link 10/8 resolver bypasses iOA table 400 and answers via phys0"

# 4. Definitive empty answers: NXDOMAIN and NOERROR-with-0-A must exit 1.
for name in nxdomain.test empty.test; do
    set +e
    out=$("$RESOLVER" --server "$OFFLINK_PUB_DNS" --name "$name" \
        --source "$PHYSICAL" --interface phys0 --mark "$MARK" --timeout 2)
    rc=$?
    set -e
    [ "$rc" -eq 1 ] && [ -z "$out" ] || {
        echo "FAIL $name expected rc=1 empty, got rc=$rc out=$out" >&2
        exit 1
    }
done
echo "OK   NXDOMAIN and NOERROR-empty exit 1 (definitive no-record)"

# 5. SERVFAIL must exit 2 (transient error, not definitive absence).
set +e
"$RESOLVER" --server "$OFFLINK_PUB_DNS" --name servfail.test \
    --source "$PHYSICAL" --interface phys0 --mark "$MARK" --timeout 2 >/dev/null 2>&1
rc=$?
set -e
[ "$rc" -eq 2 ] || { echo "FAIL SERVFAIL expected rc=2, got rc=$rc" >&2; exit 1; }
echo "OK   SERVFAIL exits 2 (does not withdraw cached pins)"

# 6. Truncated UDP (TC=1) transparently falls back to pinned TCP.
out=$("$RESOLVER" --server "$OFFLINK_PUB_DNS" --name truncated.test \
    --source "$PHYSICAL" --interface phys0 --mark "$MARK" --timeout 2)
[ "$out" = "198.51.100.42" ] && grep -Fqx "tcp $PHYSICAL truncated.test" "$WORK/dns.log" || {
    echo "FAIL TC=1 TCP fallback failed: out=$out log=$(cat "$WORK/dns.log")" >&2
    exit 1
}
echo "OK   truncated UDP response falls back to pinned TCP"

# 7. Unreachable resolver and non-local source exit 2.
set +e
"$RESOLVER" --server 198.51.100.99 --name portal.linkbroad.com \
    --source "$PHYSICAL" --interface phys0 --mark "$MARK" --timeout 0.4 >/dev/null 2>&1
rc_timeout=$?
"$RESOLVER" --server "$OFFLINK_PUB_DNS" --name portal.linkbroad.com \
    --source 10.36.50.99 --interface phys0 --mark "$MARK" --timeout 1 >/dev/null 2>&1
rc_badsrc=$?
set -e
[ "$rc_timeout" -eq 2 ] && [ "$rc_badsrc" -eq 2 ] || {
    echo "FAIL timeout/badsrc expected rc=2, got $rc_timeout / $rc_badsrc" >&2
    exit 1
}
echo "OK   timeout and unplaceable source exit 2"
INNER
