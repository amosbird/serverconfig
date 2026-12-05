#!/usr/bin/env bash
# Prove the smartdns sock_ops program bounds stalled external DoT connections, and only those.
#
# The real object is compiled (with a short timeout so the test is quick) and attached the way
# production attaches it: systemd's BPFProgram= on a unit. Clients run in that unit's cgroup inside a
# private network namespace wired by veth to a server namespace. Nothing touches the host network.
#
# Checks:
#   1. non-loopback IPv4, IPv6, and v4-mapped connects get TCP_USER_TIMEOUT;
#   2. loopback connects (127/8, ::1, ::ffff:127/104) do not;
#   3. an established connection whose peer goes silent with data in flight fails with ETIMEDOUT
#      within the bound, while a negative control without the program stays alive past the bound;
#   4. deployment: pin path, ordering, production timeout (2500ms), and soft dependency agree, and
#      a missing pin degrades gracefully instead of blocking unit startup;
#   5. mutation: deliberate breaks in the BPF program are caught by checks 1-3.
# Usage: test-smartdns-user-timeout.sh [bpf-source]
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
SRC=$(realpath "${1:-$ROOT/network/smartdns-sockops.bpf.c}")
LOADER="$ROOT/network/systemd/smartdns-sockops.service"
DROPIN="$ROOT/systemd/smartdns.service.d/user-timeout.conf"
TIMEOUT_MS=2000

[ "$(id -u)" -eq 0 ] || exec sudo -n bash "$0" "$SRC"

fail() { echo "FAIL $*" >&2; exit 1; }
ok() { echo "OK   $*"; }

# --- 1. static deployment contract ---------------------------------------------------------------
pin=$(sed -n 's/^BPFProgram=sock_ops://p' "$DROPIN")
[ "$pin" = /sys/fs/bpf/smartdns-user-timeout ] || fail "drop-in attaches '$pin'"
grep -Fq " $pin type sockops" "$LOADER" || fail 'loader does not pin the path the drop-in attaches'
grep -Eq '^Wants=smartdns-sockops\.service$' "$DROPIN" || fail 'drop-in does not pull in the loader'
grep -Eq '^After=smartdns-sockops\.service$' "$DROPIN" || fail 'drop-in is not ordered after the loader'
grep -Eq '^(Requires|BindsTo|Requisite)=' "$DROPIN" && fail 'drop-in makes smartdns depend hard on BPF'
grep -Eq '^Before=smartdns\.service$' "$LOADER" || fail 'loader is not ordered before smartdns'
grep -Fq 'SMARTDNS_USER_TIMEOUT_MS 2500' "$ROOT/network/smartdns-sockops.bpf.c" ||
    fail 'production timeout is not 2500ms'
ok 'deployment: pin path, ordering, production bound (2500ms), and soft dependency agree'

# --- 2. runtime verifier + netns cgroup enforcement ----------------------------------------------
TAG=sdns-uto-$$
WORK=$(mktemp -d "/run/$TAG.XXXX")
PIN="/sys/fs/bpf/$TAG"
NS_C="$TAG-c"
NS_S="$TAG-s"
SERVER_PID=
LO_PID=
cleanup() {
    [ -z "$SERVER_PID" ] || kill "$SERVER_PID" 2>/dev/null || true
    [ -z "$LO_PID" ] || kill "$LO_PID" 2>/dev/null || true
    ip netns del "$NS_C" 2>/dev/null || true
    ip netns del "$NS_S" 2>/dev/null || true
    rm -f "$PIN"
    rm -rf "$WORK"
}
trap cleanup EXIT

clang -O2 -target bpf -Wall -Werror \
    "-DSMARTDNS_USER_TIMEOUT_MS=$TIMEOUT_MS" \
    -c "$SRC" -o "$WORK/prog.o"
bpftool prog load "$WORK/prog.o" "$PIN" type sockops

ip netns add "$NS_C"
ip netns add "$NS_S"
ip link add c0 netns "$NS_C" type veth peer name s0 netns "$NS_S"
for ns in "$NS_C" "$NS_S"; do ip -n "$ns" link set lo up; done
ip -n "$NS_C" addr add 192.0.2.1/24 dev c0
ip -n "$NS_S" addr add 192.0.2.2/24 dev s0
ip -n "$NS_C" addr add 2001:db8::1/64 dev c0 nodad
ip -n "$NS_S" addr add 2001:db8::2/64 dev s0 nodad
ip -n "$NS_C" link set c0 up
ip -n "$NS_S" link set s0 up
ip -n "$NS_C" addr add 127.0.0.2/8 dev lo 2>/dev/null || true

cat >"$WORK/server.py" <<'EOF'
import socket, threading
def serve():
    s = socket.socket(socket.AF_INET6, socket.SOCK_STREAM)
    s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    s.setsockopt(socket.IPPROTO_IPV6, socket.IPV6_V6ONLY, 0)
    s.bind(('::', 8530))
    s.listen(16)
    while True:
        c, _ = s.accept()
        threading.Thread(
            target=lambda c=c: [c.sendall(d) for d in iter(lambda: c.recv(65536), b'')],
            daemon=True,
        ).start()
threading.Thread(target=serve, daemon=True).start()
print('ready', flush=True)
threading.Event().wait()
EOF
ip netns exec "$NS_S" python3 "$WORK/server.py" >"$WORK/server.out" 2>&1 &
SERVER_PID=$!
ip netns exec "$NS_C" python3 "$WORK/server.py" >"$WORK/lo.out" 2>&1 &
LO_PID=$!
for _ in $(seq 50); do
    grep -q ready "$WORK/server.out" 2>/dev/null && grep -q ready "$WORK/lo.out" 2>/dev/null && break
    sleep 0.1
done

cat >"$WORK/probe.py" <<'EOF'
import socket, sys
for t in sys.argv[1:]:
    fam = socket.AF_INET6 if ':' in t else socket.AF_INET
    s = socket.socket(fam, socket.SOCK_STREAM)
    s.settimeout(5)
    s.connect((t, 8530))
    print(t, s.getsockopt(socket.IPPROTO_TCP, socket.TCP_USER_TIMEOUT), flush=True)
    s.close()
EOF

cat >"$WORK/stall.py" <<'EOF'
import errno, os, socket, sys, time
work, limit = sys.argv[1], float(sys.argv[2])
s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
s.settimeout(5)
s.connect(('192.0.2.2', 8530))
s.sendall(b'x')
assert s.recv(1) == b'x'
open(f'{work}/established', 'w').close()
while not os.path.exists(f'{work}/blackholed'):
    time.sleep(0.05)
s.settimeout(limit)
start = time.monotonic()
s.sendall(b'y' * 1024)
try:
    s.recv(1)
    print('unexpected-data')
except OSError as e:
    name = errno.errorcode.get(e.errno, 'alive') if e.errno else 'alive'
    print(f'{name} {time.monotonic() - start:.1f}')
EOF

in_unit() {
    local attach=$1; shift
    local props=(-p "NetworkNamespacePath=/run/netns/$NS_C")
    [ "$attach" = no ] || props+=(-p "BPFProgram=sock_ops:$PIN")
    systemd-run --quiet --wait --pipe --collect "${props[@]}" "$@"
}

out=$(in_unit yes python3 "$WORK/probe.py" \
    192.0.2.2 2001:db8::2 ::ffff:192.0.2.2 \
    127.0.0.1 127.0.0.2 ::1 ::ffff:127.0.0.1)
for t in 192.0.2.2 2001:db8::2 ::ffff:192.0.2.2; do
    got=$(awk -v t="$t" '$1 == t { print $2 }' <<<"$out")
    [ "$got" = "$TIMEOUT_MS" ] || fail "connect to $t: got '${got:-missing}', want '$TIMEOUT_MS'"
done
for t in 127.0.0.1 127.0.0.2 ::1 ::ffff:127.0.0.1; do
    got=$(awk -v t="$t" '$1 == t { print $2 }' <<<"$out")
    [ "$got" = "0" ] || fail "loopback connect to $t: got '${got:-missing}', want '0'"
done
ok 'non-loopback IPv4/IPv6/v4-mapped connects get TCP_USER_TIMEOUT; loopback does not'

out=$(in_unit no python3 "$WORK/probe.py" 192.0.2.2)
got=$(awk '$1 == "192.0.2.2" { print $2 }' <<<"$out")
[ "$got" = "0" ] || fail "unit without BPFProgram= still got timeout: $out"
ok 'a unit without BPFProgram= is unaffected'

out=$(systemd-run --quiet --wait --pipe --collect -p "NetworkNamespacePath=/run/netns/$NS_C" \
    -p "BPFProgram=sock_ops:$PIN-missing" python3 "$WORK/probe.py" 192.0.2.2) ||
    fail 'a unit whose pinned program is missing failed to start'
got=$(awk '$1 == "192.0.2.2" { print $2 }' <<<"$out")
[ "$got" = "0" ] || fail "missing pin produced: $out"
ok 'a missing pin is skipped and the unit still runs'

blackhole() { ip netns exec "$NS_S" nft -f - <<'EOF'
table inet sdns_uto_test {
    chain inbound {
        type filter hook input priority 0; policy drop;
    }
}
EOF
}
unblackhole() { ip netns exec "$NS_S" nft delete table inet sdns_uto_test 2>/dev/null || true; }

run_stall() {
    rm -f "$WORK/established" "$WORK/blackholed"
    in_unit "$1" python3 "$WORK/stall.py" "$WORK" "$2" >"$WORK/stall.out" 2>&1 &
    local pid=$!
    for _ in $(seq 100); do [ -e "$WORK/established" ] && break; sleep 0.05; done
    [ -e "$WORK/established" ] || fail "stall client never established ($(cat "$WORK/stall.out"))"
    blackhole
    touch "$WORK/blackholed"
    wait "$pid" || true
    unblackhole
    cat "$WORK/stall.out"
}

read -r verdict secs < <(run_stall yes 12)
[ "$verdict" = ETIMEDOUT ] || fail "stalled connection ended with '$verdict $secs', want ETIMEDOUT"
awk -v s="$secs" -v t=$TIMEOUT_MS 'BEGIN { exit !(s * 1000 >= t * 0.8 && s * 1000 <= t + 3000) }' ||
    fail "stalled connection aborted after ${secs}s, want about $((TIMEOUT_MS / 1000))s"
ok "stalled connection with data in flight aborts with ETIMEDOUT after ${secs}s"

read -r verdict secs < <(run_stall no 6)
[ "$verdict" = alive ] || fail "negative control ended with '$verdict $secs'"
ok "negative control: without the program the stall is still pending after ${secs}s"

# --- 3. mutation tests (skip when called recursively with a mutated source) ----------------------
if [ "$#" -eq 0 ]; then
    for mut in no-loopback-guard wrong-op; do
        mfile="$WORK/$mut.bpf.c"
        cp "$SRC" "$mfile"
        case "$mut" in
            no-loopback-guard) sed -i 's/&& !is_loopback(skops)//' "$mfile" ;;
            wrong-op) sed -i 's/BPF_SOCK_OPS_TCP_CONNECT_CB/BPF_SOCK_OPS_PASSIVE_ESTABLISHED_CB/' "$mfile" ;;
        esac
        if bash "$0" "$mfile" >/dev/null 2>&1; then
            fail "mutation '$mut' was NOT caught by test-smartdns-user-timeout.sh"
        fi
        ok "mutation '$mut' caught"
    done
fi
