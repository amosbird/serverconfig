#!/usr/bin/env bash
# Prove the ngnclient sock_ops program bounds a stalled iOA connection, and only that.
#
# The real object is compiled (with a short timeout so the test is quick) and attached the way
# production attaches it: systemd's BPFProgram= on a unit. Clients run in that unit's cgroup inside a
# private network namespace wired by veth to a server namespace. Nothing touches the host network.
#
# Checks:
#   1. a non-loopback IPv4, IPv6 and v4-mapped connect by iOA (or any non-SmartGateAgent comm,
#      including near-miss "SmartGateAgen") gets TCP_USER_TIMEOUT and short keepalive (including
#      overriding pre-connect setsockopt(TCP_KEEPIDLE=120) as iOA.bin does);
#   2. a loopback connect (127/8, ::1, ::ffff:127/104) does not;
#   3. a SmartGateAgent connect (both "SmartGateAgent" and kernel-truncated "SmartGateAgent." for
#      direct execution of SmartGateAgent.bin.*) does not get TCP_USER_TIMEOUT or keepalive
#      overwritten, and survives both a blackhole longer than TIMEOUT_MS and a single lost Go-style
#      keepalive probe without being killed at idle+intvl;
#   4. an established iOA connection whose peer goes silent with data in flight fails with ETIMEDOUT
#      within the bound;
#   5. an established *idle* iOA connection (no data sent after peer goes silent) also fails with
#      ETIMEDOUT via keepalive within the bound, while negative controls without the program stay
#      alive well past the bound;
#   6. deployment: the pin path, the loader unit and the ngnclient drop-in agree, and the drop-in only
#      wants the loader, so a failed load can never take the tunnel down.
#   7. mutation: each deliberate break of the program is caught by checks 1-5.
# Usage: test-ioa-user-timeout.sh [bpf-source]   (the argument exists for mutation testing)
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
SRC=$(realpath "${1:-$ROOT/network/ioa-sockops.bpf.c}")
LOADER="$ROOT/network/systemd/ioa-sockops.service"
DROPIN="$ROOT/systemd/ngnclient.service.d/user-timeout.conf"
TIMEOUT_MS=2000
KEEPIDLE_S=1
KEEPINTVL_S=1
KEEPCNT=2

[ "$(id -u)" -eq 0 ] || exec sudo -n bash "$0" "$SRC"

fail() { echo "FAIL $*" >&2; exit 1; }
ok() { echo "OK   $*"; }

# --- 6. static deployment contract ---------------------------------------------------------------
pin=$(sed -n 's/^BPFProgram=sock_ops://p' "$DROPIN")
[ "$pin" = /sys/fs/bpf/ioa-user-timeout ] || fail "drop-in attaches '$pin'"
grep -Fq " $pin type sockops" "$LOADER" || fail 'loader does not pin the path the drop-in attaches'
grep -Eq '^Wants=ioa-sockops.service$' "$DROPIN" || fail 'drop-in does not pull in the loader'
grep -Eq '^After=ioa-sockops.service$' "$DROPIN" || fail 'drop-in is not ordered after the loader'
grep -Eq '^(Requires|BindsTo|Requisite)=' "$DROPIN" && fail 'drop-in makes ngnclient depend hard on BPF'
grep -Eq '^Before=ngnclient.service$' "$LOADER" || fail 'loader is not ordered before ngnclient'
grep -Fq 'IOA_USER_TIMEOUT_MS 20000' "$ROOT/network/ioa-sockops.bpf.c" || fail 'production timeout is not 20s'
grep -Fq 'IOA_KEEPIDLE_S 10' "$ROOT/network/ioa-sockops.bpf.c" || fail 'production keepidle is not 10s'
grep -Fq 'IOA_KEEPINTVL_S 3' "$ROOT/network/ioa-sockops.bpf.c" || fail 'production keepintvl is not 3s'
grep -Fq 'IOA_KEEPCNT 3' "$ROOT/network/ioa-sockops.bpf.c" || fail 'production keepcnt is not 3'
ok 'deployment: pin path, ordering, production bounds and soft dependency agree'

# --- runtime ---------------------------------------------------------------------------------------

TAG=ioa-uto-$$
WORK=$(mktemp -d /run/$TAG.XXXX)
PIN=/sys/fs/bpf/$TAG
NS_C=$TAG-c
NS_S=$TAG-s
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
    -DIOA_USER_TIMEOUT_MS=$TIMEOUT_MS \
    -DIOA_KEEPIDLE_S=$KEEPIDLE_S \
    -DIOA_KEEPINTVL_S=$KEEPINTVL_S \
    -DIOA_KEEPCNT=$KEEPCNT \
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
# Loopback listeners live in the client namespace.
ip -n "$NS_C" addr add 127.0.0.2/8 dev lo 2>/dev/null || true

cat >"$WORK/server.py" <<'EOF'
import socket, sys, threading
def serve(fam, addr):
    s = socket.socket(fam, socket.SOCK_STREAM)
    s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    if fam == socket.AF_INET6:
        s.setsockopt(socket.IPPROTO_IPV6, socket.IPV6_V6ONLY, 0)
    s.bind((addr, 7000)); s.listen(16)
    while True:
        c, _ = s.accept()
        threading.Thread(target=lambda c=c: [c.sendall(d) for d in iter(lambda: c.recv(65536), b'')],
                         daemon=True).start()
for fam, addr in ((socket.AF_INET6, '::'),):
    threading.Thread(target=serve, args=(fam, addr), daemon=True).start()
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

# Prints "<target> <TCP_USER_TIMEOUT> <SO_KEEPALIVE> <TCP_KEEPIDLE> <TCP_KEEPINTVL> <TCP_KEEPCNT>"
# for each target. Optional leading "--comm <name>" sets /proc/self/comm before connecting.
# Prefix a target with "preka:" to simulate a process setting keepalive (120s/60s*5) before connect().
cat >"$WORK/probe.py" <<'EOF'
import socket, sys
args = sys.argv[1:]
if len(args) >= 2 and args[0] == '--comm':
    comm = args[1]
    with open('/proc/self/comm', 'wb') as f:
        f.write(comm.encode())
    assert open('/proc/self/comm').read().strip() == comm[:15]
    args = args[2:]
for spec in args:
    preka = spec.startswith('preka:')
    t = spec[6:] if preka else spec
    fam = socket.AF_INET6 if ':' in t else socket.AF_INET
    s = socket.socket(fam, socket.SOCK_STREAM)
    s.settimeout(5)
    if preka:
        s.setsockopt(socket.SOL_SOCKET, socket.SO_KEEPALIVE, 1)
        s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPIDLE, 120)
        s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPINTVL, 60)
        s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPCNT, 5)
    s.connect((t, 7000))
    print(
        spec,
        s.getsockopt(socket.IPPROTO_TCP, socket.TCP_USER_TIMEOUT),
        s.getsockopt(socket.SOL_SOCKET, socket.SO_KEEPALIVE),
        s.getsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPIDLE),
        s.getsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPINTVL),
        s.getsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPCNT),
        flush=True,
    )
    s.close()
EOF

# Connects, proves the path works, waits for the blackhole, then either writes data ("write"),
# sits completely idle ("idle", simulating iOA's sleep(60) heartbeat loop), or simulates
# SmartGateAgent's post-connect Go keepalive surviving a single dropped probe ("go-probe-loss").
cat >"$WORK/stall.py" <<'EOF'
import errno, os, socket, sys, time
work, mode, limit = sys.argv[1], sys.argv[2], float(sys.argv[3])
comm = sys.argv[4] if len(sys.argv) > 4 else ''
if comm:
    with open('/proc/self/comm', 'wb') as f:
        f.write(comm.encode())
    assert open('/proc/self/comm').read().strip() == comm[:15]
s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
s.settimeout(5)
if mode != 'go-probe-loss':
    # Simulate iOA.bin setting its ineffective 120s keepalive before connect().
    s.setsockopt(socket.SOL_SOCKET, socket.SO_KEEPALIVE, 1)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPIDLE, 120)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPINTVL, 60)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPCNT, 5)
s.connect(('192.0.2.2', 7000))
if mode == 'go-probe-loss':
    # Simulate Go net.Dialer.SetKeepAlivePeriod() after connect(): idle+intvl >= TIMEOUT_MS.
    # If TCP_USER_TIMEOUT were left nonzero on SmartGateAgent, losing one probe at t=2s would
    # kill the healthy connection with ETIMEDOUT at t=4s even after the path recovers at t=2.5s.
    s.setsockopt(socket.SOL_SOCKET, socket.SO_KEEPALIVE, 1)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPIDLE, 2)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPINTVL, 2)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_KEEPCNT, 9)
s.sendall(b'x'); assert s.recv(1) == b'x'
open(f'{work}/established', 'w').close()
while not os.path.exists(f'{work}/blackholed'):
    time.sleep(0.05)
s.settimeout(limit)
start = time.monotonic()
if mode == 'go-probe-loss':
    # Wait past idle+intvl (4.0s) after the harness has restored the link at ~2.5s.
    time.sleep(4.5)
    try:
        s.sendall(b'z')
        assert s.recv(1) == b'z'
        print(f'ok {time.monotonic() - start:.1f}')
    except OSError as e:
        name = errno.errorcode.get(e.errno, 'timeout') if e.errno else 'timeout'
        print(f'{name} {time.monotonic() - start:.1f}')
    sys.exit(0)
if mode == 'write':
    s.sendall(b'y' * 1024)
try:
    s.recv(1)
    print('unexpected-data')
except OSError as e:
    # socket.timeout is TimeoutError, which a kernel ETIMEDOUT also raises; only errno tells them
    # apart. Python's own deadline carries no errno.
    name = errno.errorcode.get(e.errno, 'alive') if e.errno else 'alive'
    print(f'{name} {time.monotonic() - start:.1f}')
EOF

in_unit() {  # in_unit <attach:yes|no> <cmd...>
    local attach=$1; shift
    local props=(-p "NetworkNamespacePath=/run/netns/$NS_C")
    [ "$attach" = no ] || props+=(-p "BPFProgram=sock_ops:$PIN")
    systemd-run --quiet --wait --pipe --collect "${props[@]}" "$@"
}

# --- 1/2/3. which connects get the options --------------------------------------------------------
wan_want="$TIMEOUT_MS 1 $KEEPIDLE_S $KEEPINTVL_S $KEEPCNT"
for comm in iOA SmartGateAgen; do
    out=$(in_unit yes python3 "$WORK/probe.py" --comm "$comm" \
        192.0.2.2 preka:192.0.2.2 2001:db8::2 ::ffff:192.0.2.2 \
        127.0.0.1 127.0.0.2 ::1 ::ffff:127.0.0.1)
    for t in 192.0.2.2 preka:192.0.2.2 2001:db8::2 ::ffff:192.0.2.2; do
        got=$(awk -v t="$t" '$1 == t { print $2, $3, $4, $5, $6 }' <<<"$out")
        [ "$got" = "$wan_want" ] || fail "$comm connect to $t: got '${got:-missing}', want '$wan_want'"
    done
    for t in 127.0.0.1 127.0.0.2 ::1 ::ffff:127.0.0.1; do
        got=$(awk -v t="$t" '$1 == t { print $2, $3 }' <<<"$out")
        [ "$got" = "0 0" ] || fail "$comm loopback connect to $t: got '${got:-missing}', want '0 0'"
    done
done
ok 'non-loopback IPv4/IPv6/v4-mapped connects (iOA and near-miss comm) get timeout+keepalive; loopback does not'

for comm in SmartGateAgent SmartGateAgent.; do
    out=$(in_unit yes python3 "$WORK/probe.py" --comm "$comm" \
        192.0.2.2 preka:192.0.2.2 2001:db8::2 ::ffff:192.0.2.2)
    for t in 192.0.2.2 2001:db8::2 ::ffff:192.0.2.2; do
        got=$(awk -v t="$t" '$1 == t { print $2, $3 }' <<<"$out")
        [ "$got" = "0 0" ] || fail "$comm connect to $t: got '${got:-missing}', want '0 0'"
    done
    got=$(awk '$1 == "preka:192.0.2.2" { print $2, $3, $4, $5, $6 }' <<<"$out")
    [ "$got" = "0 1 120 60 5" ] ||
        fail "$comm preka connect: got '${got:-missing}', want '0 1 120 60 5'"
done
ok 'SmartGateAgent (exact and truncated SmartGateAgent.*) is skipped with timeout/keepalive untouched'

out=$(in_unit no python3 "$WORK/probe.py" 192.0.2.2)
got=$(awk '$1 == "192.0.2.2" { print $2, $3 }' <<<"$out")
[ "$got" = "0 0" ] || fail "unit without the program still got options: $out"
ok 'a unit without BPFProgram= is unaffected'

# The loader failing must degrade to the old behaviour, never to a daemon that cannot start.
out=$(systemd-run --quiet --wait --pipe --collect -p "NetworkNamespacePath=/run/netns/$NS_C" \
    -p "BPFProgram=sock_ops:$PIN-missing" python3 "$WORK/probe.py" 192.0.2.2) ||
    fail 'a unit whose pinned program is missing failed to start'
got=$(awk '$1 == "192.0.2.2" { print $2, $3 }' <<<"$out")
[ "$got" = "0 0" ] || fail "missing pin produced: $out"
ok 'a missing pin is skipped and the unit still runs'

# --- 3/4/5. silent peer: data in flight, idle keepalive, and SmartGateAgent survival --------------
blackhole() { ip netns exec "$NS_S" nft -f - <<'EOF'
table inet ioa_uto_test {
    chain inbound {
        type filter hook input priority 0; policy drop;
    }
}
EOF
}
unblackhole() { ip netns exec "$NS_S" nft delete table inet ioa_uto_test 2>/dev/null || true; }

run_stall() {  # run_stall <attach> <mode:write|idle|go-probe-loss> <limit-seconds> [comm]
    rm -f "$WORK/established" "$WORK/blackholed"
    in_unit "$1" python3 "$WORK/stall.py" "$WORK" "$2" "$3" "${4:-}" >"$WORK/stall.out" 2>&1 &
    local pid=$!
    for _ in $(seq 100); do [ -e "$WORK/established" ] && break; sleep 0.05; done
    [ -e "$WORK/established" ] || fail "stall client never established ($(cat "$WORK/stall.out"))"
    blackhole
    touch "$WORK/blackholed"
    if [ "$2" = go-probe-loss ]; then
        # Drop the first keepalive probe at t=2.0s, then heal the link before t=4.0s.
        sleep 2.5
        unblackhole
    fi
    wait "$pid" || true
    unblackhole
    cat "$WORK/stall.out"
}

read -r verdict secs < <(run_stall yes write 15 iOA)
[ "$verdict" = ETIMEDOUT ] || fail "stalled write connection ended with '$verdict $secs', want ETIMEDOUT"
awk -v s="$secs" -v t=$TIMEOUT_MS 'BEGIN { exit !(s * 1000 >= t * 0.9 && s * 1000 <= t + 3000) }' ||
    fail "stalled write connection aborted after ${secs}s, want about $((TIMEOUT_MS / 1000))s"
ok "stalled iOA connection with data in flight aborts with ETIMEDOUT after ${secs}s"

read -r verdict secs < <(run_stall no write 8 iOA)
[ "$verdict" = alive ] ||
    fail "write negative control ended with '$verdict $secs'; the stall check proves nothing"
ok "negative control (write): without the program the stall is still pending after ${secs}s"

read -r verdict secs < <(run_stall yes idle 15 iOA)
[ "$verdict" = ETIMEDOUT ] || fail "idle dead connection ended with '$verdict $secs', want ETIMEDOUT"
awk -v s="$secs" -v t=$TIMEOUT_MS 'BEGIN { exit !(s * 1000 >= t * 0.8 && s * 1000 <= t + 3000) }' ||
    fail "idle dead connection aborted after ${secs}s, want about $((TIMEOUT_MS / 1000))s"
ok "idle dead iOA connection (no data sent) aborts with ETIMEDOUT via keepalive after ${secs}s"

read -r verdict secs < <(run_stall no idle 6 iOA)
[ "$verdict" = alive ] ||
    fail "idle negative control ended with '$verdict $secs'; the idle keepalive check proves nothing"
ok "negative control (idle): without the program the dead socket stays alive after ${secs}s"

read -r verdict secs < <(run_stall yes write 6 SmartGateAgent)
[ "$verdict" = alive ] ||
    fail "SmartGateAgent stalled connection ended with '$verdict $secs', want alive (not bounded by BPF)"
ok "SmartGateAgent connection stays alive past BPF timeout (${secs}s) even with BPFProgram= attached"

read -r verdict secs < <(run_stall yes go-probe-loss 10 iOA)
[ "$verdict" = ETIMEDOUT ] ||
    fail "go-probe-loss control (iOA) ended with '$verdict $secs', want ETIMEDOUT"
ok "negative control (go-probe-loss): non-excluded comm with Go keepalive dies with ETIMEDOUT after one lost probe (${secs}s)"

read -r verdict secs < <(run_stall yes go-probe-loss 10 SmartGateAgent)
[ "$verdict" = ok ] ||
    fail "SmartGateAgent single keepalive probe loss ended with '$verdict $secs', want ok"
ok "SmartGateAgent survives a single lost Go keepalive probe past idle+intvl (${secs}s)"

# --- 7. mutation checks ---------------------------------------------------------------------------
# Each mutant must be rejected by the assertions above, or they prove less than they claim. Runs only
# for the real source, never recursively for a mutant.
[ "$SRC" = "$(realpath "$ROOT/network/ioa-sockops.bpf.c")" ] || exit 0
mutate() {  # mutate <name> <sed-expression>
    sed "$2" "$SRC" >"$WORK/mutant-$1.c"
    cmp -s "$SRC" "$WORK/mutant-$1.c" && fail "mutant $1 did not change the source"
    if bash "$0" "$WORK/mutant-$1.c" >/dev/null 2>&1; then
        fail "mutant $1 survived"
    fi
}
mutate no-loopback 's/ \&\& !is_loopback(skops)/ \&\& (is_loopback(skops) || 1)/'
mutate no-smartgate-skip 's/ \&\& !is_smartgate_agent()/ \&\& (is_smartgate_agent() || 1)/'
mutate short-smartgate-prefix 's/for (int i = 0; i < 14; i++)/for (int i = 0; i < 13; i++)/'
mutate exact-smartgate-only 's/for (int i = 0; i < 14; i++)/for (int i = 0; i < 15; i++)/'
mutate wrong-op 's/BPF_SOCK_OPS_TCP_CONNECT_CB/BPF_SOCK_OPS_PASSIVE_ESTABLISHED_CB/'
mutate only-127001 's/(bpf_ntohl(skops->remote_ip4) >> 24) == 127/skops->remote_ip4 == bpf_htonl(0x7f000001)/'
mutate v6-loopback 's|return 1;  // ::1|return 0;  // ::1|'
mutate mapped-loopback 's|>> 24) == 127;  // ::ffff|>> 24) == 10;  // ::ffff|'
mutate zero-timeout 's/int timeout = IOA_USER_TIMEOUT_MS;/int timeout = 0;/'
mutate no-keepalive 's/int keepalive = 1;/int keepalive = 0;/'
mutate long-keepidle 's/int keepidle = IOA_KEEPIDLE_S;/int keepidle = 120;/'
mutate long-keepintvl 's/int keepintvl = IOA_KEEPINTVL_S;/int keepintvl = 60;/'
mutate long-keepcnt 's/int keepcnt = IOA_KEEPCNT;/int keepcnt = 9;/'
ok 'mutation checks: every mutant of the program is rejected'
