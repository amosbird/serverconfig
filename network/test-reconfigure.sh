#!/usr/bin/env bash
# Fault injection for network-reconfigure, inside a network namespace.
#
#     sudo bash network/test-reconfigure.sh
#
# Nothing here touches the live routing table. Everything the script would
# change — rules, tables, iptables — is namespaced, so a test that breaks the
# network breaks only the namespace.
#
# This exists because the alternative was tried: injecting faults on the live
# machine and trusting the script to repair them. That is circular — if the
# script can repair it the test proves nothing, and if it cannot the machine
# goes offline. It went offline three times before this file existed.
#
# The script under test is copied verbatim, with only its *external* couplings
# stubbed: networkctl, systemctl, tailscale, dig, and the paths under /etc and
# /var. No routing logic is replaced, so what passes here is what runs.
set -uo pipefail

# Re-exec into a network namespace, building the stubbed copy *first*, as the
# invoking user. `unshare -r` maps the caller to nobody inside the namespace, so
# anything that has to read the repo or write /tmp must happen out here — a
# build that fails in there fails silently and the test then re-runs whatever
# copy was left over, reporting a pass for code that was never exercised.
# The checkout this file lives in, so a worktree tests its own script and not the main checkout.
REPO=$(cd "$(dirname "$(readlink -f "$0")")/.." && pwd)
SCRIPT=""   # set once $WORK exists
# Named, not numbered: `ip rule show` prints the name from rt_tables, so a
# numeric comparison here would never match what the kernel reports back.
UNDERLAY_TABLE="underlay"
CN_TABLE="cn"
CN_STAGE_TABLE="cn_stage"
pass=0; fail=0

ok()   { printf '  \033[32mOK\033[0m   %s\n' "$*"; pass=$((pass+1)); }
bad()  { printf '  \033[31mFAIL\033[0m %s\n' "$*"; fail=$((fail+1)); }
head_() { printf '\n\033[1m%s\033[0m\n' "$*"; }

# A namespace that looks enough like the real machine for the script to run:
# a "physical" link with a gateway, a DHCP-style resolver, and tunnel-owner sentinels.
OFFICE_RESOLVERS='10.76.9.15 21.7.193.132 21.7.193.156'

office_lease() {
    printf '   3 router %s\n' "${1:-10.76.76.193}"
    printf '   6 domain name server 21.7.193.132\n'
    printf '                        21.7.193.156\n'
    printf '                        10.76.9.15\n'
}

# The two verdicts the wired link is judged on, each a file so a test can change the network's mind
# between runs: the supplicant's authorization state and whether the gateway reaches the internet.
supplicant_says() { printf 'suppPortStatus=%s\n' "$1" > "$WORK/supp-status"; }
probe_verdict()   { printf '%s\n' "$1" > "$WORK/probe-verdict"; }

# The domains the shipped base config hands to iOA's tunnel resolver. Read from that config rather
# than listed, so the assertions cover whatever it says today.
tunnel_resolver_domains() {
    sed -n 's|^nameserver /\([^/]*\)/ioa$|\1|p' "$WORK/smartdns-base.conf"
}

# Reading ngnclient's state is fine; changing it is not. A restart stops iOA.bin, takes SmartGateAgent
# and the tunnel with it, and leaves the user at a login prompt.
ngnclient_disruptions() {
    grep -Ec '(^|[[:space:]])(try-restart|restart|start|stop|kill|reload)[[:space:]]+ngnclient' \
        "$WORK/systemctl-calls" 2>/dev/null || true
}

write_tool_stubs() {
    cat >"$WORK/wpa_cli" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$(dirname "$0")/wpa_cli-calls"
cat "$(dirname "$0")/supp-status" 2>/dev/null
EOF
    cat >"$WORK/probe" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$(dirname "$0")/probe-calls"
exit "$(cat "$(dirname "$0")/probe-verdict" 2>/dev/null || echo 1)"
EOF
    # `dig` turns a name in the declared link-local list into an address, and the shipped
    # stub in the built script returns failure unconditionally. A hotel's own resolver is
    # the only server that can answer for a link-local name and it is the one the lease
    # names, so this answers the two portal names and nothing else — an unresolvable entry
    # must yield no pin rather than a wrong one. The two names take different paths through
    # the reconciler: portal.hotel.test comes from the declared file, login.hotel.test from
    # the lease's RFC 8910 option, and neither is reachable through the other.
    #
    # The physical A-record resolver stub replaces scripts/network-resolve-a inside the
    # sandbox. It logs every invocation so the assertions below verify that queries carry the
    # three-part physical pin (--source, --interface, --mark) rather than relying on source
    # binding alone.
    cat >"$WORK/resolver" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$(dirname "$0")/resolver-calls"
[ -e "$(dirname "$0")/resolver-unreachable" ] && exit 2
host=''
while [ "$#" -gt 0 ]; do
    case $1 in
        --name) host=${2:-}; shift 2 ;;
        --server|--source|--interface|--mark|--timeout|--port) shift 2 ;;
        *) shift ;;
    esac
done
[ -e "$(dirname "$0")/resolver-no-answer" ] && exit 1
case $host in
    portal.hotel.test) printf '198.51.100.9\n'; exit 0 ;;
    login.hotel.test)  printf '198.51.100.11\n'; exit 0 ;;
    portal.atour.test) printf '198.51.100.12\n'; exit 0 ;;
    *) exit 1 ;;
esac
EOF
    # The desktop notification is a stub that only records being asked. Whether a daemon actually
    # displays it is dunst's business; what this fixture checks is that reconciliation offers it on a
    # gated link and stays quiet on an open one.
    cat >"$WORK/portal-notify" <<'EOF'
#!/usr/bin/env bash
printf 'notify\n' >>"$(dirname "$0")/portal-notify-calls"
EOF
    chmod 755 "$WORK/wpa_cli" "$WORK/probe" "$WORK/resolver" "$WORK/portal-notify"
}

setup() {
    ip link add wlan0 type dummy
    ip link set wlan0 up
    ip addr add 10.36.48.162/20 dev wlan0
    # Model gateways exposed both as a host scope-link route and as the default gateway.
    ip route add 10.36.48.1/32 dev wlan0 scope link
    ip route add default via 10.36.48.1 dev wlan0
    ip link add enp1s0 type veth peer name wired-peer
    ip link set wired-peer up
    ip link set enp1s0 up
    ip addr add 10.76.76.210/26 dev enp1s0
    ip link add tun0 type dummy
    ip link set tun0 up
    ip addr add 192.168.255.10/24 dev tun0
    ip link add owner0 type dummy
    ip link set owner0 up
    ip route add default via 192.168.255.1 dev tun0 table 400
    ip route add default dev owner0 table 20
    ip route add default dev owner0 table 230
    ip route add blackhole 203.0.113.0/24 table 102
    ip route add default dev tun0 table 52
    ip route add blackhole 198.18.0.0/15 table 52
    ip rule add fwmark 0xa38 lookup 20 pref 490
    ip rule add fwmark 0x80000/0xff0000 lookup main pref 5210
    ip rule add lookup 52 pref 5270
}

# The script is driven with its own helpers stubbed where they would reach
# outside the namespace: DNS, tailscale, smartdns, the routefile.
run_script() {
    FORCE="${1:-0}" NSTEST=1 NETWORK_RECONFIGURE_LOCKED=1 \
        WPA_CLI_OVERRIDE="$WORK/wpa_cli" PROBE_OVERRIDE="$WORK/probe" \
        PORTAL_NOTIFY_OVERRIDE="$WORK/portal-notify" PORTAL_NOTIFY_GUI="${PORTAL_NOTIFY_GUI-}" \
        bash "$SCRIPT" wlan0 2>&1 |
        grep -vE '^\+'
    local rc=${PIPESTATUS[0]}
    return "$rc"
}

# Run only for status when output is irrelevant. A run that aborts leaves the
# reset done and the rules half-built, so "did it come back clean" is distinct
# from "are the rules right" and needs its own check.
run_status() {
    FORCE="${1:-0}" NSTEST=1 NETWORK_RECONFIGURE_LOCKED=1 \
        WPA_CLI_OVERRIDE="$WORK/wpa_cli" PROBE_OVERRIDE="$WORK/probe" \
        bash "$SCRIPT" wlan0 >/dev/null 2>&1
    echo $?
}

# Move the namespace onto a different AP: new subnet, new gateway, and new
# resolvers. No RFC 8910 portal is advertised, so the public resolvers must not
# acquire a physical-route exception that bypasses the selected exit node.
roam_to() {
    local subnet="$1" gw="$2" dns1="$3" dns2="$4"
    ip addr flush dev wlan0
    ip addr add "$subnet" dev wlan0
    ip route replace default via "$gw" dev wlan0
    printf '   6 domain name server %s\n                        %s\n' \
        "$dns1" "$dns2" > "$WORK/lease"
}

band() { ip -4 rule show pref "$1" 2>/dev/null | sed 's/^[0-9]*:[[:space:]]*//' | sort; }
count() { ip -4 rule show pref "$1" 2>/dev/null | wc -l; }
routes() { ip route show table "$1" 2>/dev/null | wc -l; }
cn_entries() {
    ipset save cn_direct 2>/dev/null |
        awk '$1 == "add" {print $3 ($4 == "nomatch" ? " nomatch" : "")}' | sort
}
cn_contains() { ipset test cn_direct "$1" >/dev/null 2>&1; }

snapshot_owner_state() {
    local table pref
    for table in 20 230 52 400; do
        printf 'table %s|' "$table"
        ip route show table "$table" | sort | paste -sd';' -
    done
    for pref in 490 5210 5270; do
        printf 'pref %s|' "$pref"
        band "$pref" | paste -sd';' -
    done
}

snapshot_policy_state() {
    ip -4 rule show
    iptables-save
}

write_rt_tables() {
    awk '$1 ~ /^#/ || ($1 != 101 && $1 != 400 && $2 != "cn" && $2 != "ioa" && $2 != "cn_stage")' \
        /etc/iproute2/rt_tables > "$WORK/rt_tables"
    printf '%s\n' "$@" >> "$WORK/rt_tables"
}

check_fixed_table_conflict() {
    local name=$1 owner_before policy_before rt_tables_before rc
    shift
    write_rt_tables "$@"
    owner_before=$(snapshot_owner_state)
    policy_before=$(snapshot_policy_state)
    rt_tables_before=$(cat "$WORK/rt_tables")
    rc=$(run_status 1)
    [ "$rc" -ne 0 ] \
        && ok "$name fails closed" || bad "$name exited zero"
    [ "$(snapshot_owner_state)" = "$owner_before" ] &&
        [ "$(snapshot_policy_state)" = "$policy_before" ] &&
        [ "$(cat "$WORK/rt_tables")" = "$rt_tables_before" ] \
        && ok "$name preserves routing tables, rules, and iptables" \
        || bad "$name mutated routing tables, rules, or iptables"
}

snapshot_marking() {
    iptables -t mangle -S OUTPUT | grep -- '-j NETMODE_IOA' || true
    iptables -t mangle -S NETMODE_IOA 2>/dev/null || true
}

full_width_fwmark_rule() {
    local pref=$1 mark=$2 table=$3
    band "$pref" | grep -Eq \
        "^from all fwmark $mark(/0xffffffff)? lookup $table$"
}

route_table() {
    local args=() output rc table
    [ -n "${2:-}" ] && read -r -a args <<<"$2"
    output=$(ip route get "$1" "${args[@]}" 2>&1)
    rc=$?
    if [ "$rc" -ne 0 ]; then
        printf 'ERROR: ip route get %s failed (%s): %s\n' "$1" "$rc" "$output" >&2
        return "$rc"
    fi
    table=$(awk '{for (i=1; i<=NF; i++) if ($i == "table") {print $(i+1); exit}}' \
        <<<"$output")
    printf '%s\n' "${table:-main}"
}

# Build the stubbed copy from the real script, so the test can never drift from
# what is deployed. Every rewrite is deliberately one-for-one: if production
# moves or duplicates an external path, the harness must fail closed rather
# than execute an incompletely isolated copy.
build_under_test() {
    python3 - "$REPO/scripts/network-reconfigure" "$WORK" <<'EOF'
import sys
src = open(sys.argv[1]).read()
work = sys.argv[2]

def replace_once(old, new):
    count = src.count(old)
    if count != 1:
        raise SystemExit("expected exactly one occurrence of %r, found %d" % (old, count))
    return src.replace(old, new)

stub = """
networkctl() {
    if [ "${1:-}" = dhcp-lease ] && [[ "${2:-}" == enp* ]]; then
        cat WORKDIR/wired-lease
    else
        cat WORKDIR/lease
    fi
}
systemctl()  {
    printf '%s\n' "$*" >> WORKDIR/systemctl-calls
    printf 'systemctl:%s\n' "$*" >> WORKDIR/event-order
    return 0
}
tailscale()  { return 1; }
logger()     { printf '%s\n' "$*" >> WORKDIR/logger; return 0; }
dig()        { return 9; }
iw() {
    if [ -r WORKDIR/iw-link ]; then
        cat WORKDIR/iw-link
        return 0
    fi
    return 1
}
# The captive-portal discovery probe. The fixture answers like an open network unless
# WORKDIR/portal-redirect names a hostname, which is how a gated link is simulated without
# a real intercepting device.
# The discovery probe: `curl -L ... -w '%{http_code} %{url_effective}'`. `portal-redirect` holds the
# URL a gated link lands on; without it the link answers every canary as itself, which is how an open
# network looks and must produce no pin. `portal-gateway-page` holds the page served at that landing
# URL, which is where a network whose redirect leads to its own on-link address keeps its hostname.
# `portal-unreachable` makes a canary report `000`, which is what every endpoint looks like before a
# freshly associated link has come up — and must not be read as "not gated".
curl() {
    local redirect='WORKDIR/portal-redirect' url='' landing code=204
    printf '%s\n' "$*" >> WORKDIR/curl-calls
    printf 'curl:%s\n' "$*" >> WORKDIR/event-order
    case "$*" in
        *captive+json*)
            if [ -r 'WORKDIR/portal-api-json' ]; then
                cat 'WORKDIR/portal-api-json'
            fi
            return 0
            ;;
        *url_effective*)
            if [ -r 'WORKDIR/portal-unreachable' ] && {
                    [ -r 'WORKDIR/portal-all-unreachable' ] ||
                        case "$*" in *hicloud*) true ;; *) false ;; esac
                }; then
                # The first canary only: this is what Atour looked like on 2026-10-01, where the
                # probe that had come up was the second one.
                code=000
                for url in "$@"; do
                    case $url in http*) landing=$url ;; esac
                done
            elif [ -r "$redirect" ]; then
                landing=$(cat "$redirect")
            else
                # Not gated: land back on the URL that was asked for.
                for url in "$@"; do
                    case $url in http*) landing=$url ;; esac
                done
            fi
            printf '%s %s' "$code" "$landing"
            return 0
            ;;
    esac
    if [ -r 'WORKDIR/portal-gateway-page' ]; then
        cat 'WORKDIR/portal-gateway-page'
    else
        printf 'HTTP/1.1 204 No Content\r\n\r\n'
    fi
}
ip() {
    local batch
    printf '%s\n' "$*" >> WORKDIR/ip-calls
    if [ "${1:-}" = -batch ]; then
        if [ "${2:--}" = - ]; then
            batch=$(cat)
            printf '%s\n' "$batch" >> WORKDIR/ip-batch-commands
            command ip "$@" <<<"$batch"
            return
        fi
        cat "$2" >> WORKDIR/ip-batch-commands
    fi
    command ip "$@"
}
iptables() {
    if [ "${FAIL_NEXT_MARK:-0}" = 1 ] && [ " $* " = " -t mangle -A NETMODE_IOA_NEXT -m set --match-set ioa dst -j MARK --set-xmark 0x1/0xffffffff " ]; then
        return 42
    fi
    local rc
    command iptables "$@"
    rc=$?
    if [ "$rc" -eq 0 ] && [ "${AUDIT_CN_NAT_GAP:-0}" = 1 ] &&
       [[ " $* " == *" -t nat "* ]] && [[ " $* " == *" POSTROUTING "* ]]; then
        if [ "$(command iptables -t nat -S POSTROUTING 2>/dev/null |
            grep -Ec -- '--mark 0x2(/0xffffffff)? -j MASQUERADE$')" -eq 0 ]; then
            : > "${NAT_GAP_FILE:?}"
        fi
    fi
    return "$rc"
}
iptables-restore() {
    local rules before after rc
    rules=$(cat)
    if [ "${FAIL_MARK_RESTORE:-0}" = 1 ]; then
        before=$(iptables-save -t mangle)
        rules=${rules/COMMIT/-A NETMODE_IOA_MISSING -j ACCEPT$'\n'COMMIT}
        set +e
        command iptables-restore "$@" <<<"$rules" 2>/dev/null
        rc=$?
        set -e
        after=$(iptables-save -t mangle)
        [ "$before" = "$after" ] && : > WORKDIR/failed-restore-was-atomic
        return "${rc:-1}"
    fi
    command iptables-restore "$@" <<<"$rules"
}
STATE_FILE_OVERRIDE=WORKDIR/last-applied
CN_STATE_FILE_OVERRIDE=WORKDIR/cn-last-applied
CACHE_DIR_OVERRIDE=WORKDIR/cache
IOA_ENV_STATE_OVERRIDE=WORKDIR/ioa-environment
IOA_NETNS_HELPER_OVERRIDE=WORKDIR/ioa-netns-helper
IOA_NETNS_NOTIFY_STATE_OVERRIDE=WORKDIR/ioa-netns-uplink
UPLINK_STATE_OVERRIDE=WORKDIR/physical-uplink
UPLINK_LOCALITY_STATE_OVERRIDE=WORKDIR/uplink-locality
UPLINK_IP_PROBE_OVERRIDE=WORKDIR/uplink-ip-probe
# The URL a captive portal redirected to. Recorded so scripts/portal-login can open the page
# that can actually authenticate this station, rather than the health check its bare host
# serves.
PORTAL_URL_STATE_OVERRIDE=WORKDIR/portal-url
# Records whether the desktop notification was offered. A stub binary, so the fixture asserts the
# call rather than depending on a notification daemon being present.
PORTAL_NOTIFY_OVERRIDE=WORKDIR/portal-notify
RT_TABLES_OVERRIDE=WORKDIR/rt_tables
TMPDIR_OVERRIDE=WORKDIR/tmp
"""
marker = 'IFACE="${1:-}"'
if src.count(marker) != 1:
    raise SystemExit("expected exactly one stub insertion marker, found %d" % src.count(marker))
i = src.index(marker)
src = src[:i] + stub.replace('WORKDIR', work) + src[i:]
for old, new in [
    ('exec flock -w 60 /run/lock/network-reconfigure.lock "$0" "$@"',
     'exec flock -w 60 "%s/reconf.lock" "$0" "$@"' % work),
    ('CACHE_DIR="/var/lib/network-reconfigure"',
     'CACHE_DIR="${CACHE_DIR_OVERRIDE:-/var/lib/network-reconfigure}"'),
    ('STATE_FILE="$CACHE_DIR/last-applied"',
     'STATE_FILE="${STATE_FILE_OVERRIDE:-$CACHE_DIR/last-applied}"'),
    ('CN_STATE_FILE="$CACHE_DIR/cn-last-applied"',
     'CN_STATE_FILE="${CN_STATE_FILE_OVERRIDE:-$CACHE_DIR/cn-last-applied}"'),
    ('ROUTEFILE="/home/amos/.routefile"', 'ROUTEFILE="%s/routefile"' % work),
    ('CN_EXCLUDE_FILE="/home/amos/git/serverconfig/network/cn-exclude.conf"',
     'CN_EXCLUDE_FILE="%s/cn-exclude.conf"' % work),
    ('DIRECT_FILE="${DIRECT_FILE_OVERRIDE:-/home/amos/git/serverconfig/network/direct.conf}"',
     'DIRECT_FILE="%s/direct.conf"' % work),
    ('LINK_LOCAL_CACHE="${LINK_LOCAL_CACHE_OVERRIDE:-/var/lib/network-reconfigure/link-local-resolved}"',
     'LINK_LOCAL_CACHE="%s/link-local-resolved"' % work),
    ('RESOLVER="${RESOLVER_OVERRIDE:-/home/amos/scripts/network-resolve-a}"',
     'RESOLVER="%s/resolver"' % work),
    # OFFICE_SRC points at a *copy* of the shipped fragment rather than a hand-written stub. The stub
    # is what let the intranet bootstrap override slip in: it never had those lines, so the assertion
    # that forbids them passed while the shipped file broke iOA login. The copy is needed because
    # `unshare -r` runs the namespace as nobody, which cannot read anything under /home/amos.
    ('OFFICE_SRC="/home/amos/git/serverconfig/network/smartdns/office.conf"',
     'OFFICE_SRC="%s/office.conf"' % work),
    ('OFFICE_DST="/etc/smartdns/office.conf"', 'OFFICE_DST="%s/office-dst.conf"' % work),
    ('SMARTDNS_BASE="/etc/smartdns/smartdns.conf"',
     'SMARTDNS_BASE="%s/smartdns-base.conf"' % work),
    ('IOA_RESOLVERS_DST="/etc/smartdns/ioa-resolvers.conf"',
     'IOA_RESOLVERS_DST="%s/ioa-resolvers.conf"' % work),
    ('INTRANET_RESOLVER_CACHE="/var/lib/network-reconfigure/intranet-resolvers"',
     'INTRANET_RESOLVER_CACHE="%s/intranet-resolvers"' % work),
    ('write_if_changed /etc/smartdns/dhcp-dns.conf ' + '\\' + '\n',
     'write_if_changed %s/dhcp-dns.conf ' % work + '\\' + '\n'),
    ('write_if_changed /etc/smartdns/dhcp-dns.conf "# No captive portal DNS"',
     'write_if_changed %s/dhcp-dns.conf "# No captive portal DNS"' % work),
]:
    src = replace_once(old, new)
open(work + '/nr-under-test', 'w').write(src)
EOF
    # `python3 ... <<EOF` is the last command only by accident; make the failure
    # explicit. A build that fails silently is how this harness once reported
    # twelve passes for a script whose delete path had been removed.
    [ -s "$WORK/nr-under-test" ] || return 1
    install -d -m 777 "$WORK/tmp"
    chmod 755 "$WORK/nr-under-test"
    write_rt_tables '19 wired_underlay' '102 kwai'
    # Same shape as the real ~/.routefile: `ip -batch` commands, not bare route
    # specs. The earlier fixture omitted the `route add` verb, so every batch
    # was rejected and the cn table was never created — and no test noticed,
    # because none of them looked at the cn table.
    printf 'route add 1.0.1.0/24 via GATEWAY table cn\n'  > "$WORK/routefile"
    printf 'route add 1.0.2.0/23 via GATEWAY table cn\n' >> "$WORK/routefile"
    printf 'route add 10.20.0.0/16 via GATEWAY table cn\n' >> "$WORK/routefile"
    printf 'route add 100.12.34.0/24 via GATEWAY table cn\n' >> "$WORK/routefile"
    printf '# Explicit CN bypasses\n193.112.78.32/32\n' > "$WORK/cn-exclude.conf"
    # The declared link-local set. Both forms are present because they take different
    # paths through the reconciler: an address is used as written, a hostname is
    # resolved through the DHCP-lease resolver.
    printf '# test direct list\nportal.hotel.test  # the portal\n203.0.113.7\n' > "$WORK/direct.conf"
    # The lease is a file so a test can hand out a different resolver, which is
    # what a roam onto another AP actually does. Two servers on a continuation
    # line, because that wrapping is what the awk state machine exists for.
    printf '   6 domain name server 202.152.254.230\n                        202.152.254.65\n 114 captive portal     https://login.hotel.test/api\n' \
        > "$WORK/lease"
    # The office resolvers arrive in the wired lease, like they do in the real one, so the office
    # fragment and its pins follow whichever site the laptop is plugged into.
    office_lease > "$WORK/wired-lease"
    # Start as the authorized office port whose gateway has no way out, which is what the real one is.
    supplicant_says Authorized
    probe_verdict 1
    chmod 644 "$WORK"/*
    write_tool_stubs
    chmod 777 "$WORK/tmp"
    chmod 755 "$WORK/nr-under-test"
}

main() {
    setup
    local owner_before route_error route_rc table pref
    owner_before=$(snapshot_owner_state)

    for table in 20 230 52 400; do
        if grep -Eq "^table $table\|.+" <<<"$owner_before"; then
            ok "owner snapshot includes table $table"
        else
            bad "owner snapshot omitted or emptied table $table"
        fi
    done
    for pref in 490 5210 5270; do
        if grep -Eq "^pref $pref\|.+" <<<"$owner_before"; then
            ok "owner snapshot includes pref $pref"
        else
            bad "owner snapshot omitted or emptied pref $pref"
        fi
    done

    head_ "fixed routing table registration conflicts"
    check_fixed_table_conflict 'table 400 bound to foreign name' \
        '400 foreign' '102 kwai'
    local duplicate_owner_before duplicate_rc
    write_rt_tables '101 cn' '400 ioa' '400 ioa' '102 kwai'
    duplicate_owner_before=$(snapshot_owner_state)
    duplicate_rc=$(run_status 1)
    if [ "$duplicate_rc" -eq 0 ] &&
       [ "$(awk '$1 == 400 && $2 == "ioa" {count++} END {print count + 0}' \
           "$WORK/rt_tables")" -eq 1 ] &&
       [ "$(awk '$2 == "cn" || $2 == "cn_stage" {count++} END {print count + 0}' \
           "$WORK/rt_tables")" -eq 0 ]; then
        ok "duplicate exact ioa mapping is normalized"
    else
        bad "duplicate exact ioa mapping was not normalized (rc=$duplicate_rc)"
    fi
    [ "$(snapshot_owner_state)" = "$duplicate_owner_before" ] \
        && ok "duplicate ioa normalization preserves tunnel-owner state" \
        || bad "duplicate ioa normalization mutated tunnel-owner state"

    local fixed_owner_before fixed_rc
    write_rt_tables '19 wired_underlay' '102 kwai'
    fixed_owner_before=$(snapshot_owner_state)
    fixed_rc=$(run_status 1)
    if [ "$fixed_rc" -eq 0 ] &&
       [ "$(awk '$1 == 101 && $2 == "cn" {count++} END {print count + 0}' "$WORK/rt_tables")" -eq 0 ] &&
       [ "$(awk '$2 == "cn_stage" {count++} END {print count + 0}' "$WORK/rt_tables")" -eq 0 ] &&
       [ "$(awk '$1 == 400 && $2 == "ioa" {count++} END {print count + 0}' "$WORK/rt_tables")" -eq 1 ]; then
        ok "unused fixed table IDs register once and leave retired CN tables unregistered"
    else
        bad "normal fixed table registration failed (rc=$fixed_rc)"
    fi
    [ "$(snapshot_owner_state)" = "$fixed_owner_before" ] \
        && ok "fixed table registration preserves SmartGateAgent table 400 contents" \
        || bad "fixed table registration changed SmartGateAgent table 400 contents"

    head_ "wired underlay advertisement"
    ipset create ioa_intranet hash:net
    ipset add ioa_intranet 9.0.0.0/8
    run_script 1 >/dev/null
    if ipset list ioa_intranet >/dev/null 2>&1; then
        bad "retired ioa_intranet set survives reconciliation"
    else
        ok "reconciliation removes the retired ioa_intranet set"
    fi
    if ip route show table 19 | sed -E 's/[[:space:]]+$//' | grep -Fqx \
            'default via 10.76.76.193 dev enp1s0 onlink'; then
        ok "wired DHCP gateway is advertised in table 19"
    else
        bad "table 19 does not contain the wired DHCP gateway: $(ip route show table 19)"
    fi
    # Recorded, not acted on. Restarting ngnclient logs the user out of iOA and drops the tunnel, and
    # iOA refetches its scene by itself every five minutes and on every network change.
    if [ "$(cat "$WORK/ioa-environment")" = office ] &&
       [ "$(ngnclient_disruptions)" -eq 0 ]; then
        ok "entering office records the edge without touching iOA"
    else
        bad "office entry disturbed iOA $(ngnclient_disruptions) times"
    fi
    if [ "$(route_table 10.30.1.1)" = ioa ]; then
        ok "authorized office keeps business payload tunneled"
    else
        bad "authorized office routed business payload elsewhere: $(route_table 10.30.1.1)"
    fi
    for mapping in \
        'nameserver /smartgate.oa.tencent.com/office' \
        'nameserver /sgw.woa.com/office' \
        'nameserver /ioa.tencent.com/office' \
        'nameserver /woa.com/office'
    do
        if grep -Fqx "$mapping" "$WORK/office-dst.conf"; then
            ok "office DNS selects internal bootstrap: $mapping"
        else
            bad "office DNS omitted internal bootstrap: $mapping"
        fi
    done
    # iOA starts its DNS server only in the EXTRA and OVERSEA scenes, so on this LAN the `ioa` group
    # has no upstream and every domain pointed at it resolves nowhere. The office fragment has to
    # claim all of them, derived from the base config: a hand-kept list is what left
    # mirrors.tencent.com and eight others dead from an office desk on 2026-09-21.
    local domain tunnel_domains=0 unclaimed=''
    while read -r domain; do
        tunnel_domains=$((tunnel_domains + 1))
        grep -Fqx "nameserver /$domain/office" "$WORK/office-dst.conf" ||
            unclaimed="$unclaimed $domain"
    done < <(tunnel_resolver_domains)
    if [ "$tunnel_domains" -gt 0 ] && [ -z "$unclaimed" ]; then
        ok "office DNS claims all $tunnel_domains base tunnel-resolver domains"
    else
        bad "office DNS leaves tunnel-resolver domains unresolvable:${unclaimed:- none found}"
    fi
    # iOA's own resolver NXDOMAINs every name outside its forward policy, so the group needs a real
    # intranet resolver. Learn it here, from the lease, while there is a lease to learn it from — but
    # only the addresses policy routes into the tunnel. This lease also advertises 21.7.x, which lands
    # on Tailscale off the office LAN and would send intranet DNS out of the exit node. No -interface:
    # tun0 is in the ioa namespace, and binding to it there would fail on the host.
    local learned=1
    if ! grep -Fqx 'server 10.76.9.15 -group ioa -exclude-default-group' \
            "$WORK/ioa-resolvers.conf" 2>/dev/null ||
       grep -Fq -- '-interface' "$WORK/ioa-resolvers.conf"; then
        learned=0
    fi
    if grep -Eq '^server 21\.' "$WORK/ioa-resolvers.conf" 2>/dev/null ||
       grep -Eq '^21\.' "$WORK/intranet-resolvers" 2>/dev/null; then
        learned=0
    fi
    if [ "$learned" -eq 1 ]; then
        ok "the office lease teaches the IOA group only tunnel-reachable resolvers"
    else
        bad "learned resolvers are wrong: $(cat "$WORK/ioa-resolvers.conf" 2>/dev/null)"
    fi
    # A pin to main is worthless while main has no route to the resolver: this link deliberately
    # contributes no default route, so each resolver needs its own way through the wired gateway.
    for resolver in $OFFICE_RESOLVERS; do
        if ip -4 route show table main dev enp1s0 | grep -Fq "$resolver via 10.76.76.193"; then
            ok "office resolver $resolver reaches main through the wired gateway"
        else
            bad "office resolver $resolver has no route through the wired gateway"
        fi
        if grep -Fqx "server $resolver -group office -exclude-default-group" \
                "$WORK/office-dst.conf"; then
            ok "office DNS adopts lease resolver $resolver"
        else
            bad "office DNS omits lease resolver $resolver"
        fi
    done
    # Another site hands out other resolvers; last site's host routes must not survive the move.
    printf '   3 router 10.76.76.193\n   6 domain name server 10.76.9.15\n' > "$WORK/wired-lease"
    run_script 1 >/dev/null
    if ip -4 route show table main dev enp1s0 | grep -Fq '21.7.193.132 via'; then
        bad "resolver from the previous site survived the lease change"
    else
        ok "resolver from the previous site is withdrawn on a lease change"
    fi
    office_lease > "$WORK/wired-lease"
    run_script 1 >/dev/null

    head_ "the office LAN is the link that authenticated us"
    # A port that hands out a lease but refuses to authorize us is not the office LAN, however much
    # its lease looks like one. This is the state the real port was in on 2026-09-20, and calling it
    # the office LAN is what pointed iOA's bootstrap at an address it could not reach.
    supplicant_says Unauthorized
    run_script 1 >/dev/null
    if grep -Fq 'Not on the office LAN' "$WORK/office-dst.conf"; then
        ok "an unauthorized port is not treated as the office LAN"
    else
        bad "an unauthorized port was treated as the office LAN"
    fi
    if [ -z "$(ip route show table 19)" ]; then
        ok "an unauthorized port gets no underlay advertisement"
    else
        bad "an unauthorized port was advertised in table 19: $(ip route show table 19)"
    fi
    # The exit edge is where the restart did real damage: unplugging on 2026-09-21 killed a tunnel that
    # had already picked up the EXTRA scene, and the session did not survive the service restart.
    if [ "$(cat "$WORK/ioa-environment")" = external ] &&
       [ "$(ngnclient_disruptions)" -eq 0 ]; then
        ok "leaving office records the edge without dropping the tunnel"
    else
        bad "office exit disturbed iOA $(ngnclient_disruptions) times"
    fi
    for mapping in \
        'nameserver /smartgate.oa.tencent.com/office' \
        'nameserver /sgw.woa.com/office' \
        'nameserver /ioa.tencent.com/office' \
        'nameserver /woa.com/office'
    do
        if grep -Fqx "$mapping" "$WORK/office-dst.conf"; then
            bad "unauthorized wired retained internal bootstrap: $mapping"
        fi
    done
    # Off the office LAN those domains belong back on the tunnel resolver, which is exactly where
    # iOA does run its DNS server. Retaining the overrides would point them at resolvers that the
    # laptop can no longer reach.
    while read -r domain; do
        if grep -Fqx "nameserver /$domain/office" "$WORK/office-dst.conf"; then
            bad "unauthorized wired retained tunnel-resolver override: $domain"
        fi
    done < <(tunnel_resolver_domains)
    # The learned resolvers are the half that must survive leaving: iOA proxies them through the
    # tunnel, and they are the only upstream that answers names outside iOA's own forward policy.
    local kept=1
    grep -Fqx 'server 10.76.9.15 -group ioa -exclude-default-group' \
        "$WORK/ioa-resolvers.conf" 2>/dev/null || kept=0
    if [ "$kept" -eq 1 ]; then
        ok "learned intranet resolvers stay available off the office LAN"
    else
        bad "leaving office discarded the learned intranet resolvers"
    fi
    for resolver in $OFFICE_RESOLVERS; do
        if band 1000 | grep -Fq "to $resolver lookup main"; then
            bad "an unauthorized port retained office resolver pin $resolver"
        fi
    done
    # A link with no supplicant at all — a tether, a hotel port — fails for the same reason.
    rm -f "$WORK/supp-status"
    run_script 1 >/dev/null
    if grep -Fq 'Not on the office LAN' "$WORK/office-dst.conf"; then
        ok "a link with no supplicant is not treated as the office LAN"
    else
        bad "a link with no supplicant was treated as the office LAN"
    fi
    [ "$(ngnclient_disruptions)" -eq 0 ] \
        && ok "no reconciliation so far has disturbed ngnclient" \
        || bad "reconciliation disturbed ngnclient $(ngnclient_disruptions) times"

    head_ "a wired default route has to be earned"
    # Still unauthenticated, and now the gateway answers a public anchor: an ordinary network that is
    # the only way out while it is plugged in, so it gets main's default route.
    probe_verdict 0
    run_script 1 >/dev/null
    if ip -4 route show table main default | grep -Fq 'default via 10.76.76.193 dev enp1s0 metric 100'; then
        ok "a gateway that reaches the internet earns main's default route"
    else
        bad "a verified wired gateway got no default route: $(ip -4 route show table main default)"
    fi
    if [ "$(grep -c -- "--target 216.239.32.117 --port 80" "$WORK/probe-calls")" -ge 1 ]; then
        ok "the wired gateway is judged by a probe across it"
    else
        bad "no probe was placed across the wired gateway"
    fi
    if ip -4 route show table main | grep -Fq '216.239.32.117'; then
        bad "the probe's host route was left behind: $(ip -4 route show table main | grep 216.239)"
    else
        ok "the probe withdraws its own host route"
    fi
    # The probe could not be placed, so it measured nothing. Installing a default route on that would
    # be installing one on no evidence.
    probe_verdict 2
    run_script 1 >/dev/null
    if ip -4 route show table main default | grep -Fq 'dev enp1s0'; then
        bad "an unplaceable probe was read as success: $(ip -4 route show table main default)"
    else
        ok "an unplaceable probe does not earn a default route"
    fi
    probe_verdict 1
    run_script 1 >/dev/null
    if ip -4 route show table main default | grep -Fq 'dev enp1s0'; then
        bad "a failed probe left a wired default route: $(ip -4 route show table main default)"
    else
        ok "a gateway that reaches nothing loses main's default route"
    fi
    supplicant_says Authorized
    run_script 1 >/dev/null
    if grep -Fq 'nameserver /oa.com/office' "$WORK/office-dst.conf"; then
        ok "re-authorization restores the office fragment"
    else
        bad "re-authorization did not restore the office fragment"
    fi
    if ip -4 route show table main default | grep -Fq 'dev enp1s0'; then
        bad "the authorized office gateway kept a default route it cannot serve"
    else
        ok "the authorized office gateway still owns no default route"
    fi
    # The recorded environment follows authorization in both directions and never asks systemd for
    # anything, however many times the edge is crossed.
    local crossings=0 recorded_correctly=1 want
    for want in external office external office; do
        case $want in
            office)   supplicant_says Authorized ;;
            external) supplicant_says Unauthorized ;;
        esac
        run_script 1 >/dev/null
        crossings=$((crossings + 1))
        [ "$(cat "$WORK/ioa-environment")" = "$want" ] || recorded_correctly=0
    done
    if [ "$recorded_correctly" -eq 1 ] && [ "$(ngnclient_disruptions)" -eq 0 ]; then
        ok "$crossings office edges recorded, none of them restarting iOA"
    else
        bad "edge recording drifted: state=$(cat "$WORK/ioa-environment") disturbances=$(ngnclient_disruptions)"
    fi
    supplicant_says Authorized
    run_script 1 >/dev/null
    local wired_owner_before
    wired_owner_before=$(snapshot_owner_state)
    ip link set enp1s0 down
    local wired_loss_rc
    wired_loss_rc=$(run_status 1)
    [ "$wired_loss_rc" -eq 0 ] \
        && ok "wired loss reconciliation completes" \
        || bad "wired loss reconciliation exited $wired_loss_rc"
    [ -z "$(ip route show table 19)" ] \
        && ok "wired loss removes table 19 advertisement" \
        || bad "wired loss retained table 19: $(ip route show table 19)"
    [ "$(snapshot_owner_state)" = "$wired_owner_before" ] \
        && ok "wired loss preserves tunnel-owned state" \
        || bad "wired loss changed tunnel-owned state"
    if grep -Fq 'nameserver /ioa.tencent.com/office' "$WORK/office-dst.conf"; then
        bad "wired loss retained office bootstrap DNS mappings"
    else
        ok "wired loss removes office bootstrap DNS mappings"
    fi
    for resolver in $OFFICE_RESOLVERS; do
        if band 1000 | grep -Fq "to $resolver lookup main"; then
            bad "wired loss retained office resolver pin $resolver"
        else
            ok "wired loss removes office resolver pin $resolver"
        fi
    done
    ip link set enp1s0 up
    office_lease 10.76.76.194 > "$WORK/wired-lease"
    run_script 1 >/dev/null
    if ip route show table 19 | sed -E 's/[[:space:]]+$//' | grep -Fqx \
            'default via 10.76.76.194 dev enp1s0 onlink'; then
        ok "wired gateway change replaces table 19 advertisement"
    else
        bad "wired gateway change did not converge: $(ip route show table 19)"
    fi
    office_lease > "$WORK/wired-lease"
    run_script 1 >/dev/null

    route_error=$(route_table invalid-destination 2>&1)
    route_rc=$?
    if [ "$route_rc" -ne 0 ] && [[ "$route_error" == ERROR:* ]]; then
        ok "route lookup errors are distinguishable from main-table hits"
    else
        bad "route lookup error reported rc=$route_rc output=$route_error"
    fi

    head_ "baseline"
    if ip route show table main scope link | grep -Fq '10.36.48.1 dev wlan0'; then
        ok "fixture exposes the gateway as a scope-link host route"
    else
        bad "fixture lacks a scope-link gateway host route"
    fi
    local baseline_rc
    baseline_rc=$(run_status 1)
    if [ "$baseline_rc" -eq 0 ]; then
        ok "forced run accepts duplicate desired gateway inputs"
    else
        bad "forced run exited $baseline_rc for duplicate desired gateway inputs"
    fi
    if [ "$(band 1000 | grep -Fxc 'from all to 10.36.48.1 lookup main')" -eq 1 ]; then
        ok "duplicate desired gateway inputs converge to one canonical rule"
    else
        bad "gateway rule did not converge uniquely: $(band 1000)"
    fi
    if [ "$(band 1000 |
        grep -Fxc 'from all lookup main suppress_prefixlength 0')" -eq 1 ]; then
        ok "live connected routes always override stale IOA 10/8 policy"
    else
        bad "priority 1000 lacks the live connected-route lookup: $(band 1000)"
    fi
    for resolver in $OFFICE_RESOLVERS; do
        if [ "$(band 1000 | grep -Fxc "from all to $resolver lookup main")" -eq 1 ]; then
            ok "active office resolver $resolver is pinned to main"
        else
            bad "active office resolver $resolver is not pinned to main"
        fi
    done

    # Declared link-local destinations. The exit node is a default route, so without this
    # the portal address leaves for the far end of the tunnel and the wrong host answers.
    head_ "declared link-local destinations reach the physical network"
    for addr in 198.51.100.9 198.51.100.11 203.0.113.7; do
        if [ "$(band 1000 | grep -Fxc "from all to $addr lookup main")" -eq 1 ]; then
            ok "$addr is pinned to main"
        else
            bad "$addr is not pinned to main: $(band 1000)"
        fi
        if [ "$(route_table "$addr")" = main ]; then
            ok "$addr resolves through main, not the exit node"
        else
            bad "$addr resolved to $(route_table "$addr"), not main"
        fi
    done
    # The RFC 8910 endpoint takes the same path, so a network that does advertise option
    # 114 needs no entry in the file. Both sources must be live at once: 198.51.100.9 is
    # declared in the file and 198.51.100.11 comes only from the lease.
    if [ "$(band 1000 | grep -Fxc 'from all to 198.51.100.11 lookup main')" -eq 1 ]; then
        ok "RFC 8910 portal endpoint is pinned without a file entry"
    else
        bad "RFC 8910 portal endpoint was not pinned"
    fi
    # A hotel that sends no RFC 8910 option is the common case, not the exception: neither the
    # JinJiang network nor the Atour one sends it. The link is asked directly instead, and the
    # hostname it redirects to has to end up pinned like any other declared destination. This is
    # the whole repair — before it, the portal's hostname was only covered when somebody had
    # written it into network/direct.conf by hand.
    # The fixture lease advertises option 114, so discovery is skipped there; these runs use one
    # that does not, which is what JinJiang and Atour both send.
    printf '   6 domain name server 202.152.254.230\n                        202.152.254.65\n' \
        >"$WORK/lease-no114"
    no114_lease=$WORK/lease-no114
    swap_lease() {
        [ "$1" = no114 ] && cp "$WORK/lease-no114" "$WORK/lease" || {
            printf '   6 domain name server 202.152.254.230\n                        202.152.254.65\n 114 captive portal     https://login.hotel.test/api\n' >"$WORK/lease"
        }
    }
    swap_lease no114
    printf 'https://portal.atour.test/login?gw=1' >"$WORK/portal-redirect"
    run_script 0 >/dev/null
    if [ "$(band 1000 | grep -Fxc 'from all to 198.51.100.12 lookup main')" -eq 1 ] &&
       [ "$(ip -4 route show table main proto 66 | grep -Fc '198.51.100.12')" -eq 1 ] &&
       grep -qF 'portal.atour.test' "$WORK/resolver-calls"; then
        ok "a portal discovered by probing the link is pinned like a declared one"
    else
        bad "a discovered portal was not pinned: $(band 1000)"
    fi
    # The URL is recorded separately from the host, because they are not interchangeable: the bare
    # hostname serves a health check on this network while the redirect URL carries the session token
    # that makes the login page work. scripts/portal-login opens this, and nothing else knows it.
    if [ "$(cat "$WORK/portal-url" 2>/dev/null)" = \
            'https://portal.atour.test/login?gw=1' ]; then
        ok "the portal redirect URL is recorded, token and all"
    else
        bad "the portal URL was not recorded: $(cat "$WORK/portal-url" 2>/dev/null)"
    fi
    # The desktop offer. A headless session has no notification daemon to reach, so an explicit
    # empty GUI stays quiet. A desktop run offers the page once per association: the path unit
    # fires on every roam, and a hotel mints a new token on every probe, so the URL is the wrong
    # thing to deduplicate on.
    rm -f "$WORK/portal-notify-calls" "$WORK/captive-portal-offered" \
        "$WORK/captive-portal-dismissed"
    PORTAL_NOTIFY_GUI=1 run_script 0 >/dev/null
    PORTAL_NOTIFY_GUI=1 run_script 0 >/dev/null
    if [ "$(wc -l <"$WORK/portal-notify-calls" 2>/dev/null)" -eq 1 ]; then
        ok "a discovered portal is offered on the desktop, once"
    else
        bad "the portal was not offered exactly once: $(cat "$WORK/portal-notify-calls" 2>/dev/null)"
    fi
    printf 'https://portal.atour.test/login?gw=2\n' >"$WORK/portal-redirect"
    PORTAL_NOTIFY_GUI=1 run_script 0 >/dev/null
    if [ "$(wc -l <"$WORK/portal-notify-calls" 2>/dev/null)" -eq 1 ] &&
       [ "$(cat "$WORK/portal-url" 2>/dev/null)" = 'https://portal.atour.test/login?gw=2' ]; then
        ok "a new token on the same association updates the page and does not notify again"
    else
        bad "a new token notified again or was not recorded: $(cat "$WORK/portal-notify-calls" 2>/dev/null) url=$(cat "$WORK/portal-url" 2>/dev/null)"
    fi
    printf '%s\n' "$(cat "$WORK/captive-portal-identity")" >"$WORK/captive-portal-dismissed"
    rm -f "$WORK/portal-notify-calls" "$WORK/captive-portal-offered"
    PORTAL_NOTIFY_GUI=1 run_script 0 >/dev/null
    if [ ! -e "$WORK/portal-notify-calls" ]; then
        ok "a dismissed association is not offered again"
    else
        bad "a dismissed association was offered again"
    fi
    printf 'wlan0|other|aa:bb:cc:dd:ee:ff|9.9.9.9\n' >"$WORK/captive-portal-identity"
    rm -f "$WORK/portal-notify-calls" "$WORK/captive-portal-offered" \
        "$WORK/captive-portal-dismissed"
    PORTAL_NOTIFY_GUI=1 run_script 0 >/dev/null
    if [ "$(wc -l <"$WORK/portal-notify-calls" 2>/dev/null)" -eq 1 ]; then
        ok "a different association is offered"
    else
        bad "a different association was not offered: $(cat "$WORK/portal-notify-calls" 2>/dev/null)"
    fi
    printf 'https://portal.atour.test/login?gw=1\n' >"$WORK/portal-redirect"
    rm -f "$WORK/portal-notify-calls"
    PORTAL_NOTIFY_GUI= run_script 0 >/dev/null
    if [ ! -e "$WORK/portal-notify-calls" ]; then
        ok "a headless session is not offered a notification it cannot receive"
    else
        bad "a headless session was notified anyway"
    fi
    # An open network answers the canary as itself, so there is nothing to pin and reconciliation
    # must not invent one. Without this the discovery could pass while pinning something arbitrary.
    rm -f "$WORK/portal-redirect"
    swap_lease no114
    run_script 0 >/dev/null
    if [ "$(band 1000 | grep -Fc 'from all to 198.51.100.12 lookup main')" -eq 0 ]; then
        ok "an open network discovers no portal and pins nothing"
    else
        bad "an open network pinned a portal anyway: $(band 1000)"
    fi
    if [ ! -s "$WORK/portal-url" ]; then
        ok "an open network forgets the portal URL"
    else
        bad "an open network kept a portal URL: $(cat "$WORK/portal-url" 2>/dev/null)"
    fi
    printf 'https://portal.atour.test/login?gw=1' >"$WORK/portal-redirect"
    run_script 0 >/dev/null
    swap_lease default
    rm -f "$WORK/portal-redirect"

    # A link that has only just associated reaches none of the canaries, and %{url_effective} reports
    # the URL that *failed* — so a timed-out canary looks exactly like one the link answered as
    # itself. Reading that as "not gated" is what made the probe return nothing on the Atour network
    # twenty-two seconds after association and then stop, instead of trying the endpoints that had
    # come up. The status is what separates the two, and an unreachable canary is not evidence.
    swap_lease no114
    : >"$WORK/portal-unreachable"
    printf 'https://portal.atour.test/login?gw=1' >"$WORK/portal-redirect"
    run_script 0 >/dev/null
    if [ "$(band 1000 | grep -Fxc 'from all to 198.51.100.12 lookup main')" -eq 1 ]; then
        ok "a canary that failed to connect is not read as 'not gated'"
    else
        bad "an unreachable canary suppressed the portal: $(band 1000)"
    fi
    rm -f "$WORK/portal-unreachable" "$WORK/portal-redirect"
    swap_lease default
    run_script 0 >/dev/null

    # A failed request reports the URL it failed to reach. Recording that is what stored
    # http://captive.apple.com/hotspot-detect.html for a link that had merely not answered, and
    # portal-login then opened the canary. An unanswered probe is not a new portal.
    swap_lease no114
    printf 'https://portal.atour.test/login?gw=1\n' >"$WORK/portal-url"
    : >"$WORK/portal-unreachable"
    : >"$WORK/portal-all-unreachable"
    rm -f "$WORK/portal-redirect"
    run_script 0 >/dev/null
    if [ "$(cat "$WORK/portal-url" 2>/dev/null)" = 'https://portal.atour.test/login?gw=1' ]; then
        ok "a probe that reached nothing keeps the portal URL it already had"
    else
        bad "an unanswered probe replaced the portal URL: $(cat "$WORK/portal-url" 2>/dev/null)"
    fi
    rm -f "$WORK/portal-notify-calls" "$WORK/captive-portal-offered" \
        "$WORK/captive-portal-dismissed"
    PORTAL_NOTIFY_GUI=1 run_script 0 >/dev/null
    if [ ! -e "$WORK/portal-notify-calls" ]; then
        ok "a probe that reached nothing does not notify"
    else
        bad "an unanswered probe notified anyway"
    fi
    rm -f "$WORK/portal-unreachable" "$WORK/portal-all-unreachable"
    swap_lease default
    run_script 0 >/dev/null

    # The Atour shape, measured 2026-10-01: the interceptor answers the canary with its **own**
    # address, which is on this segment and must not be pinned — an earlier version installed
    # `192.168.64.254 via 192.168.64.254`, a host route whose next hop is itself, and pinned no
    # hostname at all, so the portal stayed unreachable. The name is only on the page that address
    # serves, so the gateway has to be asked as well.
    swap_lease no114
    printf 'http://10.36.48.1:8080/portal' >"$WORK/portal-redirect"
    printf '<script>location.replace("https://portal.atour.test/login");</script>' \
        >"$WORK/portal-gateway-page"
    run_script 0 >/dev/null
    if [ "$(band 1000 | grep -Fxc 'from all to 198.51.100.12 lookup main')" -eq 1 ] &&
       [ "$(ip -4 route show table main proto 66 | grep -Fc '198.51.100.12')" -eq 1 ] &&
       [ "$(ip -4 route show table main proto 66 |
           grep -Fc "10.36.48.1 via 10.36.48.1 dev wlan0")" -eq 0 ]; then
        ok "a gateway that redirects to its own address still yields its portal hostname"
    else
        bad "the Atour shape was not handled: $(band 1000)"
    fi
    rm -f "$WORK/portal-gateway-page" "$WORK/portal-redirect"
    swap_lease default
    run_script 0 >/dev/null

    # RFC 8908. A definitive API answer is the verdict. The canary is the fallback for a lease that
    # sends no option 114, or whose API could not be read — not a second opinion that overrides
    # `captive: false`.
    printf '%s\n' \
        '{"captive":true,"user-portal-url":"https://portal.atour.test/login?from=api"}' \
        >"$WORK/portal-api-json"
    rm -f "$WORK/portal-url" "$WORK/portal-redirect"
    run_script 0 >/dev/null
    if [ "$(cat "$WORK/portal-url" 2>/dev/null)" = \
            'https://portal.atour.test/login?from=api' ]; then
        ok "the RFC 8908 user-portal URL is what gets recorded"
    else
        bad "the API login URL was not recorded: $(cat "$WORK/portal-url" 2>/dev/null)"
    fi
    printf '%s\n' '{"captive":false}' >"$WORK/portal-api-json"
    printf 'https://portal.atour.test/login?gw=1\n' >"$WORK/portal-redirect"
    run_script 0 >/dev/null
    if [ ! -s "$WORK/portal-url" ]; then
        ok "an API that says the station is free is not overruled by a canary"
    else
        bad "a freed API still recorded a canary redirect: $(cat "$WORK/portal-url" 2>/dev/null)"
    fi
    rm -f "$WORK/portal-api-json" "$WORK/portal-redirect"
    run_script 0 >/dev/null

    # The rules are inert without routes behind them: a match whose main-table lookup
    # finds nothing continues at the next rule, which is the exit node.
    # The resolver query must carry the three-part physical pin (source, interface, mark).
    # Source binding alone (`dig -b`) still falls through to table 52 for off-link non-CN
    # DHCP resolvers and to table ioa for off-link 10/8 resolvers.
    if grep -Fq -- '--source 10.36.48.162' "$WORK/resolver-calls" &&
       grep -Fq -- '--interface wlan0' "$WORK/resolver-calls" &&
       grep -Fq -- '--mark 0x80000' "$WORK/resolver-calls"; then
        ok "the resolver query pins physical source, interface, and mark"
    else
        bad "the resolver query is missing physical pins: $(cat "$WORK/resolver-calls" 2>/dev/null)"
    fi
    if ip -4 route show table main proto 66 | grep -Fq '203.0.113.7'; then
        ok "declared address has a route through the physical gateway"
    else
        bad "declared address has no route: $(ip -4 route show table main proto 66)"
    fi
    if ip -4 route show table main proto 66 | grep -Fq 'via 10.36.48.1 dev wlan0'; then
        ok "declared routes name the current physical gateway"
    else
        bad "declared routes do not use the physical gateway: $(ip -4 route show table main proto 66)"
    fi
    run_script 1 >/dev/null
    [ "$(ip -4 route show table main proto 66 | grep -Fc '203.0.113.7')" -eq 1 ] \
        && ok "a second run converges declared routes" \
        || bad "declared routes duplicated on rerun: $(ip -4 route show table main proto 66)"

    # A resolver that cannot be reached is not evidence about a name. Its absence is exactly
    # what a DHCP renewal looks like, so treating it as "this link has no such name"
    # withdraws the pin on a transient failure — and the run still exits zero, so nothing
    # reports it. The pin has to survive that.
    : >"$WORK/resolver-unreachable"
    run_script 0 >/dev/null
    if [ "$(ip -4 route show table main proto 66 | grep -Fc '198.51.100.9')" -eq 1 ] &&
       [ "$(band 1000 | grep -Fxc 'from all to 198.51.100.9 lookup main')" -eq 1 ]; then
        ok "an unreachable resolver holds the pin instead of withdrawing it"
    else
        bad "an unreachable resolver withdrew the pin: $(ip -4 route show table main proto 66)"
    fi
    rm -f "$WORK/resolver-unreachable"

    # The opposite case must still withdraw, or a pin would outlive the network that
    # justified it. A resolver that answers without an address is real evidence.
    : >"$WORK/resolver-no-answer"
    run_script 0 >/dev/null
    if [ "$(ip -4 route show table main proto 66 | grep -Fc '198.51.100.9')" -eq 0 ]; then
        ok "a resolver that answers without an address withdraws the pin"
    else
        bad "a definitive empty answer left the pin behind: $(ip -4 route show table main proto 66)"
    fi
    rm -f "$WORK/resolver-no-answer"
    run_script 0 >/dev/null

    # An entry that stops being declared is withdrawn, which is what makes the file the
    # authority rather than a one-way append. The RFC 8910 address must survive the
    # withdrawal, because it comes from the lease and not from the file.
    printf '# test direct list\n203.0.113.7\n' > "$WORK/direct.conf"
    run_script 0 >/dev/null
    if [ "$(band 1000 | grep -Fc 'from all to 198.51.100.9 lookup main')" -eq 0 ] &&
       ! ip -4 route show table main proto 66 | grep -Fq '198.51.100.9' &&
       ip -4 route show table main proto 66 | grep -Fq '198.51.100.11'; then
        ok "removing an entry withdraws its rule and route"
    else
        bad "removed entry left policy behind: $(band 1000) / $(ip -4 route show table main proto 66)"
    fi
    printf '# test direct list\nportal.hotel.test  # the portal\n203.0.113.7\n' > "$WORK/direct.conf"
    run_script 0 >/dev/null
    # An entry the link's resolver cannot answer must produce no pin at all, rather than a
    # pin on a guessed address. The RFC 8910 endpoint is still advertised by the lease, so
    # exactly its own address must survive.
    printf '# test direct list\nunresolvable.hotel.test\n' > "$WORK/direct.conf"
    run_script 0 >/dev/null
    if [ "$(ip -4 route show table main proto 66 | wc -l)" -eq 1 ] &&
       ip -4 route show table main proto 66 | grep -Fq '198.51.100.11'; then
        ok "an entry the link resolver cannot answer pins nothing"
    else
        bad "unresolvable entry left routes: $(ip -4 route show table main proto 66)"
    fi
    printf '# test direct list\nportal.hotel.test  # the portal\n203.0.113.7\n' > "$WORK/direct.conf"
    run_script 0 >/dev/null
    # A malformed line must be skipped, not acted on and not fatal. Reaching `ip route
    # replace` with it would abort the run under `set -e` and leave every later band
    # unbuilt, so this asserts both halves: the bad entry is ignored and the good ones still
    # land. The mistyped-address case is the one that silently looked like a hostname.
    printf '# test direct list\nportal.hotel.test\n1.1.1.256\ntrailing.\n203.0.113.0/0\n203.0.113.7\n' \
        > "$WORK/direct.conf"
    run_script 0 >/dev/null
    if [ "$(ip -4 route show table main proto 66 | wc -l)" -eq 3 ] &&
       ip -4 route show table main proto 66 | grep -Fq '203.0.113.7' &&
       ! ip -4 route show table main proto 66 | grep -Fq '1.1.1.256' &&
       ! ip -4 route show table main proto 66 | grep -Fq 'default'; then
        ok "malformed declared entries are skipped without disturbing the valid ones"
    else
        bad "malformed declared entries leaked into policy: $(ip -4 route show table main proto 66)"
    fi
    run_script 1 >/dev/null
    [ "$(awk '$2 == "cn" || $2 == "cn_stage" {count++} END {print count + 0}' "$WORK/rt_tables")" -eq 0 ] \
        && ok "retired CN routing tables stay unregistered" \
        || bad "retired CN routing tables were registered: $(grep -E '[[:space:]](cn|cn_stage)$' "$WORK/rt_tables")"
    ip route show table 102 | grep -Fq 'blackhole 203.0.113.0/24' \
        && ok "foreign kwai staging sentinel is untouched" \
        || bad "foreign kwai staging sentinel was changed"

    head_ "CN rebuild gating"
    ip route replace 1.0.1.0/24 via 192.168.255.1 dev tun0 table 101 2>/dev/null || true
    run_script 0 >/dev/null
    if [ -z "$(ip route show table cn 2>/dev/null)" ] &&
       [ -z "$(ip route show table cn_stage 2>/dev/null)" ] &&
       [ -z "$(ip route show table 101 2>/dev/null)" ]; then
        ok "legacy gateway-coupled CN tables are retired"
    else
        bad "legacy CN route survived reconciliation: $(ip route show table 101 2>/dev/null)"
    fi
    local cn_before
    cn_before=$(cn_entries)
    run_script 1 >/dev/null
    if [ "$(cn_entries)" = "$cn_before" ]; then
        ok "ordinary FORCE leaves the healthy CN classifier unchanged"
    else
        bad "ordinary FORCE mutated the healthy CN classifier"
    fi

    ipset del cn_direct 1.0.1.0/24
    FORCE_CN=1 run_script 0 >/dev/null
    if cn_contains 1.0.1.1; then
        ok "FORCE_CN rebuilds the CN classifier"
    else
        bad "FORCE_CN did not rebuild the CN classifier"
    fi

    local cn_state_before
    cn_state_before=$(cat "$WORK/cn-last-applied")
    ipset del cn_direct 1.0.1.0/24
    ipset add cn_direct 198.18.0.0/15
    run_script 0 >/dev/null
    if cn_contains 1.0.1.1 && ! cn_contains 198.18.0.1; then
        ok "same-count CN set drift triggers exact repair"
    else
        bad "same-count CN set drift survived reconciliation"
    fi

    cn_state_before=$(cat "$WORK/cn-last-applied")
    printf '# Explicit CN bypasses\n10.20.1.0/24\n' > "$WORK/cn-exclude.conf"
    run_script 0 >/dev/null
    if ! cn_contains 10.20.1.1 && cn_contains 10.20.2.1; then
        ok "CN exclusions are atomic nomatch entries"
    else
        bad "CN exclusion change was not reconciled"
    fi
    [ "$(cat "$WORK/cn-last-applied")" != "$cn_state_before" ] \
        && ok "CN exclusion hash is recorded in state" \
        || bad "CN exclusion state did not change"

    cn_state_before=$(cat "$WORK/cn-last-applied")
    printf '10.20.1.0/24\n10.20.1.0/24\n' > "$WORK/cn-exclude.conf"
    run_status 0 >/dev/null
    [ "$(cat "$WORK/cn-last-applied")" = "$cn_state_before" ] \
        && ok "duplicate CN exclusion preserves state" \
        || bad "duplicate CN exclusion advanced state"
    printf '# Explicit CN bypasses\n193.112.78.32/32\n' > "$WORK/cn-exclude.conf"

    cn_state_before=$(cat "$WORK/cn-last-applied")
    printf 'route add malformed via GATEWAY table cn\n' > "$WORK/routefile"
    run_status 0 >/dev/null
    [ "$(cat "$WORK/cn-last-applied")" = "$cn_state_before" ] \
        && ok "failed CN rebuild preserves its state" \
        || bad "failed CN rebuild advanced its state"
    printf '%s\n' \
        'route add 1.0.1.0/24 via GATEWAY table cn' \
        'route add 1.0.2.0/23 via GATEWAY table cn' \
        'route add 10.20.0.0/16 via GATEWAY table cn' \
        'route add 100.12.34.0/24 via GATEWAY table cn' > "$WORK/routefile"
    FORCE_CN=1 run_script 0 >/dev/null

    local base500 base1000 base1150 chain duplicate_rc
    base500=$(band 500); base1000=$(band 1000); base1150=$(band 1150)
    [ "$(count 1150)" -gt 0 ] && ok "1150 installed ($(count 1150) rules)" \
                              || bad "1150 empty"
    [ "$(count 1000)" -gt 0 ] && ok "1000 installed ($(count 1000) rules)" \
                              || bad "1000 empty"

    head_ "duplicate installed policy rule"
    if ip rule add fwmark 0x1/0xffffffff lookup ioa pref 1150 2>/dev/null; then
        [ "$(band 1150 | grep -Ec '^from all fwmark 0x1(/0xffffffff)? lookup ioa$')" -eq 2 ] \
            || bad "kernel accepted but did not expose the duplicate owned rule"
        run_script 0 >/dev/null
        duplicate_rc=$?
        if [ "$duplicate_rc" -eq 0 ] &&
           [ "$(band 1150 | grep -Ec '^from all fwmark 0x1(/0xffffffff)? lookup ioa$')" -eq 1 ]; then
            ok "duplicate owned rule triggers non-FORCE reconciliation"
        else
            bad "duplicate owned rule survived non-FORCE run (rc=$duplicate_rc): $(band 1150)"
        fi
    else
        ok "kernel rejects duplicate owned rules"
    fi

    head_ "policy ownership and ordering"
    [ "$(count 500)" -eq 1 ] && ok "Tailscale mark has one early escape rule" \
                               || bad "Tailscale mark escape is missing or duplicated"
    [ "$(count 1500)" -eq 1 ] && ok "routefile has one direct lookup rule" \
                                || bad "routefile direct rule missing"
    [ "$(band 1501 | grep -Ec '^from all fwmark 0x2(/0xffffffff)? prohibit$')" -eq 1 ] \
        && ok "CN direct lookup fails closed before Tailscale" \
        || bad "CN direct traffic can fall through to Tailscale: $(band 1501)"
    ip route del default
    if ! ip route get 203.0.113.1 mark 0x2 >/dev/null 2>&1; then
        ok "CN traffic is prohibited while main has no route"
    else
        bad "CN traffic fell through while main had no route"
    fi
    ip route add default via 10.36.48.1 dev wlan0
    [ -z "$(band 1400)" ] \
        && ok "retired early IOA mark band is empty" \
        || bad "early IOA mark band still overrides routefile: $(band 1400)"
    [ "$(band 1150 | grep -Ec '^from all fwmark 0x1(/0xffffffff)? lookup ioa$')" -eq 1 ] \
        && ok "IOA has exactly one post-routefile full-width mark rule" \
        || bad "IOA post-routefile exact mark rule is missing or duplicated"
    [ "$(band 1150 | grep -Fxc 'from all to 10.0.0.0/8 fwmark 0 lookup ioa')" -eq 1 ] \
        && ok "IOA has exactly one unmarked 10/8 fallback rule" \
        || bad "IOA 10/8 rule is missing or duplicated"
    # SmartDNS's permanent `server 192.168.255.10 -group ioa`: with tun0 in the namespace nothing in
    # main routes it, and without this rule the query would leave through the exit node.
    [ "$(band 1150 | grep -Fxc 'from all to 192.168.255.0/24 fwmark 0 lookup ioa')" -eq 1 ] \
        && ok "IOA has exactly one unmarked rule for iOA's tunnel network" \
        || bad "IOA 192.168.255.0/24 rule is missing or duplicated: $(band 1150)"
    ! band 1150 | grep -q '100.12.0.0/16' \
        && ok "100.12/16 is classified dynamically, not statically" \
        || bad "static 100.12/16 IOA rule still exists"
    ! band 1150 | grep -q '9.0.0.0/8' && ok "9/8 is not statically routed to IOA" \
                                           || bad "9/8 still has a static IOA rule"
    ! ip -4 rule show | grep -qE 'to (192\.168\.0\.0/16|172\.16\.0\.0/12|169\.254\.0\.0/16)' \
        && ok "no broad private-network bypass remains" \
        || bad "broad private-network bypass remains"
    [ "$(snapshot_owner_state)" = "$owner_before" ] \
        && ok "tunnel-owned tables and rules are untouched" \
        || bad "tunnel-owned tables or rules changed"

    head_ "SmartDNS fragments ignore tun0 and track DHCP content"
    rm -f "$WORK/ioa-dns.conf"
    : > "$WORK/systemctl-calls"
    ip addr flush dev tun0
    run_script 1 >/dev/null
    if [ ! -e "$WORK/ioa-dns.conf" ] &&
       ! grep -Fq 'restart smartdns' "$WORK/systemctl-calls"; then
        ok "tun0 down writes no IOA fragment and does not restart SmartDNS"
    else
        bad "tun0 down changed IOA DNS state or restarted SmartDNS"
    fi
    : > "$WORK/systemctl-calls"
    ip addr add 192.168.255.10/24 dev tun0
    run_script 1 >/dev/null
    ip addr replace 192.168.255.77/24 dev tun0
    ip route replace default dev tun0 table 52
    run_script 1 >/dev/null
    if [ ! -e "$WORK/ioa-dns.conf" ] &&
       ! grep -Fq 'restart smartdns' "$WORK/systemctl-calls"; then
        ok "tun0 up and address changes write no IOA fragment and do not restart SmartDNS"
    else
        bad "tun0 up or address change changed IOA DNS state or restarted SmartDNS"
    fi
    : > "$WORK/systemctl-calls"
    printf '   6 domain name server 203.0.113.53\n 114 captive portal     https://login.hotel.test/api\n' > "$WORK/lease"
    run_script 1 >/dev/null
    if grep -Fqx '# Captive portal DNS from wlan0' "$WORK/dhcp-dns.conf" &&
       grep -Fqx 'server 203.0.113.53 -group captive -exclude-default-group' \
           "$WORK/dhcp-dns.conf" &&
       grep -Fqx 'nameserver /login.hotel.test/captive' "$WORK/dhcp-dns.conf" &&
       grep -Fq 'to 203.0.113.53 lookup main' <<<"$(band 1000)" &&
       [ "$(grep -Fxc 'restart smartdns' "$WORK/systemctl-calls")" -eq 1 ]; then
        ok "changed captive DNS is portal-scoped and physically reachable"
    else
        bad "changed captive DNS escaped its portal-only group"
    fi
    : > "$WORK/systemctl-calls"
    run_script 1 >/dev/null
    if ! grep -Fq 'restart smartdns' "$WORK/systemctl-calls"; then
        ok "unchanged DHCP DNS does not restart SmartDNS"
    else
        bad "unchanged captive DNS restarted SmartDNS"
    fi
    printf '   6 domain name server 203.0.113.53\n' > "$WORK/lease"
    run_script 1 >/dev/null
    if grep -Fqx '# No captive portal DNS' "$WORK/dhcp-dns.conf" &&
       ! grep -Fq 'server ' "$WORK/dhcp-dns.conf" &&
       ! grep -Fq 'to 203.0.113.53 lookup main' <<<"$(band 1000)"; then
        ok "ordinary DHCP DNS has neither a SmartDNS nor a physical-route exception"
    else
        bad "ordinary DHCP DNS leaked into SmartDNS: $(cat "$WORK/dhcp-dns.conf")"
    fi
    printf '   6 domain name server 202.152.254.230\n                        202.152.254.65\n 114 captive portal     https://login.hotel.test/api\n' \
        > "$WORK/lease"
    run_script 1 >/dev/null

    head_ "direct routes override IOA business policy"
    if cn_contains 10.20.1.1 && [ "$(route_table 10.20.1.1 'mark 0x2')" = main ]; then
        ok "routefile classification overrides static 10/8 IOA through current main"
    else
        bad "routefile classification lost to static 10/8"
    fi
    if cn_contains 100.12.34.5 &&
       [ "$(route_table 100.12.34.5 'mark 0x2')" = main ]; then
        ok "unclassified 100.12 routefile destination uses current main"
    else
        bad "unclassified routefile destination did not use current main"
    fi
    [ "$(route_table 10.36.48.1)" = main ] && ok "connected 10/8 LAN overrides IOA" \
                                            || bad "connected LAN routed into IOA"

    head_ "NETMODE_IOA only classifies unmarked SmartDNS business packets"
    ipset add ioa 21.34.11.74 -exist
    ipset add ioa 10.20.1.1 -exist
    chain=$(iptables -t mangle -S NETMODE_IOA)
    grep -Eq -- '! --mark 0x0(/0xffffffff)? -j RETURN' <<<"$chain" \
        && ok "all non-zero marks are preserved" || bad "non-zero mark guard missing"
    grep -q -- '--set-xmark 0x1/0xffffffff' <<<"$chain" \
        && ok "IOA business mark is written exactly" || bad "IOA mark write is not exact"
    ! grep -q -- '--match-set ioa dst -m set' <<<"$chain" \
        && ok "IOA classification has no static prefix intersection" \
        || bad "IOA classification still depends on a static prefix set"
    full_width_fwmark_rule 1150 0x1 ioa \
        && ok "IOA rule matches the exact full-width mark before CN" \
        || bad "IOA rule is not exact 0x1/0xffffffff before CN"
    # SmartDNS's business classification is the curated one, and it must win over the
    # routefile's thousands of APNIC prefixes. Work mail is the case that proves it:
    # exmail's public addresses sit inside 163.177.0.0/16 and 157.255.0.0/16, so a
    # routefile that ran first would mark them 0x2 and send them out the physical
    # interface instead of the tunnel.
    cn_line=$(grep -n -- "--match-set cn_direct dst" <<<"$chain" | cut -d: -f1)
    ioa_line=$(grep -n -- "--match-set ioa dst" <<<"$chain" | cut -d: -f1)
    [ -n "$cn_line" ] && [ -n "$ioa_line" ] && [ "$ioa_line" -lt "$cn_line" ] \
        && ok "SmartDNS business classification precedes routefile acceleration" \
        || bad "routefile acceleration precedes SmartDNS business classification"
    [ "$(band 500 | grep -Fxc 'from all fwmark 0x80000/0xff0000 lookup main')" -eq 1 ] \
        && ok "pref 500 contains the complete Tailscale mark rule exactly once" \
        || bad "pref 500 lacks the complete Tailscale mark rule: $(band 500)"
    while ip rule del pref 5210 2>/dev/null; do :; done
    [ "$(route_table 203.0.113.1 'mark 0x80000')" = main ] \
        && ok "pref 500 routes the Tailscale mark to main" \
        || bad "Tailscale mark fell through pref 500"
    ip rule add fwmark 0x80000/0xff0000 lookup main pref 5210
    [ "$(route_table 10.30.1.1 'mark 0xa38')" = 20 ] \
        && ok "SmartGateAgent mark remains owner-routed" \
        || bad "SmartGateAgent mark was captured"
    [ "$(route_table 10.30.1.1 'mark 0x80000')" = main ] \
        && ok "Tailscale mark remains owner-routed" \
        || bad "Tailscale mark was captured"
    [ "$(route_table 203.0.113.1 'mark 0xa39')" != ioa ] \
        && ok "low-bit collision does not match IOA" \
        || bad "0xa39 incorrectly matched IOA business mark"
    iptables -t mangle -Z NETMODE_IOA
    ping -q -c 1 -W 1 21.34.11.74 >/dev/null 2>&1 || true
    [ "$(iptables -t mangle -L NETMODE_IOA -nvx |
        awk '$3 == "MARK" && /match-set ioa dst/ {print $1}')" -eq 1 ] \
        && ok "real unmarked SmartDNS-classified 21.x packet reaches the mark rule" \
        || bad "SmartDNS-classified 21.x packet did not reach the mark rule"
    ipset del ioa 21.34.11.74
    iptables -t mangle -Z NETMODE_IOA
    ping -q -c 1 -W 1 21.34.11.74 >/dev/null 2>&1 || true
    [ "$(iptables -t mangle -L NETMODE_IOA -nvx |
        awk '$3 == "MARK" && /match-set ioa dst/ {print $1}')" -eq 0 ] \
        && ok "unclassified 21.x packet remains unmarked" \
        || bad "unclassified 21.x packet reached the mark rule"
    ipset add ioa 21.34.11.74 -exist
    iptables -t mangle -Z NETMODE_IOA
    for mark in 2616 524288 2; do
        ping -q -c 1 -W 1 -m "$mark" 21.34.11.74 >/dev/null 2>&1 || true
    done
    nonzero_return=$(iptables -t mangle -L NETMODE_IOA -nvx |
        awk '$3 == "RETURN" {sum += $1} END {print sum + 0}')
    nonzero_mark=$(iptables -t mangle -L NETMODE_IOA -nvx |
        awk '$3 == "MARK" && /match-set ioa dst/ {print $1}')
    if [ "$nonzero_return" -eq 3 ] && [ "$nonzero_mark" -eq 0 ]; then
        ok "real packets with owner and arbitrary non-zero marks remain unchanged"
    else
        bad "non-zero packet counters: RETURN=$nonzero_return MARK=$nonzero_mark"
    fi

    for private in 192.168.200.1 172.31.200.1 169.254.200.1; do
        [ "$(route_table "$private")" = 52 ] \
            && ok "$private follows the Tailscale table" \
            || bad "$private bypassed the Tailscale table"
    done

    head_ "repository ownership boundaries"
    ip route add blackhole 192.0.2.0/24 table 500
    ip route add blackhole 198.51.100.0/24 table 501
    iptables -t nat -A POSTROUTING -m mark --mark 0x1 -o owner0 -j MASQUERADE
    iptables -t nat -A POSTROUTING -m mark --mark 0x1 -o tun0 -j SNAT --to-source 192.0.2.10
    run_script 1 >/dev/null
    [ "$(routes 500)" -eq 1 ] && [ "$(routes 501)" -eq 1 ] \
        && ok "foreign tables 500/501 are untouched" || bad "foreign tables 500/501 were flushed"
    local nat_rules
    nat_rules=$(iptables -t nat -S POSTROUTING)
    grep -Fq -- '-o owner0 -m mark --mark 0x1 -j MASQUERADE' <<<"$nat_rules" &&
        grep -Fq -- '-o tun0 -m mark --mark 0x1 -j SNAT' <<<"$nat_rules" \
        && ok "similar foreign NAT rules are untouched" || bad "similar foreign NAT rules were removed"
    ! grep -Fq -- '-o tun0 -m mark --mark 0x1 -j MASQUERADE' <<<"$nat_rules" \
        && ok "no IOA payload NAT on the host; the ioa namespace masquerades" \
        || bad "host still installs IOA payload NAT on tun0"
    [ "$(grep -Fc -- '-o wlan0 -m mark --mark 0x2 -j MASQUERADE' <<<"$nat_rules")" -eq 1 ] \
        && ok "CN reroute source NAT follows the physical device exactly once" \
        || bad "CN reroute source NAT is stale, missing, or duplicated"
    local source_guard
    source_guard=$(nft -s list table ip serverconfig_source_guard 2>/dev/null)
    if grep -Fq 'priority srcnat + 10' <<<"$source_guard" &&
       grep -Fq 'elements = { 100.64.0.0/10, 198.18.170.0/30 }' <<<"$source_guard" &&
       [ "$(grep -c 'ip saddr @foreign_sources counter drop' <<<"$source_guard")" -eq 6 ]; then
        ok "physical source validity is enforced after source NAT"
    else
        bad "post-srcnat physical source guard is incomplete"
    fi
    iptables -t nat -A POSTROUTING -o owner0 -m mark --mark 0x2 -j MASQUERADE
    rm -f "$WORK/nat-gap"
    AUDIT_CN_NAT_GAP=1 NAT_GAP_FILE="$WORK/nat-gap" run_script 1 >/dev/null
    if [ ! -e "$WORK/nat-gap" ] &&
       [ "$(iptables -t nat -S POSTROUTING |
            grep -Ec -- '--mark 0x2(/0xffffffff)? -j MASQUERADE$')" -eq 1 ]; then
        ok "CN source NAT changes device without a zero-rule window"
    else
        bad "CN source NAT disappeared during reconciliation or kept a stale copy"
    fi

    head_ "early-exit fingerprint repairs owned firewall drift"
    iptables -t mangle -A NETMODE_IOA -j ACCEPT
    run_script 0 >/dev/null
    ! iptables -t mangle -S NETMODE_IOA | grep -q -- '-j ACCEPT' \
        && ok "chain content drift triggers reconciliation" || bad "chain drift survived early exit"
    while iptables -t nat -D POSTROUTING -o wlan0 -m mark --mark 0x2 -j MASQUERADE 2>/dev/null; do :; done
    run_script 0 >/dev/null
    nat_rules=$(iptables -t nat -S POSTROUTING)
    [ "$(grep -Fc -- '-o wlan0 -m mark --mark 0x2 -j MASQUERADE' <<<"$nat_rules")" -eq 1 ] \
        && ok "owned NAT drift triggers reconciliation" \
        || bad "owned NAT drift survived early exit"
    nft delete table ip serverconfig_source_guard
    run_script 0 >/dev/null
    source_guard=$(nft -s list table ip serverconfig_source_guard 2>/dev/null)
    [ "$(grep -c 'ip saddr @foreign_sources counter drop' <<<"$source_guard")" -eq 6 ] \
        && ok "source-guard deletion triggers reconciliation" \
        || bad "source-guard deletion survived early exit"

    head_ "equivalent kernel rule spelling converges exactly"
    ip rule add fwmark 0x1/0xffffffff lookup ioa pref 1150
    ip rule add to 8.8.8.8 lookup main pref 1150
    run_script 0 >/dev/null
    [ "$(band 1150)" = "$base1150" ] \
        && ok "equivalent duplicate and foreign stale rule are removed" \
        || bad "pref 1150 did not converge exactly: $(band 1150)"

    head_ "routefile failures preserve active policy"
    local cn_before marking_before malicious_owner_before table52_before invalid_route
    cn_before=$(cn_entries)
    marking_before=$(snapshot_marking)
    printf 'route add malformed via GATEWAY table cn\n' > "$WORK/routefile"
    [ "$(run_status 1)" -eq 0 ] \
        && ok "malformed optional routefile does not fail base reconciliation" \
        || bad "malformed optional routefile failed base reconciliation"
    [ "$(cn_entries)" = "$cn_before" ] \
        && ok "malformed routefile preserves the last known-good CN set" \
        || bad "malformed routefile changed the active CN set"
    [ "$(snapshot_marking)" = "$marking_before" ] \
        && ok "failed staging preserves the active marking chain and hook byte-for-byte" \
        || bad "failed staging changed the active marking chain or hook"
    printf '%s\n' \
        'route add 1.0.1.0/24 via GATEWAY table cn' \
        'route add 1.0.2.0/23 via GATEWAY table cn' \
        'route add 10.20.0.0/16 via GATEWAY table cn' \
        'route add 100.12.34.0/24 via GATEWAY table cn' > "$WORK/routefile"
    [ "$(FAIL_NEXT_MARK=1 run_status 1)" -ne 0 ] \
        && ok "mark-chain construction failure aborts the run" \
        || bad "mark-chain construction failure was ignored"
    [ "$(snapshot_marking)" = "$marking_before" ] \
        && ok "mark-chain construction failure preserves the active hook" \
        || bad "mark-chain construction failure changed the active hook"

    rm -f "$WORK/failed-restore-was-atomic"
    [ "$(FAIL_MARK_RESTORE=1 run_status 1)" -ne 0 ] \
        && ok "mark-chain switch failure aborts the run" \
        || bad "mark-chain switch failure was ignored"
    [ -e "$WORK/failed-restore-was-atomic" ] &&
        [ "$(snapshot_marking)" = "$marking_before" ] \
        && ok "failed mark-chain transaction preserves the complete pre-switch ruleset" \
        || bad "failed mark-chain transaction partially changed active marking"
    run_script 1 >/dev/null
    if ! iptables -t mangle -S NETMODE_IOA_NEXT >/dev/null 2>&1 &&
       [ "$(iptables -t mangle -S OUTPUT |
            grep -Fxc -- '-A OUTPUT -j NETMODE_IOA')" -eq 1 ]; then
        ok "successful mark-chain transaction leaves one hook and no staging chain"
    else
        bad "successful mark-chain transaction left a duplicate hook or staging chain"
    fi

    malicious_owner_before=$(snapshot_owner_state)
    table52_before=$(ip route show table 52 | sort)
    printf '%s\n' \
        'route add 1.0.3.0/24 via GATEWAY table cn' \
        'route flush table 52' > "$WORK/routefile"
    [ "$(run_status 1)" -eq 0 ] \
        && ok "out-of-grammar optional routefile does not fail base reconciliation" \
        || bad "out-of-grammar optional routefile failed base reconciliation"
    [ "$(snapshot_owner_state)" = "$malicious_owner_before" ] &&
        [ "$(ip route show table 52 | sort)" = "$table52_before" ] \
        && ok "rejected routefile preserves owner state and table 52" \
        || bad "rejected routefile changed owner state or table 52"
    [ "$(cn_entries)" = "$cn_before" ] \
        && ok "rejected routefile preserves old CN set" || bad "rejected routefile changed CN set"

    for invalid_route in \
        'route add 256.0.0.1/24 via GATEWAY table cn' \
        'route add 1.0.1.0/33 via GATEWAY table cn' \
        'route add 1.0.1.0/24 via 10.36.48.1 table cn' \
        'route add 1.0.1.0/24 via GATEWAY table main' \
        'route add 1.0.1.0/24 via GATEWAY table cn metric 1'; do
        printf '%s\n' "$invalid_route" > "$WORK/routefile"
        if [ "$(run_status 1)" -eq 0 ] && [ "$(cn_entries)" = "$cn_before" ]; then
            ok "invalid optional routefile is isolated: $invalid_route"
        else
            bad "invalid optional routefile changed base policy: $invalid_route"
        fi
    done

    printf '%s\n' \
        'route add 1.0.1.0/24 via GATEWAY table cn' \
        'route replace 1.0.1.0/24 via GATEWAY table cn' > "$WORK/routefile"
    if [ "$(run_status 1)" -eq 0 ] && [ "$(cn_entries)" = "$cn_before" ]; then
        ok "duplicate routefile prefixes preserve last known-good acceleration"
    else
        bad "duplicate routefile prefixes changed base policy"
    fi

    printf 'route add 1.0.1.0/24 via GATEWAY table cn\nroute add 1.0.2.0/23 via GATEWAY table cn\n' > "$WORK/routefile"
    run_script 1 >/dev/null

    head_ "missing and empty routefiles authoritatively disable cn"
    rm -f "$WORK/routefile"
    run_script 1 >/dev/null
    [ -z "$(cn_entries)" ] && [ "$(routes cn)" -eq 0 ] &&
        [ "$(count 1500)" -eq 0 ] && [ "$(count 1501)" -eq 0 ] \
        && ok "missing routefile disables optional CN acceleration" \
        || bad "missing routefile left CN acceleration active"
    : > "$WORK/routefile"
    ip route add blackhole 203.0.113.0/24 table 101 2>/dev/null || true
    ip rule add lookup cn pref 1500 2>/dev/null || true
    run_script 1 >/dev/null
    [ -z "$(cn_entries)" ] && [ "$(routes cn)" -eq 0 ] &&
        [ "$(count 1500)" -eq 0 ] && [ "$(count 1501)" -eq 0 ] \
        && ok "empty routefile disables optional CN acceleration and legacy policy" \
        || bad "empty routefile left CN acceleration active"
    printf '# only a comment\n\n' > "$WORK/routefile"
    run_script 1 >/dev/null
    [ -z "$(cn_entries)" ] && [ "$(count 1500)" -eq 0 ] && [ "$(count 1501)" -eq 0 ] \
        && ok "comment-only routefile disables optional CN acceleration" \
        || bad "comment-only routefile left CN acceleration active"
    printf 'route add 1.0.1.0/24 via GATEWAY table cn\nroute add 1.0.2.0/23 via GATEWAY table cn\n' > "$WORK/routefile"
    run_script 1 >/dev/null

    head_ "empty IOA table fails closed"
    ip route flush table 400
    ip addr flush dev tun0
    ip route replace default dev owner0 table 52
    if ip route get 203.0.113.1 mark 0x1 >"$WORK/empty-ioa-route" 2>&1; then
        bad "empty IOA lookup leaked to a fallback: $(cat "$WORK/empty-ioa-route")"
    else
        ok "marked IOA lookup is prohibited when table ioa is absent"
    fi
    ip route replace default dev tun0 table 52
    ip addr add 192.168.255.77/24 dev tun0
    ip route add default via 192.168.255.1 dev tun0 table 400
    roam_to 10.36.48.162/20 10.36.48.1 202.152.254.230 202.152.254.65
    run_script 1 >/dev/null
    base1000=$(band 1000)

    head_ "idempotence"
    run_script 1 >/dev/null
    [ "$(band 1150)" = "$base1150" ] && ok "1150 unchanged" || bad "1150 drifted"
    [ "$(band 1000)" = "$base1000" ] && ok "1000 unchanged" || bad "1000 drifted"

    head_ "foreign rule injected into a band we own"
    ip rule add to 8.8.8.8 lookup main pref 1150
    [ "$(count 1150)" -gt "$(wc -l <<<"$base1150")" ] || bad "injection did not take"
    run_script 0 >/dev/null
    if [ "$(band 1150)" = "$base1150" ]; then
        ok "foreign rule removed without FORCE"
    else
        bad "foreign rule survived: $(band 1150 | grep 8.8.8.8)"
    fi

    head_ "our rule deleted from a band we own"
    ip rule del to 10.0.0.0/8 fwmark 0x0/0xffffffff lookup ioa pref 1150 2>/dev/null
    run_script 0 >/dev/null
    [ "$(band 1150)" = "$base1150" ] && ok "missing rule restored without FORCE" \
                                     || bad "not restored"

    head_ "whole band deleted"
    while ip rule del pref 1000 2>/dev/null; do :; done
    run_script 0 >/dev/null
    [ "$(band 1000)" = "$base1000" ] && ok "band rebuilt without FORCE" \
                                     || bad "band not rebuilt"

    head_ "band is never empty during a rebuild"
    local zero=0 i
    ( for i in $(seq 1 400); do count 1150; sleep 0.01; done > "$WORK/samples" ) &
    local sampler=$!
    sleep 0.3
    run_script 1 >/dev/null
    wait $sampler
    zero=$(grep -cx 0 "$WORK/samples")
    [ "$zero" -eq 0 ] && ok "1150 never empty ($(wc -l < "$WORK/samples") samples)" \
                      || bad "1150 was empty $zero times"

    # From here the AP changes, so nothing below may compare against the
    # baseline bands captured above.
    head_ "roam onto an AP with a different subnet, gateway and resolvers"
    owner_before=$(snapshot_owner_state)
    roam_to 10.36.43.250/21 10.36.40.1 202.152.254.230 202.152.254.65
    local rc
    rc=$(run_status 0)
    [ "$rc" -eq 0 ] && ok "reconfigure exits clean after a roam" \
                    || bad "reconfigure exited $rc after a roam"
    [ "$(snapshot_owner_state)" = "$owner_before" ] \
        && ok "roam preserves tunnel-owned tables and rules" \
        || bad "roam modified tunnel-owned tables or rules"

    local b1000
    b1000=$(band 1000)
    grep -q 'to 10.36.40.1 lookup main'      <<<"$b1000" \
        && ok "new gateway pinned at 1000" || bad "new gateway missing from 1000"
    grep -q 'to 10.36.40.0/21 lookup main'   <<<"$b1000" \
        && ok "new subnet pinned at 1000" || bad "new subnet missing from 1000"
    if ! grep -q 'to 202.152.254.230 lookup main' <<<"$b1000" &&
       ! grep -q 'to 202.152.254.65 lookup main'  <<<"$b1000"; then
        ok "ordinary public DHCP resolvers do not bypass the exit node"
    else
        bad "ordinary public DHCP resolver received a physical bypass: $b1000"
    fi
    # A rule that outlives the AP it was built for is a black hole, not a leftover.
    if grep -qE 'to (10\.36\.48\.|10\.36\.32\.0/20)' <<<"$b1000"; then
        bad "stale rules from the previous AP survived: $b1000"
    else
        ok "no rule from the previous AP survived"
    fi

    # CN classification contains no gateway. A roam must leave the set byte-identical while
    # retiring any injected legacy route-table state.
    cn_before=$(cn_entries)
    ip route replace blackhole 198.51.100.0/24 table 101 2>/dev/null || true
    owner_before=$(snapshot_owner_state)
    run_script 0 >/dev/null
    rc=$?
    [ "$rc" -eq 0 ] && ok "CN acceleration survives a gateway change" \
                    || bad "CN acceleration failed after gateway change (rc=$rc)"
    if [ "$(cn_entries)" = "$cn_before" ]; then
        ok "gateway change does not rebuild the gateway-independent CN set"
    else
        bad "gateway change mutated the gateway-independent CN set"
    fi
    if [ -n "$(ip route show table "$CN_TABLE" 2>/dev/null)" ] ||
       [ -n "$(ip route show table "$CN_STAGE_TABLE" 2>/dev/null)" ] ||
       [ -n "$(ip route show table 101 2>/dev/null)" ]; then
        bad "gateway change retained legacy CN routing-table state"
    else
        ok "gateway change leaves no stale CN gateway routes"
    fi
    [ "$(snapshot_owner_state)" = "$owner_before" ] \
        && ok "CN gateway change preserves tunnel-owned state" \
        || bad "CN gateway change modified tunnel-owned state"

    head_ "cold boot: no owned rules, no cn table, no state"
    # Restore owner sentinels independently before the cold-boot run.
    while ip rule del pref 490 2>/dev/null; do :; done
    while ip rule del pref 5210 2>/dev/null; do :; done
    while ip rule del pref 5270 2>/dev/null; do :; done
    ip rule add fwmark 0xa38 lookup 20 pref 490
    ip rule add fwmark 0x80000/0xff0000 lookup main pref 5210
    ip rule add lookup 52 pref 5270
    owner_before=$(snapshot_owner_state)
    while ip rule del pref 500  2>/dev/null; do :; done
    while ip rule del pref 1000 2>/dev/null; do :; done
    while ip rule del pref 1500 2>/dev/null; do :; done
    while ip rule del pref 1150 2>/dev/null; do :; done
    while ip rule del pref 3000 2>/dev/null; do :; done
    ip route flush table "$CN_TABLE" 2>/dev/null || true
    iptables -t mangle -F 2>/dev/null || true
    rm -f "$WORK/last-applied"
    # `ip route show` on an empty table exits 2, and under `pipefail` that used
    # to kill the run at the first count — after the reset, before a single rule
    # had gone back. A cold boot is exactly that state.
    rc=$(run_status 0)
    [ "$rc" -eq 0 ] && ok "reconfigure exits clean from a cold start" \
                    || bad "reconfigure exited $rc from a cold start"
    [ "$(count 1000)" -gt 0 ] && ok "1000 rebuilt from nothing ($(count 1000) rules)" \
                              || bad "1000 still empty after a cold start"
    [ "$(count 1150)" -gt 0 ] && ok "1150 rebuilt from nothing ($(count 1150) rules)" \
                              || bad "1150 still empty after a cold start"
    [ "$(snapshot_owner_state)" = "$owner_before" ] \
        && ok "cold boot preserves tunnel-owned tables and rules" \
        || bad "cold boot modified tunnel-owned tables or rules"
    [ -s "$WORK/last-applied" ] && ok "state written only after a clean run" \
                                || bad "no state file after a clean run"

    head_ "offline reconciliation and wired failover while Wi-Fi has no IPv4"
    # Production runs network-reconfigure with no positional IFACE argument. When all physical
    # links are down, both physical_device() and wireless_device() are empty; reconciliation must
    # complete without crashing iptables with an empty -o interface and without sleeping 20s.
    ip link set wlan0 down
    ip link set enp1s0 down
    ip route flush table main dev wlan0 2>/dev/null || true
    ip route flush table main dev enp1s0 2>/dev/null || true
    local before_offline took_offline offline_rc
    before_offline=$EPOCHREALTIME
    FORCE=1 NSTEST=1 NETWORK_RECONFIGURE_LOCKED=1 \
        WPA_CLI_OVERRIDE="$WORK/wpa_cli" PROBE_OVERRIDE="$WORK/probe" \
        bash "$SCRIPT" >/dev/null 2>&1
    offline_rc=$?
    took_offline=$(awk -v a="$before_offline" -v b="$EPOCHREALTIME" 'BEGIN { printf "%.1f", b - a }')
    [ "$offline_rc" -eq 0 ] \
        && ok "offline reconciliation with no UP physical links exits clean" \
        || bad "offline reconciliation exited $offline_rc"
    awk -v t="$took_offline" 'BEGIN { exit !(t < 3) }' \
        && ok "offline reconciliation does not stall (${took_offline}s)" \
        || bad "offline reconciliation stalled for ${took_offline}s"

    # Wi-Fi associated (UP) with no IPv4 lease while USB tethering (enp1s0) comes up with a
    # working gateway: wired default route and CN NAT must land immediately, without 20s DHCP
    # waits or captive-portal curl probes on IP-less wlan0.
    ip addr flush dev wlan0
    ip link set wlan0 up
    : > "$WORK/lease"
    ip addr flush dev enp1s0
    ip addr add 10.192.253.175/24 dev enp1s0
    ip link set enp1s0 up
    printf '   3 router 10.192.253.242\n' > "$WORK/wired-lease"
    supplicant_says Unauthorized
    probe_verdict 0
    : > "$WORK/curl-calls"
    local before_tether took_tether tether_rc
    before_tether=$EPOCHREALTIME
    FORCE=0 NSTEST=1 NETWORK_RECONFIGURE_LOCKED=1 \
        WPA_CLI_OVERRIDE="$WORK/wpa_cli" PROBE_OVERRIDE="$WORK/probe" \
        bash "$SCRIPT" >/dev/null 2>&1
    tether_rc=$?
    took_tether=$(awk -v a="$before_tether" -v b="$EPOCHREALTIME" 'BEGIN { printf "%.1f", b - a }')
    [ "$tether_rc" -eq 0 ] \
        && ok "wired failover with IP-less Wi-Fi exits clean" \
        || bad "wired failover with IP-less Wi-Fi exited $tether_rc"
    awk -v t="$took_tether" 'BEGIN { exit !(t < 3) }' \
        && ok "wired failover does not wait on IP-less Wi-Fi (${took_tether}s)" \
        || bad "wired failover stalled for ${took_tether}s"
    if ip -4 route show table main default | grep -Fq 'default via 10.192.253.242 dev enp1s0 metric 100'; then
        ok "wired tether earns main's default route immediately"
    else
        bad "wired tether got no default route: $(ip -4 route show table main default)"
    fi
    if iptables -t nat -S POSTROUTING | grep -Eq -- '^-A POSTROUTING -o enp1s0 -m mark --mark 0x2(/0xffffffff)? -j MASQUERADE$'; then
        ok "CN source NAT switches to the wired tether"
    else
        bad "CN source NAT did not switch to enp1s0: $(iptables -t nat -S POSTROUTING)"
    fi
    if [ ! -s "$WORK/curl-calls" ]; then
        ok "IP-less Wi-Fi is not probed for captive portals"
    else
        bad "IP-less Wi-Fi triggered captive-portal probes: $(cat "$WORK/curl-calls")"
    fi

    head_ "carrier loss skips probes and uplink recovery clears SmartDNS prohibit"
    # Restore a healthy wireless uplink with a resolved link-local pin, then simulate a
    # resume Lost-carrier event where the old IPv4 lease and default route are momentarily
    # still present on wlan0.
    ip link set enp1s0 down
    ip addr flush dev enp1s0
    ip route flush table main dev enp1s0 2>/dev/null || true
    ip addr replace 10.36.48.162/20 dev wlan0
    ip link set wlan0 up
    ip link set wlan0 carrier on
    ip route replace 10.36.48.1/32 dev wlan0 scope link
    ip route replace default via 10.36.48.1 dev wlan0
    printf '   6 domain name server 202.152.254.65\n' > "$WORK/lease"
    printf 'portal.hotel.test\n' > "$WORK/direct.conf"
    run_script 0 >/dev/null

    # Steady-state rerun must not restart SmartDNS.
    : > "$WORK/systemctl-calls"
    run_script 0 >/dev/null
    if ! grep -Fq 'restart smartdns' "$WORK/systemctl-calls"; then
        ok "steady-state wireless uplink does not restart SmartDNS"
    else
        bad "steady-state wireless uplink restarted SmartDNS: $(cat "$WORK/systemctl-calls")"
    fi

    # Lost carrier while old IPv4 address + default route are still attached: must skip
    # curl/resolver probes, keep the cached link-local pin, and not restart SmartDNS while down.
    ip link set wlan0 carrier off
    : > "$WORK/curl-calls"
    : > "$WORK/resolver-calls"
    : > "$WORK/systemctl-calls"
    run_script 0 >/dev/null
    if [ ! -s "$WORK/curl-calls" ] &&
       [ ! -s "$WORK/resolver-calls" ] &&
       ip -4 route show table main proto 66 | grep -Fq '198.51.100.9' &&
       ! grep -Fq 'restart smartdns' "$WORK/systemctl-calls"; then
        ok "carrier-less Wi-Fi skips probes, keeps pins, and does not restart SmartDNS"
    else
        bad "carrier-less Wi-Fi misbehaved: curl=$(cat "$WORK/curl-calls") resolver=$(cat "$WORK/resolver-calls") systemctl=$(cat "$WORK/systemctl-calls")"
    fi

    # Carrier returns on the exact same gateway/IP: must restart SmartDNS exactly once to
    # clear its hardcoded 5s upstream prohibit window — and do so BEFORE captive-portal curl
    # probes run so the probes themselves do not stall on SERVFAIL.
    ip link set wlan0 carrier on
    : > "$WORK/systemctl-calls"
    : > "$WORK/event-order"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'restart smartdns' "$WORK/systemctl-calls")" -eq 1 ] &&
       awk '
           /^systemctl:restart smartdns$/ && !dns { dns = NR }
           /^curl:/ && !curl { curl = NR }
           END { exit !(dns > 0 && curl > 0 && dns < curl) }
       ' "$WORK/event-order"; then
        ok "uplink recovery restarts SmartDNS once before captive-portal curl probes"
    else
        bad "uplink recovery SmartDNS ordering wrong: calls=$(cat "$WORK/systemctl-calls") order=$(cat "$WORK/event-order")"
    fi

    # Following steady-state run must not restart SmartDNS again.
    : > "$WORK/systemctl-calls"
    run_script 0 >/dev/null
    if ! grep -Fq 'restart smartdns' "$WORK/systemctl-calls"; then
        ok "post-recovery steady state does not restart SmartDNS"
    else
        bad "post-recovery steady state restarted SmartDNS: $(cat "$WORK/systemctl-calls")"
    fi

    # Direct gateway switch (roaming without an observed offline event) restarts SmartDNS once.
    ip route replace 10.36.48.2/32 dev wlan0 scope link
    ip route replace default via 10.36.48.2 dev wlan0
    : > "$WORK/systemctl-calls"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'restart smartdns' "$WORK/systemctl-calls")" -eq 1 ]; then
        ok "gateway switch restarts SmartDNS once"
    else
        bad "gateway switch expected 1 SmartDNS restart, got: $(cat "$WORK/systemctl-calls")"
    fi

    head_ "adaptive CN acceleration by physical uplink locality"
    # Prepare a stub uplink-IP probe that records invocations and returns the IP in $WORK/uplink-ip.
    cat >"$WORK/uplink-ip-probe" <<'STUB'
#!/usr/bin/env bash
printf '%s\n' "$*" >> "$(dirname "$0")/uplink-probe-calls"
ip=$(cat "$(dirname "$0")/uplink-ip" 2>/dev/null || true)
[ -n "$ip" ] || exit 1
printf '%s\n' "$ip"
STUB
    chmod 755 "$WORK/uplink-ip-probe"
    printf 'route add 1.0.1.0/24 via GATEWAY table cn\nroute add 1.0.2.0/23 via GATEWAY table cn\n' > "$WORK/routefile"
    rm -f "$WORK/uplink-locality"

    # 1. Overseas physical IP (outside routefile) disables cn_direct and removes pref 1500/1501.
    printf '202.77.118.4\n' > "$WORK/uplink-ip"
    : > "$WORK/uplink-probe-calls"
    run_script 0 >/dev/null
    if [ -z "$(cn_entries)" ] && [ "$(count 1500)" -eq 0 ] && [ "$(count 1501)" -eq 0 ] &&
       [ "$(wc -l < "$WORK/uplink-probe-calls")" -eq 1 ]; then
        ok "overseas physical uplink disables CN acceleration and removes pref 1500/1501"
    else
        bad "overseas uplink left CN active: cn=$(cn_entries) 1500=$(count 1500) 1501=$(count 1501) probes=$(wc -l < "$WORK/uplink-probe-calls")"
    fi

    # 2. Steady-state rerun on the same association uses cached locality (0 probes) and keeps CN off.
    : > "$WORK/uplink-probe-calls"
    run_script 0 >/dev/null
    if [ -z "$(cn_entries)" ] && [ "$(count 1500)" -eq 0 ] &&
       [ "$(wc -l < "$WORK/uplink-probe-calls")" -eq 0 ]; then
        ok "steady-state overseas rerun uses cached locality without re-probing"
    else
        bad "steady-state overseas rerun misbehaved: probes=$(wc -l < "$WORK/uplink-probe-calls") cn=$(cn_entries)"
    fi

    # 3. Updating routefile while overseas still keeps CN acceleration disabled.
    printf '1.0.1.0/24\n1.0.2.0/23\n1.0.8.0/21\n' > "$WORK/routefile"
    : > "$WORK/uplink-probe-calls"
    run_script 0 >/dev/null
    if [ -z "$(cn_entries)" ] && [ "$(count 1500)" -eq 0 ] &&
       [ "$(wc -l < "$WORK/uplink-probe-calls")" -eq 0 ]; then
        ok "routefile update while overseas keeps CN acceleration disabled"
    else
        bad "routefile update while overseas re-enabled CN: cn=$(cn_entries) 1500=$(count 1500)"
    fi

    # 4. Roaming onto a CN gateway invalidates cache, probes fresh, and re-enables CN acceleration.
    ip route replace 10.36.48.3/32 dev wlan0 scope link
    ip route replace default via 10.36.48.3 dev wlan0
    printf '1.0.1.42\n' > "$WORK/uplink-ip"
    : > "$WORK/uplink-probe-calls"
    run_script 0 >/dev/null
    if cn_contains 1.0.1.42 && [ "$(count 1500)" -eq 1 ] && [ "$(count 1501)" -eq 1 ] &&
       [ "$(wc -l < "$WORK/uplink-probe-calls")" -eq 1 ]; then
        ok "roaming onto a CN physical uplink re-enables CN acceleration and pref 1500/1501"
    else
        bad "CN roam failed to re-enable CN: cn=$(cn_entries) 1500=$(count 1500) 1501=$(count 1501) probes=$(wc -l < "$WORK/uplink-probe-calls")"
    fi

    # 5. FORCE=1 bypasses locality cache and re-probes immediately on the same association.
    printf '202.77.118.4\n' > "$WORK/uplink-ip"
    : > "$WORK/uplink-probe-calls"
    run_script 1 >/dev/null
    if [ -z "$(cn_entries)" ] && [ "$(count 1500)" -eq 0 ] &&
       [ "$(wc -l < "$WORK/uplink-probe-calls")" -eq 1 ]; then
        ok "FORCE=1 re-probes uplink locality on the same association"
    else
        bad "FORCE=1 did not re-probe locality: cn=$(cn_entries) probes=$(wc -l < "$WORK/uplink-probe-calls")"
    fi

    # 6. Inconclusive probe on a new association does not cache unknown and keeps CN usable.
    ip route replace 10.36.48.4/32 dev wlan0 scope link
    ip route replace default via 10.36.48.4 dev wlan0
    : > "$WORK/uplink-ip"
    : > "$WORK/uplink-probe-calls"
    run_script 0 >/dev/null
    if cn_contains 1.0.1.42 && [ "$(count 1500)" -eq 1 ] && [ ! -e "$WORK/uplink-locality" ]; then
        ok "inconclusive locality probe is not cached and keeps CN acceleration available"
    else
        bad "inconclusive probe misbehaved: cn=$(cn_entries) locality_exists=$(test -e "$WORK/uplink-locality" && echo yes || echo no)"
    fi

    # 7. FORCE=1 with a transient inconclusive probe on an already-cached overseas uplink must
    # preserve the cached overseas classification rather than leaking CN direct traffic.
    printf '202.77.118.4\n' > "$WORK/uplink-ip"
    run_script 0 >/dev/null
    : > "$WORK/uplink-ip"
    : > "$WORK/uplink-probe-calls"
    run_script 1 >/dev/null
    if [ -z "$(cn_entries)" ] && [ "$(count 1500)" -eq 0 ] &&
       [ "$(wc -l < "$WORK/uplink-probe-calls")" -eq 1 ] &&
       grep -Fq $'\t202.77.118.4\toverseas' "$WORK/uplink-locality"; then
        ok "FORCE=1 inconclusive probe preserves cached overseas locality"
    else
        bad "FORCE=1 inconclusive probe leaked CN or desynced cache: cn=$(cn_entries) cache=$(cat "$WORK/uplink-locality" 2>/dev/null || true)"
    fi

    # 8. Dual-interface: captive Wi-Fi + lower-metric wired uplink probes wired with wired DNS,
    # keys cache on wired uplink identity, and re-probes when the wired gateway changes.
    ip addr replace 10.192.253.175/24 dev enp1s0
    ip link set enp1s0 up
    ip link set enp1s0 carrier on
    printf '   3 router 10.192.253.242\n   6 domain name server 10.192.253.53\n' > "$WORK/wired-lease"
    ip route del default dev wlan0 2>/dev/null || true
    ip route replace default via 10.192.253.242 dev enp1s0 metric 100
    ip route replace default via 10.36.48.4 dev wlan0 metric 600
    printf 'http://portal.hotel.test/login\n' > "$WORK/portal-redirect"
    printf '1.0.1.88\n' > "$WORK/uplink-ip"
    : > "$WORK/uplink-probe-calls"
    FORCE=0 NSTEST=1 NETWORK_RECONFIGURE_LOCKED=1 \
        WPA_CLI_OVERRIDE="$WORK/wpa_cli" PROBE_OVERRIDE="$WORK/probe" \
        bash "$SCRIPT" >/dev/null 2>&1
    if cn_contains 1.0.1.88 && [ "$(count 1500)" -eq 1 ] &&
       grep -Fq -- '--interface enp1s0' "$WORK/uplink-probe-calls" &&
       grep -Fq -- '--dns 10.192.253.53' "$WORK/uplink-probe-calls" &&
       ! grep -Fq -- '--dns 202.152.254.65' "$WORK/uplink-probe-calls" &&
       grep -Fq 'enp1s0|||10.192.253.242' "$WORK/uplink-locality"; then
        ok "dual-interface wired default probes wired uplink with wired DNS and its own cache key"
    else
        bad "dual-interface wired locality failed: calls=$(cat "$WORK/uplink-probe-calls") cache=$(cat "$WORK/uplink-locality" 2>/dev/null || true)"
    fi

    # Switching wired gateway while Wi-Fi is unchanged must invalidate cache and re-probe.
    printf '   3 router 10.192.253.243\n   6 domain name server 10.192.253.53\n' > "$WORK/wired-lease"
    ip route replace default via 10.192.253.243 dev enp1s0 metric 100
    printf '202.77.118.4\n' > "$WORK/uplink-ip"
    : > "$WORK/uplink-probe-calls"
    FORCE=0 NSTEST=1 NETWORK_RECONFIGURE_LOCKED=1 \
        WPA_CLI_OVERRIDE="$WORK/wpa_cli" PROBE_OVERRIDE="$WORK/probe" \
        bash "$SCRIPT" >/dev/null 2>&1
    if [ -z "$(cn_entries)" ] && [ "$(count 1500)" -eq 0 ] &&
       [ "$(wc -l < "$WORK/uplink-probe-calls")" -eq 1 ] &&
       grep -Fq 'enp1s0|||10.192.253.243' "$WORK/uplink-locality"; then
        ok "wired gateway switch while Wi-Fi is unchanged invalidates locality cache and re-probes"
    else
        bad "wired gateway switch kept stale cache: calls=$(cat "$WORK/uplink-probe-calls") cache=$(cat "$WORK/uplink-locality" 2>/dev/null || true)"
    fi

    # 9. Going offline clears the cached uplink locality file so network-status is never stale.
    ip link set enp1s0 down
    ip link set wlan0 down
    ip route flush table main dev enp1s0 2>/dev/null || true
    ip route flush table main dev wlan0 2>/dev/null || true
    FORCE=0 NSTEST=1 NETWORK_RECONFIGURE_LOCKED=1 \
        WPA_CLI_OVERRIDE="$WORK/wpa_cli" PROBE_OVERRIDE="$WORK/probe" \
        bash "$SCRIPT" >/dev/null 2>&1
    if [ ! -e "$WORK/uplink-locality" ]; then
        ok "offline reconciliation clears stale uplink locality state"
    else
        bad "offline reconciliation left stale uplink locality state: $(cat "$WORK/uplink-locality")"
    fi
    rm -f "$WORK/uplink-ip-probe" "$WORK/uplink-ip" "$WORK/uplink-locality" "$WORK/portal-redirect"

    head_ "ioa-netns uplink-change notification"
    cat >"$WORK/ioa-netns-helper" <<'STUB'
#!/usr/bin/env bash
dir=$(dirname "$0")
printf '%s\n' "$*" >> "$dir/ioa-netns-calls"
printf 'ioa-netns:%s\n' "$*" >> "$dir/event-order"
if [ -e "$dir/ioa-netns-fail" ]; then
    exit 1
fi
STUB
    chmod 755 "$WORK/ioa-netns-helper"
    rm -f "$WORK/ioa-netns-uplink" "$WORK/ioa-netns-fail" "$WORK/iw-link"
    supplicant_says Unauthorized
    probe_verdict 0
    ip link set enp1s0 down 2>/dev/null || true
    ip route flush table main dev enp1s0 2>/dev/null || true
    ip link set wlan0 up
    ip link set wlan0 carrier on
    ip addr replace 10.79.132.10/24 dev wlan0
    ip route replace 10.79.132.1/32 dev wlan0 scope link
    ip route replace default via 10.79.132.1 dev wlan0
    printf 'Connected to aa:bb:cc:dd:ee:01 (on wlan0)\n\tSSID: Tencent-WiFi\n' > "$WORK/iw-link"

    # 1. First usable uplink notifies ioa-netns once, after SmartDNS restart.
    : > "$WORK/ioa-netns-calls"
    : > "$WORK/event-order"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'notify' "$WORK/ioa-netns-calls")" -eq 1 ] &&
       awk '/^systemctl:restart smartdns$/ { dns = NR } /^ioa-netns:notify$/ { n = NR } END { exit !(dns && n && dns < n) }' \
           "$WORK/event-order"; then
        ok "first usable uplink notifies ioa-netns once after SmartDNS restart"
    else
        bad "first usable uplink notify ordering failed: calls=$(cat "$WORK/ioa-netns-calls") order=$(cat "$WORK/event-order")"
    fi

    # 2. Steady-state rerun (no change) does not notify.
    : > "$WORK/ioa-netns-calls"
    run_script 0 >/dev/null
    if [ ! -s "$WORK/ioa-netns-calls" ]; then
        ok "steady-state rerun does not notify ioa-netns"
    else
        bad "steady-state rerun unexpectedly notified ioa-netns: $(cat "$WORK/ioa-netns-calls")"
    fi

    # 3. Same-SSID roaming (new BSSID, even across a brief offline gap) does NOT notify.
    ip link set wlan0 carrier off
    ip route del default dev wlan0 2>/dev/null || true
    : > "$WORK/ioa-netns-calls"
    run_script 0 >/dev/null
    ip link set wlan0 carrier on
    ip route replace default via 10.79.132.1 dev wlan0
    printf 'Connected to aa:bb:cc:dd:ee:02 (on wlan0)\n\tSSID: Tencent-WiFi\n' > "$WORK/iw-link"
    run_script 0 >/dev/null
    if [ ! -s "$WORK/ioa-netns-calls" ]; then
        ok "same-SSID/same-gateway roam (even across carrier loss) does not notify ioa-netns"
    else
        bad "same-SSID roam unexpectedly notified ioa-netns: $(cat "$WORK/ioa-netns-calls")"
    fi

    # 4. Cross-network switch after offline gap (office Wi-Fi -> phone hotspot) notifies once.
    ip link set wlan0 carrier off
    ip route del default dev wlan0 2>/dev/null || true
    run_script 0 >/dev/null
    ip link set wlan0 carrier on
    ip addr replace 10.54.227.172/24 dev wlan0
    ip route replace 10.54.227.34/32 dev wlan0 scope link
    ip route replace default via 10.54.227.34 dev wlan0
    printf 'Connected to ea:3e:a4:d5:4c:2f (on wlan0)\n\tSSID: abk80\n' > "$WORK/iw-link"
    : > "$WORK/ioa-netns-calls"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'notify' "$WORK/ioa-netns-calls")" -eq 1 ]; then
        ok "cross-network switch to new gateway/SSID notifies ioa-netns once"
    else
        bad "cross-network switch expected 1 notify, got: $(cat "$WORK/ioa-netns-calls")"
    fi

    # 5. Same gateway on a different SSID still notifies once.
    printf 'Connected to 11:22:33:44:55:66 (on wlan0)\n\tSSID: HotelWiFi\n' > "$WORK/iw-link"
    : > "$WORK/ioa-netns-calls"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'notify' "$WORK/ioa-netns-calls")" -eq 1 ]; then
        ok "different SSID with same gateway still notifies ioa-netns once"
    else
        bad "different SSID expected 1 notify, got: $(cat "$WORK/ioa-netns-calls")"
    fi

    # 6. Office wired 802.1X entry (even with Wi-Fi offline and no internet on wire) notifies once,
    #    and unplugging back to external Wi-Fi notifies once.
    ip link set wlan0 carrier off
    ip route del default dev wlan0 2>/dev/null || true
    ip link set enp1s0 up
    ip link set enp1s0 carrier on
    ip addr replace 10.192.253.175/24 dev enp1s0
    printf '   3 router 10.192.253.242\n   6 domain name server 10.76.9.15\n' > "$WORK/wired-lease"
    supplicant_says Authorized
    probe_verdict 1
    : > "$WORK/ioa-netns-calls"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'notify' "$WORK/ioa-netns-calls")" -eq 1 ] &&
       grep -Fxq 'office|enp1s0|10.192.253.242' "$WORK/ioa-netns-uplink"; then
        ok "office wired 802.1X entry notifies ioa-netns even when Wi-Fi is down"
    else
        bad "office entry notify failed: calls=$(cat "$WORK/ioa-netns-calls") state=$(cat "$WORK/ioa-netns-uplink" 2>/dev/null || true)"
    fi

    supplicant_says Unauthorized
    probe_verdict 0
    ip link set enp1s0 down
    ip link set wlan0 carrier on
    ip route replace default via 10.54.227.34 dev wlan0
    : > "$WORK/ioa-netns-calls"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'notify' "$WORK/ioa-netns-calls")" -eq 1 ]; then
        ok "leaving office wired 802.1X to external Wi-Fi notifies ioa-netns once"
    else
        bad "office exit expected 1 notify, got: $(cat "$WORK/ioa-netns-calls")"
    fi

    # 7. Transient notify failure does not record the new key, so the next run retries.
    printf 'Connected to 77:88:99:aa:bb:cc (on wlan0)\n\tSSID: CafeWiFi\n' > "$WORK/iw-link"
    : > "$WORK/ioa-netns-fail"
    : > "$WORK/ioa-netns-calls"
    run_script 0 >/dev/null
    rm -f "$WORK/ioa-netns-fail"
    run_script 0 >/dev/null
    if [ "$(grep -Fxc 'notify' "$WORK/ioa-netns-calls")" -eq 2 ] &&
       grep -Fxq 'external|wlan0|10.54.227.34|CafeWiFi' "$WORK/ioa-netns-uplink"; then
        ok "transient ioa-netns notify failure does not poison state and retries on next run"
    else
        bad "notify retry failed: calls=$(cat "$WORK/ioa-netns-calls") state=$(cat "$WORK/ioa-netns-uplink" 2>/dev/null || true)"
    fi
    rm -f "$WORK/ioa-netns-helper" "$WORK/ioa-netns-uplink" "$WORK/ioa-netns-calls" "$WORK/iw-link"

    printf '\n\033[1m%s passed, %s failed\033[0m\n' "$pass" "$fail"
    [ "$fail" -eq 0 ]
}

# Never trust IN_NETNS by itself: a caller can forge it and otherwise run setup
# against the host. The outer process records both namespace identity forms and
# the inner process must differ in both before the first `ip` mutation.
current_netns_link=$(readlink /proc/self/ns/net) || exit 1
current_netns_inode=$(stat -Lc %i /proc/self/ns/net) || exit 1
if [ -n "${IN_NETNS:-}" ]; then
    host_netns_fd_link=$(readlink "/proc/self/fd/${HOST_NETNS_FD:-missing}" 2>/dev/null || true)
    host_netns_fd_inode=$(stat -Lc %i "/proc/self/fd/${HOST_NETNS_FD:-missing}" 2>/dev/null || true)
    if [ -z "${HOST_NETNS_LINK:-}" ] || [ -z "${HOST_NETNS_INODE:-}" ] ||
       [ "$host_netns_fd_link" != "$HOST_NETNS_LINK" ] ||
       [ "$host_netns_fd_inode" != "$HOST_NETNS_INODE" ] ||
       [ "$current_netns_link" = "$HOST_NETNS_LINK" ] ||
       [ "$current_netns_inode" = "$HOST_NETNS_INODE" ]; then
        echo "refusing to run without a verified network namespace" >&2
        exit 1
    fi
fi

host_test_state() {
    local table prefix
    for table in main cn cn_stage ioa 19 20 52 230 400; do
        for prefix in \
            10.20.0.0/16 100.12.34.0/24 192.0.2.0/24 \
            198.51.100.0/24 203.0.113.0/24
        do
            ip -4 route show table "$table" "$prefix" 2>/dev/null |
                sed "s|^|route $table |"
        done
    done
    ip -4 rule show 2>/dev/null |
        grep -E '10\.20|100\.12\.34|192\.0\.2|198\.51\.100|203\.0\.113' || true
    ip -br link show 2>/dev/null |
        grep -E '^(owner0|wired-peer|enp1s0|wlan0)[[:space:]]' || true
    ipset list ioa_intranet 2>/dev/null | sed 's/^/ipset /' || true
    iptables -t mangle -S NETMODE_IOA 2>/dev/null | sed 's/^/iptables /' || true
    iptables -t mangle -S NETMODE_IOA_NEXT 2>/dev/null | sed 's/^/iptables /' || true
}

# A fresh directory per run, owned by the invoking user and readable inside the
# namespace. Reusing a fixed path meant root-owned leftovers from an earlier run
# made the rebuild fail — and it failed *silently*, so the next run tested a
# stale copy and reported a pass for code that was never executed. A mutation
# test caught it: the delete path was disabled and all 12 checks still passed.
if [ -z "${IN_NETNS:-}" ]; then
    WORK=$(mktemp -d /tmp/nstest.XXXXXX) || exit 1
    export WORK
    if [ "${KEEP_WORK:-0}" = 1 ]; then
        trap 'printf "test artifacts: %s\n" "$WORK"' EXIT
    else
        trap 'rm -rf "$WORK"' EXIT
    fi
    # `unshare -r` maps the caller to nobody inside the namespace, so everything
    # it must read or execute has to be world-accessible from out here.
    chmod 755 "$WORK"
    build_under_test || { echo "could not build the script under test"; exit 1; }
    [ -s "$WORK/nr-under-test" ] || { echo "the built copy is empty"; exit 1; }
    # Copied out here, where the repository is still readable, so the namespace exercises the
    # fragment that actually ships instead of a stub written to match the assertions.
    cp "$REPO"/network/smartdns/office.conf "$WORK/office.conf" || exit 1
    chmod 644 "$WORK/office.conf"
    # The base config for the same reason: the office overrides are derived from its tunnel-resolver
    # domains, so a stub would only prove the derivation works on whatever the stub happens to list.
    cp "$REPO"/network/smartdns/smartdns.conf "$WORK/smartdns-base.conf" || exit 1
    chmod 644 "$WORK/smartdns-base.conf"
    exec 9</proc/self/ns/net
    export HOST_NETNS_FD=9
    export HOST_NETNS_LINK=$current_netns_link
    export HOST_NETNS_INODE=$current_netns_inode
    host_before=$(host_test_state)
    set +e
    unshare -rn --mount bash -c \
        "mount -t tmpfs none /run 2>/dev/null || true; IN_NETNS=1 WORK='$WORK' bash '$0'"
    child_rc=$?
    set -e
    host_after=$(host_test_state)
    if [ "$host_after" != "$host_before" ]; then
        echo 'network namespace test changed host networking state' >&2
        diff -u <(printf '%s\n' "$host_before") <(printf '%s\n' "$host_after") >&2 || true
        exit 2
    fi
    exit "$child_rc"
fi

SCRIPT="$WORK/nr-under-test"
mount --bind "$WORK" /etc/iproute2 || exit 1
main
