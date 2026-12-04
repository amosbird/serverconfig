#!/usr/bin/env bash
# Behavioural fixture for the per-association lease reassertion.
#
# The stubs take the repair that works as a parameter (FIXED_BY), because different segments need
# different repairs: usually a full DHCP, occasionally only a reassociation. The ladder is renew, full
# DHCP, then reassociate followed by another full DHCP. Acting is recorded before it happens, because
# every repair changes link state and retriggers the hook.
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
SCRIPT="$ROOT/scripts/network-dhcp-refresh"
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

fail=0
check() {
    local description=$1 expected=$2 actual=$3
    if [ "$expected" = "$actual" ]; then
        printf 'OK   %s\n' "$description"
    else
        printf 'FAIL %s\n     expected: %s\n     got:      %s\n' \
            "$description" "$expected" "$actual" >&2
        fail=1
    fi
}

mkdir -p "$WORK/bin"
# Only mutating calls are recorded as actions. `dhcp-lease` is a read of the lease this hook is
# acting on, so counting it would make every assertion about the repair ladder drift by however
# many witnesses happened to be consulted.
cat >"$WORK/bin/networkctl" <<'SH'
#!/bin/sh
case "$1" in
    dhcp-lease)
        [ -r "$LEASE_FILE" ] || exit 1
        cat "$LEASE_FILE"
        exit 0
        ;;
esac
printf '%s\n' "$*" >>"$ACTION_LOG"
case "$1" in
    renew) [ -z "$RENEW_FAILS" ] || exit 1 ;;
    reconfigure)
        [ -z "$RECONFIGURE_FAILS" ] || exit 1
        [ "$FIXED_BY" != reconfigure ] || {
            printf '%s' "$GRANT_ADDR" >"$ADDR_FILE"
            printf 1 >"$ARP_ANSWERS"
            printf 1 >"$FORWARDING"
        }
        # reconfigure2: only a lease taken after a reassociation works.
        [ "$FIXED_BY" != reconfigure2 ] || [ ! -e "$REASSOCIATED_MARK" ] || {
            printf '%s' "$GRANT_ADDR" >"$ADDR_FILE"
            printf 1 >"$ARP_ANSWERS"
            printf 1 >"$FORWARDING"
        }
        ;;
esac
SH
cat >"$WORK/bin/iwctl" <<'SH'
#!/bin/sh
if [ "$3" = show ]; then
    if [ -n "${SCAN_POLLS_FILE:-}" ] && [ -r "$SCAN_POLLS_FILE" ]; then
        left=$(cat "$SCAN_POLLS_FILE")
        if [ "$left" -gt 0 ]; then
            printf '%s\n' "$((left - 1))" >"$SCAN_POLLS_FILE"
            printf '            Scanning              yes\n'
            exit 0
        fi
    fi
    printf '            Scanning              no\n'
    exit 0
fi
printf 'iwctl %s\n' "$*" >>"$ACTION_LOG"
[ -z "$IWCTL_FAILS" ] || exit 1
[ "$3" != connect ] || : >"$REASSOCIATED_MARK"
if [ "$3" = connect ] && [ -n "${REASSOC_BSSID:-}" ]; then
    [ -z "${REASSOC_UPTIME:-}" ] || printf '%s.42 %s.00\n' "$REASSOC_UPTIME" "$REASSOC_UPTIME" >"$UPTIME_FILE_OVERRIDE"
    printf 'Station %s (on wlan0)\n\tinactive time:\t0 ms\n\tconnected time:\t0 seconds\n' \
        "$REASSOC_BSSID" >"$STATION_FILE"
fi
[ "$3" != connect ] || [ "$FIXED_BY" != reassociate ] || {
    printf '%s' "$GRANT_ADDR" >"$ADDR_FILE"
    printf 1 >"$ARP_ANSWERS"
    printf 1 >"$FORWARDING"
}
SH
cat >"$WORK/bin/iw" <<'SH'
#!/bin/sh
case "$*" in
    *"station dump"*)
        [ -r "$STATION_FILE" ] || exit 1
        cat "$STATION_FILE"
        ;;
    *link*) printf 'Connected to aa:bb:cc:dd:ee:01 (on wlan0)\n\tSSID: %s\n' "$LINK_SSID" ;;
esac
SH
cat >"$WORK/bin/ip" <<'SH'
#!/bin/sh
case "$*" in
    *"route show"*) printf 'default via 10.36.48.1 dev wlan0 proto dhcp src 10.36.55.44 metric 600\n' ;;
    # Only the off-link witness test asks for a route to a named address. The gateway is the one
    # address in play that is on this segment, and it is exactly what must be refused.
    *"route get"*)
        case "$*" in
            *"route get 10.36.48.1"*) printf '10.36.48.1 dev wlan0 src 10.36.55.44\n' ;;
            *) printf '%s via 10.36.48.1 dev wlan0 src 10.36.55.44\n' \
                   "$(printf '%s' "$*" | awk '{print $4}')" ;;
        esac
        ;;
    *) [ -r "$ADDR_FILE" ] && cat "$ADDR_FILE" || printf '%s' "$ADDR_OUTPUT" ;;
esac
SH
cat >"$WORK/bin/arping" <<'SH'
#!/bin/sh
[ "$(cat "$ARP_ANSWERS")" = 1 ]
SH
# The probe is the only thing that can tell forwarding from a gateway that merely answers ARP.
# `$FORWARDING` is the verdict for every witness, and `$FORWARDING_STATIC` optionally overrides it
# for the hardcoded one: a static target is a guess about the outside world and can be blocked on a
# segment that forwards perfectly well, which is the whole reason the two are told apart.
cat >"$WORK/bin/probe" <<'SH'
#!/bin/sh
printf 'probe %s\n' "$*" >>"$PROBE_LOG"
[ -z "$PROBE_UNPLACEABLE" ] || exit 2
# PROBE_HANG names a target that never answers: the probe sleeps far past its timeout, so only an
# early verdict from another witness can keep the run fast.
case "$*" in *"--target ${PROBE_HANG:-none} "*) echo $$ >>"$PROBE_PIDS"; exec sleep 30 ;; esac
verdict=$(cat "$FORWARDING")
case "$*" in
    *216.239.32.117*)
        [ -z "${FORWARDING_STATIC-}" ] || verdict=$(cat "$FORWARDING_STATIC")
        ;;
esac
[ "$verdict" = 1 ] || exit 1
SH
# Fixture associations must not reach the system journal, where they would look like real incidents,
# but the messages are the only place an inconclusive verdict is visible, so they are kept.
cat >"$WORK/bin/logger" <<'SH'
#!/bin/sh
printf '%s\n' "$*" >>"$LOGGER_LOG"
SH
chmod 755 "$WORK/bin"/*

ADDRESS='3: wlan0    inet 10.36.55.44/20 scope global wlan0'
# Two resolvers on a continuation line, the shape the awk state machine exists for.
LEASE="   6 domain name server 202.152.254.230\n                        202.152.254.65\n"
RENEW='renew wlan0'
REASSOCIATE='iwctl station wlan0 disconnect,iwctl station wlan0 connect Example WLAN'
RECONFIGURE='reconfigure wlan0'

associate() {
    printf 'Station %s (on wlan0)\n\tinactive time:\t0 ms\n\tconnected time:\t%s seconds\n' \
        "$1" "$2" >"$WORK/station"
}
disassociate() { rm -f "$WORK/station"; }
uptime_at() { printf '%s.42 %s.00\n' "$1" "$1" >"$WORK/uptime"; }
segment() { printf '%s' "$1" >"$WORK/arp"; printf '%s' "$2" >"$WORK/fwd"; }
lease() { printf '%b' "${1-$LEASE}" >"$WORK/lease"; }
lease
printf '   1 subnet mask 255.255.240.0\n   3 router 10.36.48.1\n' >"$WORK/lease-none"
: >"$WORK/logger"

run() {
    local rc=0
    local addr_file="${ADDR_FILE-$WORK/addr}"
    if [ -z "${ADDR_FILE+x}" ]; then
        printf '%s' "${ADDR_OUTPUT-$ADDRESS}" >"$addr_file"
    fi
    IW="$WORK/bin/iw" IP="$WORK/bin/ip" NETWORKCTL="$WORK/bin/networkctl" \
        ARPING="$WORK/bin/arping" IWCTL="$WORK/bin/iwctl" STATION_FILE="$WORK/station" \
        ADDR_OUTPUT="${ADDR_OUTPUT-$ADDRESS}" ADDR_FILE="$addr_file" GRANT_ADDR="$ADDRESS" \
        ACTION_LOG="$WORK/actions" \
        ARP_ANSWERS="$WORK/arp" FORWARDING="$WORK/fwd" PROBE="$WORK/bin/probe" \
        PROBE_LOG="$WORK/probes" PROBE_UNPLACEABLE="${PROBE_UNPLACEABLE-}" \
        PROBE_HANG="${PROBE_HANG-}" PROBE_PIDS="$WORK/probe-pids" \
        FORWARDING_STATIC="${FORWARDING_STATIC-}" LEASE_FILE="${LEASE_FILE-$WORK/lease}" \
        LOGGER_LOG="${LOGGER_LOG-$WORK/logger}" \
        FIXED_BY="${FIXED_BY-none}" REASSOCIATED_MARK="$WORK/reassociated-mark" \
        LINK_SSID="${LINK_SSID-Example WLAN}" \
        RENEW_FAILS="${RENEW_FAILS-}" RECONFIGURE_FAILS="${RECONFIGURE_FAILS-}" \
        IWCTL_FAILS="${IWCTL_FAILS-}" REASSOCIATE_COOLDOWN="${REASSOCIATE_COOLDOWN-20}" \
        RECONFIGURE_LOCK="${RECONFIGURE_LOCK-$WORK/reconfigure.lock}" \
        ACQUIRE_SETTLE="${ACQUIRE_SETTLE-1}" SCAN_SETTLE="${SCAN_SETTLE-0}" \
        RENEW_SETTLE="${RENEW_SETTLE-1}" REASSOCIATE_SETTLE="${REASSOCIATE_SETTLE-1}" \
        REASSOCIATE_GAP="${REASSOCIATE_GAP-0.05}" \
        RECONFIGURE_SETTLE="${RECONFIGURE_SETTLE-1}" POLL_INTERVAL=0.1 PATH="$WORK/bin:$PATH" \
        SCAN_POLLS_FILE="${SCAN_POLLS_FILE-}" REASSOC_BSSID="${REASSOC_BSSID-}" \
        REASSOC_UPTIME="${REASSOC_UPTIME-}" \
        UPTIME_FILE_OVERRIDE="$WORK/uptime" STATE_DIR_OVERRIDE="$WORK/state" \
        "$SCRIPT" wlan0 >/dev/null 2>&1 || rc=$?
    printf '%s' "$rc"
}
actions() {
    [ -r "$WORK/actions" ] || { printf ''; return; }
    paste -sd, <"$WORK/actions"
}
reset_actions() { rm -f "$WORK/actions" "$WORK/reassociated-mark"; }

# A lease that works on this segment needs the renew and nothing else.
segment 1 1
uptime_at 1000
associate aa:bb:cc:dd:ee:01 100
check 'working lease reasserted' 0 "$(run)"
check 'working lease needs only a renew' "$RENEW" "$(actions)"

# The same association must not be touched twice, including across the one-second jitter that
# `connected time` resolution introduces into the derived association start.
reset_actions
uptime_at 1005
associate aa:bb:cc:dd:ee:01 104
check 'unchanged association is a no-op' 0 "$(run)"
check 'unchanged association acts on nothing' '' "$(actions)"

# The common shape: forwarding is withheld until the controller relearns the address, which a full
# DHCP provides. It is tried before any reassociation, so the usual repair costs no link drop.
reset_actions
segment 0 0
uptime_at 1100
associate aa:bb:cc:dd:ee:11 2
check 'withheld forwarding is repaired by a full DHCP' 0 "$(FIXED_BY=reconfigure run)"
check 'full DHCP is tried before reassociating' "$RENEW,$RECONFIGURE" "$(actions)"

# The rarer shape: only rebuilding the association restores forwarding. The ladder reaches it after
# the full DHCP fails.
reset_actions
segment 0 0
uptime_at 1200
associate aa:bb:cc:dd:ee:02 2
check 'withheld forwarding is repaired' 0 "$(FIXED_BY=reassociate run)"
check 'reassociation follows a failed DHCP' "$RENEW,$RECONFIGURE,$REASSOCIATE" "$(actions)"

# Reassociating creates a new association, which retriggers this hook. The cooldown is the only thing
# between that and a reassociation loop, so an attempt inside it must be refused.
reset_actions
segment 0 0
uptime_at 1205
associate aa:bb:cc:dd:ee:05 3
check 'a second reassociation inside the cooldown is refused' 1 "$(FIXED_BY=reassociate run)"
check 'cooldown stops the ladder after DHCP' "$RENEW,$RECONFIGURE" "$(actions)"

# A segment that only works after both a reassociation and a fresh lease: the ladder ends with a
# second full DHCP after the reassociation.
reset_actions
segment 0 0
uptime_at 1400
associate aa:bb:cc:dd:ee:03 2
check 'reassociation plus a fresh lease is repaired' 0 "$(FIXED_BY=reconfigure2 run)"
check 'ladder ends with a full DHCP after reassociating' \
    "$RENEW,$RECONFIGURE,$REASSOCIATE,$RECONFIGURE" "$(actions)"

# A reassociation to the same BSSID resets connected time. The controller dropped the client context,
# so this is a new association even though the BSSID did not change.
reset_actions
segment 1 1
uptime_at 1600
associate aa:bb:cc:dd:ee:03 2
check 'reassociation to the same BSSID reasserts' 0 "$(run)"
check 'reassociation to the same BSSID renews' "$RENEW" "$(actions)"

# Nothing to do while disassociated, and the record must be dropped so reconnecting to the same BSSID
# at a similar uptime still counts as new.
reset_actions
disassociate
check 'disassociated is a no-op' 0 "$(run)"
check 'disassociated acts on nothing' '' "$(actions)"
if [ -e "$WORK/state/wlan0" ]; then
    echo 'FAIL disassociating leaves a stale association record' >&2
    fail=1
else
    echo 'OK   disassociating forgets the association'
fi

# An association with no IPv4 lease after ACQUIRE_SETTLE (e.g. IgnoreCarrierLoss=3s keeping
# networkd in DHCP backoff across a fast roam/reconnect) must be recovered by full DHCP without
# touching iwd or attempting a meaningless renew.
reset_actions
segment 0 0
uptime_at 1700
associate aa:bb:cc:dd:ee:04 4
check 'missing lease after fast roam is recovered by full DHCP' 0 \
    "$(ADDR_OUTPUT= FIXED_BY=reconfigure run)"
check 'missing lease skips renew and never touches iwd when DHCP succeeds' \
    "$RECONFIGURE" "$(actions)"

# A dead BSS that never answers DHCP escalates to disconnect + scan + connect + full DHCP so
# iwlwifi runs an uninterrupted full-band scan across 5GHz channels, and records the post-reassoc
# association so it does not loop or stall later unrelated link events (such as USB tethering).
reset_actions
segment 0 0
uptime_at 1740
associate aa:bb:cc:dd:ee:14 4
printf '2\n' >"$WORK/scan-polls"
check 'dead BSS with no DHCP is recovered by disconnected scan+reassociate+DHCP' 0 \
    "$(ADDR_OUTPUT= FIXED_BY=reconfigure2 SCAN_SETTLE=2 SCAN_POLLS_FILE=$WORK/scan-polls run)"
check 'missing lease ladder disconnects before scanning and reconnecting' \
    "$RECONFIGURE,iwctl station wlan0 disconnect,iwctl station wlan0 scan,iwctl station wlan0 connect Example WLAN,$RECONFIGURE" \
    "$(actions)"
check 'disconnected scan waited until Scanning became no' 0 "$(cat "$WORK/scan-polls")"
reset_actions
uptime_at 1742
associate aa:bb:cc:dd:ee:14 6
check 'handled missing-lease association is not retried' 0 "$(ADDR_OUTPUT= run)"
check 'handled missing-lease association acts on nothing' '' "$(actions)"

# When reassociation falls back to the same broken BSSID, the kernel resets `connected time` to 0
# (advancing the derived start timestamp past TOLERANCE). Recording the post-reassociation stamp
# ensures a later unrelated link change (e.g. plugging in USB tethering minutes later) exits
# immediately instead of re-running the full 20+s ladder and blocking network-reconfigure.
reset_actions
segment 0 0
uptime_at 1765
associate aa:bb:cc:dd:ee:16 1
check 'failed reassociation onto the same broken BSSID reports failure' 1 \
    "$(ADDR_OUTPUT= REASSOC_BSSID=aa:bb:cc:dd:ee:16 REASSOC_UPTIME=1779 run)"
reset_actions
uptime_at 1981
associate aa:bb:cc:dd:ee:16 202
check 'unrelated link change after failed reassociation is a no-op' 0 "$(ADDR_OUTPUT= run)"
check 'unrelated link change does not re-run recovery ladder' '' "$(actions)"

# Fresh association where networkd delivers the IPv4 lease on its own during ACQUIRE_SETTLE:
# wait for it instead of interrupting DORA with reconfigure or reassociate.
reset_actions
segment 1 1
uptime_at 2020
associate aa:bb:cc:dd:ee:15 0
delayed_addr=$WORK/delayed-addr
: >"$delayed_addr"
( sleep 0.3; printf '%s' "$ADDRESS" >"$delayed_addr" ) &
delay_pid=$!
check 'fresh association waits for networkd DHCP during ACQUIRE_SETTLE' 0 \
    "$(ADDR_FILE=$delayed_addr ACQUIRE_SETTLE=2 run)"
wait "$delay_pid" 2>/dev/null || true
check 'lease arriving during ACQUIRE_SETTLE does not trigger reconfigure or reassociate' \
    "$RENEW" "$(actions)"

# Past the cooldown the reassociation is available again.
reset_actions
segment 0 0
uptime_at 2050
associate aa:bb:cc:dd:ee:06 3
check 'reassociation is available past the cooldown' 0 "$(FIXED_BY=reassociate run)"
check 'ladder reassociates again past the cooldown' "$RENEW,$RECONFIGURE,$REASSOCIATE" "$(actions)"
# One attempt per association: retrying here would loop, because every step changes link state.
reset_actions
uptime_at 2052
associate aa:bb:cc:dd:ee:06 5
check 'a handled association is not retried' 0 "$(run)"
check 'no repair loop' '' "$(actions)"

# The cooldown is measured against /proc/uptime, which restarts at zero, so a stamp left by a longer
# previous boot sits in the future and never expires. While this state lived under /var/lib that
# refused every reassociation: in the 2026-09-18 19:10 blackhole the repair fired on each association
# and did nothing for three minutes, until the access point deauthenticated the client on its own.
reset_actions
segment 0 0
uptime_at 2100
printf '99999\n' >"$WORK/state/reassociated"
associate aa:bb:cc:dd:ee:0e 3
check 'a stamp from a previous boot is not a cooldown' 0 "$(FIXED_BY=reassociate run)"
check 'stale stamp still reassociates' "$RENEW,$RECONFIGURE,$REASSOCIATE" "$(actions)"

# When nothing recovers the segment, that must be reported rather than reported as success.
reset_actions
segment 0 0
uptime_at 2200
associate aa:bb:cc:dd:ee:07 3
check 'unrecoverable segment reports failure' 1 "$(run)"
check 'unrecoverable segment tried the whole ladder' \
    "$RENEW,$RECONFIGURE,$REASSOCIATE,$RECONFIGURE" "$(actions)"

# iwd being undrivable must not matter when DHCP alone repairs the segment.
reset_actions
segment 0 0
uptime_at 2300
associate aa:bb:cc:dd:ee:08 3
check 'unusable iwd does not block a DHCP repair' 0 "$(IWCTL_FAILS=1 FIXED_BY=reconfigure run)"
check 'a DHCP repair never touches iwd' "$RENEW,$RECONFIGURE" "$(actions)"

# A renew that cannot be delivered must not stop the escalation either.
reset_actions
segment 0 0
uptime_at 2400
associate aa:bb:cc:dd:ee:09 3
check 'undeliverable renew still escalates' 0 "$(RENEW_FAILS=1 FIXED_BY=reassociate run)"
check 'escalation follows a failed renew' "$RENEW,$RECONFIGURE,$REASSOCIATE" "$(actions)"

# The shape that made this hook report success in the middle of the 2026-09-18 13:20:17 outage: the
# controller answers ARP at layer two while refusing to route, so a gateway that replies proves only
# that the lease names the right segment. Escalation has to happen on the probe, not on the ARP reply.
reset_actions
segment 1 0
uptime_at 2500
associate aa:bb:cc:dd:ee:0b 3
check 'an answering gateway that does not forward is repaired' 0 "$(FIXED_BY=reassociate run)"
check 'forwarding failure escalates despite ARP' "$RENEW,$RECONFIGURE,$REASSOCIATE" "$(actions)"

# The probe must actually be consulted, otherwise the above passes for the wrong reason.
if [ -s "$WORK/probes" ]; then
    printf 'OK   forwarding is confirmed by a probe (%s calls)\n' "$(wc -l <"$WORK/probes")"
else
    echo 'FAIL forwarding was never probed; ARP alone decided the verdict' >&2
    fail=1
fi
# It has to be pinned to the physical path, or it can succeed through the tunnel it is meant to test.
if grep -q -- "--interface wlan0" "$WORK/probes" && grep -q -- '--mark 0x80000' "$WORK/probes" &&
    grep -q -- '--source 10.36.55.44' "$WORK/probes"; then
    echo 'OK   probe is pinned to the physical interface, source and mark'
else
    echo 'FAIL probe is not pinned to the physical path' >&2
    sed -n 1p "$WORK/probes" >&2
    fail=1
fi

# A probe that cannot be placed measured nothing. Reading that as failure would reassociate on every
# association whenever the probe itself is broken, so it must not be a verdict.
reset_actions
segment 1 0
uptime_at 2600
associate aa:bb:cc:dd:ee:0c 3
check 'an unplaceable probe does not trigger a repair' 0 "$(PROBE_UNPLACEABLE=1 run)"
check 'unplaceable probe acts only on the renew' "$RENEW" "$(actions)"

# 2026-09-29: a hardcoded witness cannot deny forwarding. 216.239.32.117 is Google, the country
# blocks it, and this hook reassociated the station for it every hour on the hour — the DHCP T1
# renewal retriggers the hook, so 72 spurious repairs accumulated over two days. A static target is
# an operator's guess about the outside world; the lease's own resolvers are not a guess.
reset_actions
segment 1 1
uptime_at 2700
associate aa:bb:cc:dd:ee:0f 3
# The lease advertises nothing, so the blocked static target is the only witness left, and it times
# out. `segment 1 1` keeps the general verdict healthy so this fails only for the static address.
printf '0' >"$WORK/fwd-static"
verdict_log="$WORK/logger-static"
: >"$verdict_log"
check 'a blocked static witness does not trigger a repair' 0 \
    "$(LEASE_FILE=$WORK/lease-none FORWARDING_STATIC=$WORK/fwd-static LOGGER_LOG=$verdict_log run)"
check 'blocked static witness acts only on the renew' "$RENEW" "$(actions)"
if grep -q 'only a static probe target denied forwarding' "$verdict_log"; then
    echo 'OK   an inconclusive verdict is reported rather than acted on'
else
    printf 'FAIL an inconclusive verdict was not reported: %s\n' \
        "$(cat "$verdict_log" 2>/dev/null)" >&2
    fail=1
fi

# The other half: a witness the network itself supplied *may* deny forwarding. Without this the
# change above would be indistinguishable from simply never repairing anything.
reset_actions
segment 1 0
uptime_at 2800
associate aa:bb:cc:dd:ee:10 3
check 'a lease witness still detects a real outage' 0 "$(FIXED_BY=reassociate run)"
check 'lease witness escalates when it should' "$RENEW,$RECONFIGURE,$REASSOCIATE" "$(actions)"

# The witness has to be a resolver the lease advertises, on the port a resolver answers on, and it
# has to be handed to the probe as the target. Matching the address alone would pass for a probe
# aimed at the wrong port, which would report a working segment as broken.
if grep -q -- '--target 202.152.254.230 --port 53' "$WORK/probes" &&
    grep -q -- '--target 202.152.254.65 --port 53' "$WORK/probes"; then
    echo 'OK   the lease resolvers are probed as witnesses'
else
    printf 'FAIL lease resolvers are not probed:\n' >&2
    sed -n 1,4p "$WORK/probes" >&2
    fail=1
fi
# And they must stay first, so a link that advertises resolvers never depends on the guess.
if [ "$(sed -n 1p "$WORK/probes")" != "$(sed -n 1p "$WORK/probes" | grep -F '202.152.254.230')" ]; then
    echo 'FAIL a static target was consulted before a lease witness' >&2
    fail=1
fi

# The repair reconnects to the SSID and lets iwd pick the BSS. Aiming it at a chosen BSSID needs
# iwd's StationDebug interface, which only exists in developer mode; enabling that replaced iwd's
# ExecStart and left the machine with no wireless at all, so the repair stays band-agnostic.
reset_actions
segment 1 0
uptime_at 2600
associate aa:bb:cc:dd:ee:0d 3
check 'a blackholed association is repaired by reassociating' 0 "$(FIXED_BY=reassociate run)"
check 'repair never addresses a BSSID directly' "$RENEW,$RECONFIGURE,$REASSOCIATE" "$(actions)"

# A repair must not interleave with a policy reconciliation. Both are started by the same change to
# /run/systemd/netif/links, and reassociating here tears down the link that reconciliation is building
# policy against, so the two have to share network-reconfigure's lock. Holding that lock elsewhere must
# therefore block the repair rather than let it proceed in parallel.
reset_actions
segment 1 1
uptime_at 2300
associate aa:bb:cc:dd:ee:0a 3
held=$WORK/held.lock
: >"$held"
flock "$held" sleep 3 &
holder=$!
sleep 0.3
before=$SECONDS
blocked=$(RECONFIGURE_LOCK="$held" run)
waited=$((SECONDS - before))
wait "$holder" 2>/dev/null || true
check 'repair waits for a held reconciliation lock' 0 "$blocked"
# Timing is the only thing that distinguishes taking the lock from ignoring it: without the flock this
# returns immediately instead of waiting out the two and a half seconds left on the holder.
if [ "$waited" -ge 2 ]; then
    printf 'OK   repair blocked for %ss rather than running in parallel\n' "$waited"
else
    printf 'FAIL repair did not wait for the reconciliation lock (returned in %ss)\n' "$waited" >&2
    fail=1
fi
check 'repair still acts once the lock is free' "$RENEW" "$(actions)"

# Witnesses are probed in parallel and the first handshake decides. A witness that never answers must
# not hold the verdict: one hung resolver plus one answering resolver is still an immediate "forwards",
# and the hung probe is killed rather than left behind.
reset_actions
segment 1 1
uptime_at 3000
associate aa:bb:cc:dd:ee:20 3
: >"$WORK/probe-pids"
before=$EPOCHREALTIME
check 'a hung witness does not block the verdict' 0 "$(PROBE_HANG=202.152.254.230 run)"
took=$(awk -v a="$before" -v b="$EPOCHREALTIME" 'BEGIN { printf "%.1f", b - a }')
check 'a hung witness still needs only the renew' "$RENEW" "$(actions)"
if awk -v t="$took" 'BEGIN { exit !(t < 3) }'; then
    printf 'OK   verdict arrived in %ss despite a 30s witness\n' "$took"
else
    printf 'FAIL verdict waited on the hung witness (%ss)\n' "$took" >&2
    fail=1
fi
sleep 0.2
leaked=0
while read -r pid; do
    [ -n "$pid" ] && kill -0 "$pid" 2>/dev/null && leaked=$((leaked + 1))
done <"$WORK/probe-pids"
if [ -s "$WORK/probe-pids" ] && [ "$leaked" -eq 0 ]; then
    echo 'OK   the losing probe is killed, not leaked'
else
    printf 'FAIL %s probe(s) left running after the verdict (pids: %s)\n' "$leaked" \
        "$(paste -sd' ' "$WORK/probe-pids")" >&2
    fail=1
fi

# Every step reports its elapsed time, so an outage can be timed from the journal alone.
reset_actions
segment 0 0
uptime_at 3100
associate aa:bb:cc:dd:ee:21 3
timing_log="$WORK/logger-timing"
: >"$timing_log"
check 'a timed repair succeeds' 0 "$(FIXED_BY=reconfigure LOGGER_LOG=$timing_log run)"
if grep -Eq 'not forwarding after renew \(\+[0-9]+\.[0-9]s\)' "$timing_log" &&
    grep -Eq 'full DHCP restored forwarding \(\+[0-9]+\.[0-9]s\)' "$timing_log"; then
    echo 'OK   each step is logged with its elapsed time'
else
    printf 'FAIL steps are not timed:\n%s\n' "$(cat "$timing_log")" >&2
    fail=1
fi

# A step is confirmed the moment it takes effect, not at the end of its settle window. With a 5s
# window and forwarding restored by the DHCP itself, the whole run must stay far below 5s.
reset_actions
segment 0 0
uptime_at 3200
associate aa:bb:cc:dd:ee:22 3
before=$EPOCHREALTIME
check 'a fast repair succeeds' 0 "$(FIXED_BY=reconfigure RECONFIGURE_SETTLE=5 run)"
took=$(awk -v a="$before" -v b="$EPOCHREALTIME" 'BEGIN { printf "%.1f", b - a }')
if awk -v t="$took" 'BEGIN { exit !(t < 3) }'; then
    printf 'OK   a repair is confirmed as soon as it lands (%ss)\n' "$took"
else
    printf 'FAIL the repair waited out its settle window (%ss)\n' "$took" >&2
    fail=1
fi

# ARP is a precondition, not decoration: a gateway that does not answer ARP means the lease names a
# gateway that is not on this segment, and a probe that happens to connect must not overrule that.
reset_actions
segment 0 1
uptime_at 3300
associate aa:bb:cc:dd:ee:23 3
check 'a silent gateway escalates even if a probe connects' 0 "$(FIXED_BY=reconfigure run)"
check 'silent gateway is not accepted on the probe alone' "$RENEW,$RECONFIGURE" "$(actions)"

# A healthy association is confirmed on the first poll. With a 5s renew window the run must still
# return at once; waiting out the window would delay every roam's policy reconciliation.
reset_actions
segment 1 1
uptime_at 3400
associate aa:bb:cc:dd:ee:24 3
before=$EPOCHREALTIME
check 'a healthy association is confirmed' 0 "$(RENEW_SETTLE=5 run)"
took=$(awk -v a="$before" -v b="$EPOCHREALTIME" 'BEGIN { printf "%.1f", b - a }')
if awk -v t="$took" 'BEGIN { exit !(t < 2) }'; then
    printf 'OK   a healthy association returns at once (%ss)\n' "$took"
else
    printf 'FAIL a healthy association waited out its window (%ss)\n' "$took" >&2
    fail=1
fi

exit "$fail"
