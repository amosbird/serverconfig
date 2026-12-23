#!/usr/bin/env bash
# shellcheck disable=SC2031 # sourced helpers use subshell functions; caller locals remain unchanged
set -euo pipefail
ROOT=$(cd "$(dirname "$0")/.." && pwd)
cd "$ROOT"

fail=0
IOA_SERVER='server 192.168.255.10 -group ioa -exclude-default-group'
reject() {
    local description="$1" pattern="$2"
    shift 2
    if grep -RInE "$pattern" "$@" >/tmp/network-static.$$ 2>/dev/null; then
        printf 'FAIL %s\n' "$description" >&2
        cat /tmp/network-static.$$ >&2
        fail=1
    else
        printf 'OK   %s\n' "$description"
    fi
    rm -f /tmp/network-static.$$
}

reject 'SmartDNS caching and nonzero TTL rewrites are disabled' \
    '^(prefetch-domain yes|serve-expired yes|rr-ttl-(min|max)[[:space:]]+[1-9])' \
    network/smartdns/smartdns.conf
for directive in \
    'cache-size 0' \
    'cache-persist no' \
    'prefetch-domain no' \
    'serve-expired no' \
    'rr-ttl-min 0' \
    'bind 127.0.0.1:53 -no-cache -no-serve-expired' \
    'bind-tcp 127.0.0.1:53 -no-cache -no-serve-expired'
do
    if [ "$(grep -Fxc "$directive" network/smartdns/smartdns.conf)" -ne 1 ]; then
        echo "FAIL SmartDNS cache directive is not unique: $directive" >&2
        fail=1
    fi
done

if [ "$(grep -Fxc "$IOA_SERVER" network/smartdns/smartdns.conf)" -ne 1 ]; then
    echo 'FAIL SmartDNS base config does not contain exactly one permanent IOA resolver' >&2
    fail=1
else
    echo 'OK   SmartDNS base config contains exactly one permanent IOA resolver'
fi
reject 'SmartDNS base config does not include a dynamic IOA fragment' \
    'conf-file[[:space:]]+/etc/smartdns/ioa-dns\.conf' network/smartdns/smartdns.conf
# The retired design rewrote an ioa-dns.conf fragment from tun0's address on every link event and
# restarted SmartDNS for nothing. The learned intranet resolvers in ioa-resolvers.conf are the
# opposite: derived from an office DHCP lease, persistent across reboots, and never read from tunnel
# state — which is why this rejects tunnel-derived IOA DNS specifically, not IOA DNS fragments.
reject 'production reconciler derives IOA DNS from tunnel state' \
    'ioa-dns\.conf|ip -4 -o addr show tun0' scripts/network-reconfigure
p_ioa=$(awk -F= '$1 == "P_IOA" {print $2; exit}' scripts/network-reconfigure)
# A source guard belongs nowhere in mangle POSTROUTING. That hook runs at priority -150, before
# srcnat at 100, so no packet has been through source NAT yet and there is no way to tell one the
# MASQUERADE is about to fix from one it will never see. Dropping on a foreign source there killed
# 19 healthy CN connections per 20 seconds when it was tried on 2026-09-18. Anything enforcing this
# invariant has to sit at a postrouting priority above srcnat, which iptables cannot express.
reject 'no source guard sits in mangle POSTROUTING, ahead of source NAT' \
    'iptables -t mangle -A POSTROUTING.*--src-type LOCAL' scripts/network-reconfigure
# CN acceleration is physical-only. A successful rule match whose main-table lookup finds no route
# continues at the next RPDB rule, which used to be Tailscale table 52. During DHCP replacement that
# moved a tailnet-sourced socket into table 52, created no-NAT conntrack state, and later leaked it
# onto wlan0. The lookup and stop are one adjacent band and must precede every tailnet fallback.
p_cn=$(awk -F= '$1 == "P_CN" {print $2; exit}' scripts/network-reconfigure)
p_cn_stop=$(awk -F= '$1 == "P_CN_STOP" {print $2; exit}' scripts/network-reconfigure)
p_tailnet=$(awk -F= '$1 == "P_TAILNET" {print $2; exit}' scripts/network-reconfigure)
if [ -z "$p_cn" ] || [ -z "$p_cn_stop" ] || [ -z "$p_tailnet" ] ||
   [ "$p_cn_stop" -ne "$((p_cn + 1))" ] || [ "$p_cn_stop" -ge "$p_tailnet" ] ||
   ! grep -Fq 'DESIRED_BANDS[$P_CN_STOP]="from all fwmark $CN_MARK prohibit"' \
        scripts/network-reconfigure; then
    echo 'FAIL CN direct lookup is not immediately fail-closed before Tailscale' >&2
    fail=1
else
    echo 'OK   CN direct lookup is immediately fail-closed before Tailscale'
fi
# tinyproxy opens connections on behalf of a tailnet client that has already resolved the
# destination, so domain classification never sees them. Its stable uid owner mark has to
# exclude tailnet replies, persist on the conntrack entry (so orphan FIN/ACK/RST packets after
# close() never miss `-m owner` and leak onto wlan0 with veth-ioa's 198.18.170.1 SNAT source),
# and precede the routefile mark; a cgroup path would go stale across a systemd stop/start.
# Marked traffic must also stop if table ioa has no route.
p_ioa_stop=$(awk -F= '$1 == "P_IOA_STOP" {print $2; exit}' scripts/network-reconfigure)
if [ -z "$p_ioa_stop" ] || [ "$p_ioa_stop" -ne "$((p_ioa + 1))" ] ||
   ! grep -Fq 'DESIRED_BANDS[$P_IOA_STOP]="from all fwmark $IOA_MARK prohibit"' \
        scripts/network-reconfigure ||
   grep -Fq 'TINYPROXY_CGROUP=' scripts/network-reconfigure ||
   ! grep -Fq 'expected+="-A $CHAIN -m connmark --mark $IOA_CONNMARK -j MARK --set-xmark 0x1/0xffffffff"' \
        scripts/network-reconfigure ||
   ! grep -Fq 'expected+="-A $CHAIN -m owner --uid-owner $tinyproxy_uid -j MARK --set-xmark 0x1/0xffffffff"' \
        scripts/network-reconfigure ||
   ! grep -Fq 'expected+="-A $CHAIN -m owner --uid-owner $tinyproxy_uid -j CONNMARK --set-xmark $IOA_CONNMARK"' \
        scripts/network-reconfigure ||
   ! awk '
        $0 ~ /-m connmark --mark "\$IOA_CONNMARK" -j MARK --set-xmark 0x1\/0xffffffff/ { restore = NR }
        restore && NR > restore && !tailnet &&
            $0 ~ /-d "\$net" -m owner --uid-owner "\$tinyproxy_uid" -j RETURN/ { tailnet = NR }
        tailnet && NR > tailnet && !owner &&
            $0 ~ /-m owner --uid-owner "\$tinyproxy_uid"/ { owner = NR }
        owner && !mark && $0 ~ /set-xmark 0x1\/0xffffffff/ { mark = NR }
        mark && !save && $0 ~ /-j CONNMARK --set-xmark "\$IOA_CONNMARK"/ { save = NR }
        save && $0 ~ /match-set "\$CN_SET" dst/ { cn = NR }
        END { exit !(restore && tailnet && owner && mark && save && cn &&
                     restore < tailnet && tailnet < owner && owner < mark && mark < save && save < cn) }
    ' scripts/network-reconfigure; then
    echo 'FAIL tinyproxy egress is not stably and fail-closed marked into IOA' >&2
    fail=1
else
    echo 'OK   tinyproxy egress is stably and fail-closed marked into IOA'
fi
# A stale ESTABLISHED flow may still retain a no-NAT decision across the failed lookup, and any
# misrouted packet from the ioa veth carries 198.18.170.0/30. Final source validity is therefore
# checked after srcnat, where healthy packets have already been masqueraded.
if grep -Fq 'hook postrouting priority 110' scripts/network-reconfigure &&
   grep -Fq 'IOA_VETH_NET="198.18.170.0/30"' scripts/network-reconfigure &&
   grep -Fq 'elements = { 100.64.0.0/10, $IOA_VETH_NET }' scripts/network-reconfigure &&
   grep -Fq 'PHYSICAL_IFACE_GLOBS=(wlan wlp enp eth eno ens)' scripts/network-reconfigure &&
   grep -Fq 'install_source_guard' scripts/network-reconfigure; then
    echo 'OK   post-srcnat source validity guard covers physical interfaces'
else
    echo 'FAIL no post-srcnat guard prevents tunnel sources reaching physical interfaces' >&2
    fail=1
fi
for domain in \
    smartgate.oa.tencent.com \
    sgw.woa.com \
    ioa.tencent.com \
    '*-smartgate.oa.tencent.com' \
    cloud-smartvpn.oa.tencent.com \
    http-cloud-smartvpn.oa.tencent.com
do
    if [ "$(grep -Fxc "ipset /$domain/-" network/smartdns/smartdns.conf)" -ne 1 ]; then
        echo "FAIL base SmartDNS does not exclude $domain exactly once from ioa" >&2
        fail=1
    fi
done
for domain in \
    smartgate.oa.tencent.com \
    '*-smartgate.oa.tencent.com' \
    cloud-smartvpn.oa.tencent.com \
    sgw.woa.com \
    ioa.tencent.com
do
    if [ "$(grep -Fxc "nameserver /$domain/china" network/smartdns/smartdns.conf)" -ne 1 ]; then
        echo "FAIL base SmartDNS does not map $domain exactly once to china" >&2
        fail=1
    fi
    # The office override is safe only as one half of the same authorization switch that fills
    # wired_underlay. Away from the office the fragment disappears and the public base rule above
    # becomes authoritative again.
    if [ "$(grep -Fxc "nameserver /$domain/office" network/smartdns/office.conf)" -ne 1 ]; then
        echo "FAIL office SmartDNS does not select the internal $domain bootstrap endpoint" >&2
        fail=1
    fi
done
if ! grep -Fq 'server %s -group office -exclude-default-group' scripts/network-reconfigure ||
   grep -Eq '^server[[:space:]].*-group ioa' network/smartdns/office.conf; then
    echo 'FAIL office DHCP resolvers are mixed into the tunnel IOA DNS group' >&2
    fail=1
fi
# iOA starts its DNS server only in the EXTRA and OVERSEA scenes, so on the office LAN the `ioa`
# group has no upstream and every domain aimed at it resolves nowhere. The office fragment must claim
# all of them, and must do so by deriving the list from the base config: the hand-kept version had
# drifted to one domain out of ten by 2026-09-21, which is how mirrors.tencent.com went dark.
if ! grep -Fq 's|^nameserver /\([^/]*\)/ioa$|nameserver /\1/office|p' scripts/network-reconfigure ||
   ! grep -Fq 'office_tunnel_resolver_overrides' scripts/network-reconfigure; then
    echo 'FAIL network-reconfigure does not derive office overrides for tunnel-resolver domains' >&2
    fail=1
fi
while read -r domain; do
    if grep -Fqx "nameserver /$domain/office" network/smartdns/office.conf; then
        echo "FAIL office SmartDNS hand-lists the derived tunnel-resolver domain $domain" >&2
        fail=1
    fi
done < <(sed -n 's|^nameserver /\([^/]*\)/ioa$|\1|p' network/smartdns/smartdns.conf)
# The WeCom mailbox answers `IP 限制` unless the request leaves through the tunnel, and its only
# ipset rule used to live in office.conf — so off the office LAN the office fragment was empty, the
# name had no ipset rule at all, and the mailbox went out over the physical path. Measured
# 2026-09-30: tinyproxy's `CONNECT exmail.qq.com:443` left on wlan0 with the tunnel up. Both halves
# belong in the base config, and the office fragment's own nameserver line has to remain the one that
# decides resolution while the office LAN is the one we are on.
for domain in exmail.qq.com exmail.work.weixin.qq.com; do
    if [ "$(grep -Fxc "nameserver /$domain/china" network/smartdns/smartdns.conf)" -ne 1 ] ||
       [ "$(grep -Fxc "ipset /$domain/ioa" network/smartdns/smartdns.conf)" -ne 1 ]; then
        echo "FAIL base SmartDNS does not resolve $domain publicly and classify it for the tunnel" >&2
        fail=1
    fi
    if [ "$(grep -Fxc "nameserver /$domain/office" network/smartdns/office.conf)" -ne 1 ]; then
        echo "FAIL office SmartDNS does not prefer its own resolvers for $domain" >&2
        fail=1
    fi
done
# iOA's resolver NXDOMAINs every name outside its own forward policy, so the group needs an intranet
# resolver as well or those names have no answer anywhere while logged in off the office LAN. The
# address is learned from an office lease, never checked in: each site advertises its own.
if [ "$(grep -Fxc 'conf-file /etc/smartdns/ioa-resolvers.conf' network/smartdns/smartdns.conf)" -ne 1 ]; then
    echo 'FAIL base SmartDNS config does not include the learned intranet resolvers' >&2
    fail=1
fi
if ! grep -Fq 'remember_intranet_resolvers "$wired_dev"' scripts/network-reconfigure ||
   ! grep -Fq "printf 'server %s -group ioa -exclude-default-group\\n'" \
        scripts/network-reconfigure; then
    echo 'FAIL network-reconfigure does not learn intranet resolvers into the IOA group' >&2
    fail=1
fi
# A resolver the tunnel does not carry is worse than none: off the office LAN this site's 21.7.x
# resolvers route to the Tailscale exit node, so intranet queries would leave there and answer nothing.
if ! grep -Fq 'tunnel_reachable_resolvers' scripts/network-reconfigure ||
   ! grep -Fq 'ipv4_in_cidr "$resolver" "$cidr"' scripts/network-reconfigure; then
    echo 'FAIL learned intranet resolvers are not restricted to tunnel-routed prefixes' >&2
    fail=1
fi
if grep -Eq '^server[[:space:]]+(10|9|21)\.' network/smartdns/smartdns.conf; then
    echo 'FAIL base SmartDNS config hardcodes an intranet resolver address' >&2
    fail=1
fi
# /run would forget the addresses on every boot, and they do not expire with uptime the way the
# reassociation stamp does.
if ! grep -Fq 'INTRANET_RESOLVER_CACHE="/var/lib/network-reconfigure/intranet-resolvers"' \
        scripts/network-reconfigure; then
    echo 'FAIL learned intranet resolvers do not survive a reboot' >&2
    fail=1
fi
if ! grep -Fq 'ioa-resolvers.conf' restore.sh; then
    echo 'FAIL restore.sh does not create the intranet resolver include before deploying SmartDNS' >&2
    fail=1
fi
if ! awk '
    /\[ "\$ioa_environment" = external \].*\$SMARTDNS_CHANGED/ { external_dns = NR }
    /ip route flush table "\$WIRED_UNDERLAY_TABLE"/ { flush_underlay = NR }
    /for band in "\$\{!DESIRED_BANDS\[@\]\}"/ { policy = NR }
    /systemctl restart smartdns/ { final_dns = NR }
    END { exit !(external_dns < flush_underlay && policy < final_dns) }
' scripts/network-reconfigure; then
    echo 'FAIL office transition ordering opens a DNS, routing, or table-19 gap' >&2
    fail=1
fi
if ! awk '
    /uplink_recovered=1/ { uplink_recover = NR }
    uplink_recover && !uplink_dns && /systemctl restart smartdns/ { uplink_dns = NR }
    /discover_portal_hostname "\$IFACE"/ { portal_probe = NR }
    END { exit !(uplink_recover && uplink_dns && portal_probe && uplink_dns < portal_probe) }
' scripts/network-reconfigure; then
    echo 'FAIL uplink recovery does not clear SmartDNS prohibit before captive-portal probes' >&2
    fail=1
fi
if [ ! -x network/ioa-reap-idle ] ||
   ! grep -Fq 'ioa-reap-idle.timer' restore.sh ||
   ! grep -Fq 'ConditionPathExists=/run/netns/ioa' network/systemd/ioa-reap-idle.service ||
   ! grep -Fq 'is_loopback' network/ioa-reap-idle; then
    echo 'FAIL ioa-reap-idle script, unit, or restore.sh wiring is incomplete' >&2
    fail=1
fi
# SmartGateAgent calls Go net.Dialer.SetKeepAlivePeriod(15s) after connect() without touching
# TCP_USER_TIMEOUT; leaving a 20s/30s TCP_USER_TIMEOUT on its sockets makes Linux's
# tcp_keepalive_timer() kill healthy idle proxy tunnels on a single lost keepalive probe.
if ! grep -Fq 'is_smartgate_agent()' network/ioa-sockops.bpf.c ||
   ! grep -Fq '"SmartGateAgent"' network/ioa-sockops.bpf.c ||
   ! grep -Fq '&& !is_smartgate_agent()' network/ioa-sockops.bpf.c; then
    echo 'FAIL ioa-sockops.bpf.c does not exclude SmartGateAgent from TCP_USER_TIMEOUT' >&2
    fail=1
fi
# SmartDNS keeps persistent DoT connections (8.8.8.8:853, 1.1.1.1:853). Switching Tailscale exit
# nodes leaves tailscale0 up with the same local IP while NAT egress changes, blackholing those
# sockets for minutes under tcp_retries2=15. The sock_ops program bounds them with a short
# TCP_USER_TIMEOUT while skipping loopback, and smartdns.service only Wants= the loader.
if ! grep -Fq 'TCP_USER_TIMEOUT' network/smartdns-sockops.bpf.c ||
   ! grep -Fq '!is_loopback(skops)' network/smartdns-sockops.bpf.c ||
   ! grep -Fq '/sys/fs/bpf/smartdns-user-timeout' network/systemd/smartdns-sockops.service ||
   ! grep -Eq '^Before=smartdns\.service$' network/systemd/smartdns-sockops.service ||
   ! grep -Eq '^Wants=smartdns-sockops\.service$' systemd/smartdns.service.d/user-timeout.conf ||
   ! grep -Eq '^After=smartdns-sockops\.service$' systemd/smartdns.service.d/user-timeout.conf ||
   grep -Eq '^(Requires|BindsTo|Requisite)=' systemd/smartdns.service.d/user-timeout.conf ||
   ! grep -Fq 'BPFProgram=sock_ops:/sys/fs/bpf/smartdns-user-timeout' systemd/smartdns.service.d/user-timeout.conf ||
   ! grep -Fq 'smartdns-sockops.bpf.c' restore.sh ||
   ! grep -Fq 'smartdns-sockops.service' restore.sh ||
   ! grep -Fq 'systemd/smartdns.service.d/user-timeout.conf' restore.sh ||
   ! awk '
        !/^[[:space:]]*#/ && /systemctl restart smartdns-sockops\.service/ && !sockops { sockops = NR }
        !/^[[:space:]]*#/ && /smartdns-deploy\.sh/ && !deploy { deploy = NR }
        END { exit !(sockops && deploy && sockops < deploy) }
    ' restore.sh; then
    echo 'FAIL smartdns-sockops BPF, unit, drop-in, or restore.sh wiring/ordering is incomplete' >&2
    fail=1
else
    echo 'OK   smartdns-sockops BPF, unit, drop-in, and restore.sh wiring/ordering agree'
fi
if command -v clang >/dev/null 2>&1; then
    if clang -O2 -target bpf -Wall -Werror -c network/smartdns-sockops.bpf.c -o /tmp/smartdns-sockops-check.$$.o 2>&1; then
        rm -f /tmp/smartdns-sockops-check.$$.o
        echo 'OK   smartdns-sockops.bpf.c compiles cleanly with clang -target bpf -Werror'
    else
        rm -f /tmp/smartdns-sockops-check.$$.o
        echo 'FAIL smartdns-sockops.bpf.c failed to compile' >&2
        fail=1
    fi
fi
# iOA lives in the ioa namespace (network/ioa-netns). Its host-side owner mark, SmartGate audit and
# tun0 NAT are gone.
reject 'no host-side iOA owner mark, SmartGate audit, or tun0 payload NAT' \
    'IOA_OWNER|set-xmark 0x1000000|P_IOA_SMART|reconcile_ioa_smartgate|-interface tun0|reconcile_mark_masquerade "\$IOA_MARK"' \
    scripts/network-reconfigure
if ! grep -Fq 'IOA_TUNNEL_NETS=("192.168.255.0/24")' scripts/network-reconfigure; then
    echo 'FAIL iOA tunnel network is not routed into table ioa' >&2
    fail=1
fi
if ! grep -Fq 'IOA_ENV_STATE="${IOA_ENV_STATE_OVERRIDE:-/run/network-reconfigure/ioa-environment}"' \
        scripts/network-reconfigure; then
    echo 'FAIL office/external edges are not recorded' >&2
    fail=1
fi
# Inside netns ioa, veth-ioa-ns has a fixed address so host link changes do not reach
# SmartGateAgent's netlink watcher on their own; meanwhile iOALinux GUI runs on the host and can
# race DHCP before SmartDNS reloads, caching "outer net" for ~15 minutes. Cross-network switches
# must notify both ends of the veth pair after routes and SmartDNS are reconciled, while veth*
# stays Unmanaged=yes so the host-side RTM_NEWADDR never re-triggers network-reconfigure.path.
if ! grep -Fq 'notify) notify ;;' network/ioa-netns ||
   ! grep -Fq 'notify_ioa_netns_if_uplink_changed' scripts/network-reconfigure ||
   ! awk '
        /systemctl restart smartdns/ { final_dns = NR }
        /^[[:space:]]*notify_ioa_netns_if_uplink_changed$/ { notify = NR }
        END { exit !(final_dns && notify && final_dns < notify) }
    ' scripts/network-reconfigure; then
    echo 'FAIL cross-network uplink changes do not notify netns ioa after SmartDNS reconciliation' >&2
    fail=1
fi
if ! grep -Eq '^Name=.*\bveth\*' network/systemd-network/10-ignore-virtual.network ||
   ! grep -Fxq 'Unmanaged=yes' network/systemd-network/10-ignore-virtual.network; then
    echo 'FAIL veth* is not unmanaged in 10-ignore-virtual.network (host notify would loop networkd)' >&2
    fail=1
fi
(
    sandbox=$(mktemp -d)
    trap 'rm -rf "$sandbox"' EXIT
    cat >"$sandbox/ip" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >>"$IP_LOG"
case "$*" in
    'netns list') printf 'ioa (id: 0)\n' ;;
esac
EOF
    chmod 755 "$sandbox/ip"
    IP_LOG="$sandbox/ip.log" IP_OVERRIDE="$sandbox/ip" bash network/ioa-netns notify >/dev/null
    grep -Fxq 'netns exec ioa '"$sandbox/ip"' addr replace 198.18.170.2/30 dev veth-ioa-ns' "$sandbox/ip.log" &&
        grep -Fxq 'addr replace 198.18.170.1/30 dev veth-ioa' "$sandbox/ip.log"
) || {
    echo 'FAIL ioa-netns notify does not emit idempotent RTM_NEWADDR on both veth-ioa-ns and host veth-ioa' >&2
    fail=1
}
# An exit node is a default route, so a destination that is only meaningful on the current
# link left for the far end of the tunnel. Nothing in an address says it is link-local: on
# 2026-09-24 a hotel portal's own address was 1.1.1.5, which is Cloudflare anycast
# everywhere else, and the wrong host answered the browser. The set has to be declared and
# pinned to the physical gateway, and the resolver query that builds it has to be bound to
# the physical address — unbound it is routed by the first lookup, table 52, and the same
# name answers with the public placeholder instead of this link's address.
if ! grep -Fq 'DIRECT_FILE="${DIRECT_FILE_OVERRIDE:-/home/amos/git/serverconfig/network/direct.conf}"' \
        scripts/network-reconfigure; then
    echo 'FAIL no declared link-local destination list is read' >&2
    fail=1
fi
if ! grep -Fq 'reconcile_link_local_routes "$link_local_dev" "$link_local_gateway"' \
        scripts/network-reconfigure; then
    echo 'FAIL declared link-local destinations get no physical route' >&2
    fail=1
fi
if ! grep -Fq 'resolve_through "$resolver" "$host" "$link_local_bind" "$IFACE"' \
        scripts/network-reconfigure ||
   ! grep -Fq -- '--source "$bind" --interface "$dev" --mark "$PROBE_MARK"' \
        scripts/network-reconfigure; then
    echo 'FAIL link-local names resolve without physical source, interface, and mark pinning' >&2
    fail=1
fi
if ! grep -Fq 'link_has_carrier "$IFACE"' scripts/network-reconfigure; then
    echo 'FAIL captive-portal probing is not gated on L1 carrier' >&2
    fail=1
fi
# RFC 8910 option 114 is not commonly sent — neither the JinJiang network nor the Atour one sends
# it — so a portal that only ever gets pinned by hand leaves every new hotel broken the same way.
# The link has to be asked directly, on the physical path, with the canary endpoints filtered out of
# the answer. Each of those three is load-bearing: without the probe nothing is discovered, without
# --interface the tunnel answers instead of the portal, and without the filter the pin lands on a
# public CDN that the response merely mentions.
if ! grep -Fq 'discover_portal_hostname "$IFACE"' scripts/network-reconfigure ||
   ! grep -Fq 'portal_hostname=$probed_portal' scripts/network-reconfigure; then
    echo 'FAIL a captive portal that advertises no endpoint is never discovered' >&2
    fail=1
fi
if ! grep -Fq -- '--interface "$dev" -w' scripts/network-reconfigure; then
    echo 'FAIL the portal probe is not pinned to the physical interface' >&2
    fail=1
fi
if ! grep -Fq 'connectivitycheck*|captive.apple.com|www.msftconnecttest.com|detectportal.firefox.com' \
        scripts/network-reconfigure; then
    echo 'FAIL the portal probe does not filter the canary endpoints out of its answer' >&2
    fail=1
fi
# A portal that answers a canary with its own address needs the gateway asked as well, and that
# address must never be pinned: an earlier version installed `192.168.64.254 via 192.168.64.254`
# on the Atour network — a host route whose next hop is itself — while pinning no hostname at all,
# so the portal stayed unreachable and the TLS error looked unchanged.
if ! grep -Fq 'host=$(portal_endpoint_from_host "$dev" "$host" http)' scripts/network-reconfigure; then
    echo 'FAIL a portal that redirects to its own gateway is never asked for its hostname' >&2
    fail=1
fi
# The landing URL is read from curl rather than parsed out of a response. Every hand-rolled
# attempt lost part of it — the port because `:` was missing from the character class, the path
# because only the authority was kept — and then guessed port 80 and `/` when it went to look
# at the page. An interceptor may answer on any port and any path.
if ! grep -Fq -- "-w '%{http_code} %{url_effective}'" scripts/network-reconfigure; then
    echo 'FAIL the portal probe parses a response instead of asking curl where it landed' >&2
    fail=1
fi
# `%{url_effective}` reports the URL a request *failed* to reach, so a timed-out canary is
# indistinguishable from one the link answered as itself. The status is the only thing that
# separates the two, and conflating them made the probe conclude "not gated" on a link that had
# only just associated and then stop, without ever trying the endpoints that had come up.
if ! grep -Fq -- '[ "$code" != "000" ] || continue' scripts/network-reconfigure; then
    echo 'FAIL an unreachable canary is read as evidence that the link is not gated' >&2
    fail=1
fi
if ! grep -Fq 'off_link "$host" && {' scripts/network-reconfigure; then
    echo 'FAIL an on-link probe target is not rejected, so it would be pinned to itself' >&2
    fail=1
fi
if ! grep -Fq 'local_band+=("from all to $addr lookup main")' scripts/network-reconfigure; then
    echo 'FAIL declared link-local destinations get no rule ahead of the later bands' >&2
    fail=1
fi
# The declared set is only a policy band if it outranks the bands that would otherwise
# claim a destination. Pref 1000 precedes iOA at 1150 and CN at 1500 by construction, so
# the failing state is a later move of this band rather than a missing entry in it.
p_local=$(awk -F= '$1 == "P_LOCAL" {print $2; exit}' scripts/network-reconfigure)
if [ -z "$p_local" ] || [ "$p_local" -ge "$p_ioa" ] || [ "$p_local" -ge "$p_cn" ]; then
    printf 'FAIL link-local band %s does not precede iOA %s and CN %s\n' \
        "${p_local:-none}" "$p_ioa" "$p_cn" >&2
    fail=1
fi
# Restarting ngnclient does not refresh iOA, it logs the user out: the service restart stops iOA.bin,
# SmartGateAgent goes with it, and the tunnel has to be re-established by hand. Unplugging at 17:15 on
# 2026-09-21 destroyed a tunnel that had already picked up the EXTRA scene one second earlier. iOA
# refetches its scene every five minutes and on network changes, so the edge needs no help.
if grep -Eq 'systemctl.*(restart|try-restart).*ngnclient' scripts/network-reconfigure; then
    echo 'FAIL network-reconfigure restarts ngnclient and forces an interactive iOA login' >&2
    fail=1
fi
# The resolvers come from the wired DHCP lease, which differs per site. A checked-in list is stale
# everywhere it was not written: this office advertises none of the three addresses once hardcoded.
if grep -Eq '^server[[:space:]]' network/smartdns/office.conf; then
    echo 'FAIL office SmartDNS hardcodes resolvers instead of reading the wired DHCP lease' >&2
    fail=1
fi
if ! grep -Fq 'dhcp_dns_servers "$1"' scripts/network-reconfigure; then
    echo 'FAIL network-reconfigure does not derive office resolvers from the wired lease' >&2
    fail=1
fi
if [ "$(grep -Fxc 'ipset /woa.com/ioa' network/smartdns/smartdns.conf)" -ne 1 ]; then
    echo 'FAIL SmartDNS broad woa.com business classification is missing or duplicated' >&2
    fail=1
fi

smartdns_deployment_contract() (
    local sandbox smartdns_dir fake_systemctl calls output first_pid second_pid old_uid old_gid
    sandbox=$(mktemp -d)
    smartdns_dir="$sandbox/etc/smartdns"
    calls="$sandbox/calls"
    mkdir -p "$smartdns_dir"
    printf '%s\n' 'old config' >"$smartdns_dir/smartdns.conf"
    chmod 600 "$smartdns_dir/smartdns.conf"
    old_uid=$(stat -c %u "$smartdns_dir/smartdns.conf")
    old_gid=$(stat -c %g "$smartdns_dir/smartdns.conf")
    printf '%s\n' 'new config' >"$sandbox/new.conf"

    fake_systemctl="$sandbox/systemctl"
    cat >"$fake_systemctl" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$*" >>"$SMARTDNS_TEST_CALLS"
if [ "$1" = restart ]; then
    count=$(grep -c '^restart smartdns.service$' "$SMARTDNS_TEST_CALLS")
    if [ "$count" -eq 1 ] && [ "${SMARTDNS_FAIL_RESTART:-0}" = 1 ]; then
        exit 1
    fi
    if [ "$count" -eq 2 ] && [ "${SMARTDNS_FAIL_ROLLBACK:-0}" = 1 ]; then
        exit 1
    fi
    if [ -n "${SMARTDNS_BLOCK_ENTERED:-}" ] && [ "$count" -eq 1 ]; then
        : >"$SMARTDNS_BLOCK_ENTERED"
        while [ ! -e "$SMARTDNS_BLOCK_RELEASE" ]; do sleep 0.02; done
    fi
elif [ "$1 $2" = 'is-active --quiet' ]; then
    count=$(grep -c '^is-active --quiet smartdns.service$' "$SMARTDNS_TEST_CALLS")
    if { [ "$count" -eq 1 ] && [ "${SMARTDNS_FAIL_ACTIVE:-0}" = 1 ]; } ||
       { [ "$count" -eq 2 ] && [ "${SMARTDNS_FAIL_ROLLBACK_ACTIVE:-0}" = 1 ]; }; then
        exit 1
    fi
fi
EOF
    chmod +x "$fake_systemctl"

    # shellcheck source=network/smartdns-deploy.sh
    source network/smartdns-deploy.sh

    # Inject failures without a live filesystem or service. Each wrapper delegates by default.
    mktemp() {
        if [ "${SMARTDNS_FAIL_MKTEMP:-0}" = 1 ]; then return 1; fi
        command mktemp "$@"
    }
    cp() {
        if [ "${SMARTDNS_FAIL_CP:-0}" = 1 ]; then return 1; fi
        command cp "$@"
    }
    chmod() {
        if [ "${SMARTDNS_FAIL_CHMOD:-0}" = 1 ]; then return 1; fi
        command chmod "$@"
    }
    chown() {
        if [ "${SMARTDNS_FAIL_CHOWN:-0}" = 1 ]; then return 1; fi
        command chown "$@"
    }
    mv() {
        if [ "${SMARTDNS_FAIL_CANDIDATE_MV:-0}" = 1 ] &&
           [[ "${1:-}" = *'.smartdns.conf.candidate.'* ]]; then
            return 1
        fi
        command mv "$@"
    }

    assert_pre_install_failure() (
        local description=$1 source=$2 failure=${3:-}
        printf '%s\n' 'known good config' >"$smartdns_dir/smartdns.conf"
        : >"$calls"
        if [ -n "$failure" ]; then
            export "${failure?}"
        fi
        if SMARTDNS_TEST_CALLS="$calls" \
            deploy_smartdns_config "$source" "$smartdns_dir" \
                "$fake_systemctl" "$sandbox/deploy.lock" >/dev/null 2>&1 ||
           ! grep -Fqx 'known good config' "$smartdns_dir/smartdns.conf" ||
           [ -s "$calls" ]; then
            printf 'FAIL %s changed the target or called systemctl\n' "$description" >&2
            return 1
        fi
        printf 'OK   %s leaves the old config untouched and does not call systemctl\n' \
            "$description"
    )

    assert_pre_install_failure 'missing SmartDNS source' "$sandbox/missing.conf" || return 1
    assert_pre_install_failure 'SmartDNS candidate mktemp failure' "$sandbox/new.conf" \
        SMARTDNS_FAIL_MKTEMP=1 || return 1
    assert_pre_install_failure 'SmartDNS source copy failure' "$sandbox/new.conf" \
        SMARTDNS_FAIL_CP=1 || return 1
    assert_pre_install_failure 'SmartDNS candidate chmod failure' "$sandbox/new.conf" \
        SMARTDNS_FAIL_CHMOD=1 || return 1
    assert_pre_install_failure 'SmartDNS candidate chown failure' "$sandbox/new.conf" \
        SMARTDNS_FAIL_CHOWN=1 || return 1
    assert_pre_install_failure 'SmartDNS candidate install failure' "$sandbox/new.conf" \
        SMARTDNS_FAIL_CANDIDATE_MV=1 || return 1

    : >"$calls"
    if ! SMARTDNS_TEST_CALLS="$calls" \
        deploy_smartdns_config "$sandbox/new.conf" "$smartdns_dir" \
            "$fake_systemctl" "$sandbox/deploy.lock"; then
        echo 'FAIL valid SmartDNS deployment did not complete' >&2
        rm -rf "$sandbox"
        return 1
    fi
    if ! grep -Fqx 'new config' "$smartdns_dir/smartdns.conf" ||
       [ "$(stat -c %a "$smartdns_dir/smartdns.conf")" != 600 ] ||
       [ "$(stat -c %u "$smartdns_dir/smartdns.conf")" != "$old_uid" ] ||
       [ "$(stat -c %g "$smartdns_dir/smartdns.conf")" != "$old_gid" ] ||
       [ "$(sed -n '1p' "$calls")" != 'restart smartdns.service' ] ||
       [ "$(sed -n '2p' "$calls")" != 'is-active --quiet smartdns.service' ]; then
        echo 'FAIL successful SmartDNS deployment contract was not met' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   SmartDNS deployment preserves mode and owner, restarts, and checks active state'

    printf '%s\n' 'known good config' >"$smartdns_dir/smartdns.conf"
    chmod 640 "$smartdns_dir/smartdns.conf"
    : >"$calls"
    if SMARTDNS_TEST_CALLS="$calls" SMARTDNS_FAIL_RESTART=1 \
        deploy_smartdns_config "$sandbox/new.conf" "$smartdns_dir" \
            "$fake_systemctl" "$sandbox/deploy.lock" >/dev/null 2>&1 ||
       ! grep -Fqx 'known good config' "$smartdns_dir/smartdns.conf" ||
       [ "$(stat -c %a "$smartdns_dir/smartdns.conf")" != 640 ] ||
       [ "$(grep -Fxc 'restart smartdns.service' "$calls")" -ne 2 ]; then
        echo 'FAIL failed SmartDNS restart did not atomically restore the old config' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   failed SmartDNS restart restores bytes and mode, then restarts the old service'

    : >"$calls"
    if SMARTDNS_TEST_CALLS="$calls" SMARTDNS_FAIL_ACTIVE=1 \
        deploy_smartdns_config "$sandbox/new.conf" "$smartdns_dir" \
            "$fake_systemctl" "$sandbox/deploy.lock" >/dev/null 2>&1 ||
       ! grep -Fqx 'known good config' "$smartdns_dir/smartdns.conf" ||
       [ "$(grep -Fxc 'restart smartdns.service' "$calls")" -ne 2 ] ||
       [ "$(grep -Fxc 'is-active --quiet smartdns.service' "$calls")" -ne 2 ]; then
        echo 'FAIL inactive SmartDNS deployment was not rolled back' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   inactive SmartDNS deployment rolls back after the active-state query'

    : >"$calls"
    set +e
    output=$(SMARTDNS_TEST_CALLS="$calls" SMARTDNS_FAIL_ACTIVE=1 \
        SMARTDNS_FAIL_ROLLBACK_ACTIVE=1 \
        deploy_smartdns_config "$sandbox/new.conf" "$smartdns_dir" \
            "$fake_systemctl" "$sandbox/deploy.lock" 2>&1)
    rc=$?
    set -e
    if [ "$rc" -ne 2 ] ||
       [ "$(grep -Fxc 'restart smartdns.service' "$calls")" -ne 2 ] ||
       [ "$(grep -Fxc 'is-active --quiet smartdns.service' "$calls")" -ne 2 ] ||
       [[ "$output" != *'rollback service is inactive'* ]]; then
        echo 'FAIL inactive SmartDNS after rollback was not reported as return 2' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   SmartDNS deployment returns 2 when the rolled-back service stays inactive'

    : >"$calls"
    output=$(SMARTDNS_TEST_CALLS="$calls" SMARTDNS_FAIL_RESTART=1 SMARTDNS_FAIL_ROLLBACK=1 \
        deploy_smartdns_config "$sandbox/new.conf" "$smartdns_dir" \
            "$fake_systemctl" "$sandbox/deploy.lock" 2>&1) && {
        echo 'FAIL rollback restart failure was hidden' >&2
        rm -rf "$sandbox"
        return 1
    }
    if [[ "$output" != *'rollback restart failed'* ]]; then
        echo 'FAIL rollback restart failure was not distinguished' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   SmartDNS deployment distinguishes rollback restart failure'

    printf '%s\n' 'first config' >"$sandbox/first.conf"
    printf '%s\n' 'second config' >"$sandbox/second.conf"
    : >"$calls"
    SMARTDNS_TEST_CALLS="$calls" SMARTDNS_BLOCK_ENTERED="$sandbox/entered" \
        SMARTDNS_BLOCK_RELEASE="$sandbox/release" \
        deploy_smartdns_config "$sandbox/first.conf" "$smartdns_dir" \
            "$fake_systemctl" "$sandbox/deploy.lock" &
    first_pid=$!
    while [ ! -e "$sandbox/entered" ]; do sleep 0.02; done
    SMARTDNS_TEST_CALLS="$calls" \
        deploy_smartdns_config "$sandbox/second.conf" "$smartdns_dir" \
            "$fake_systemctl" "$sandbox/deploy.lock" &
    second_pid=$!
    sleep 0.1
    if ! grep -Fqx 'first config' "$smartdns_dir/smartdns.conf" ||
       ! kill -0 "$second_pid" 2>/dev/null; then
        echo 'FAIL SmartDNS deployment lock did not serialize transactions' >&2
        : >"$sandbox/release"
        wait "$first_pid" "$second_pid" || true
        rm -rf "$sandbox"
        return 1
    fi
    : >"$sandbox/release"
    wait "$first_pid" "$second_pid"
    if ! grep -Fqx 'second config' "$smartdns_dir/smartdns.conf"; then
        echo 'FAIL blocked SmartDNS deployment did not finish' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   SmartDNS deployment lock serializes complete transactions'
    rm -rf "$sandbox"
)

if ! smartdns_deployment_contract; then
    fail=1
fi

foreign_routing_config=network/systemd-networkd.conf.d/foreign-routing.conf
iwd_config=network/iwd/main.conf
wireless_config=network/systemd-network/25-wireless.network
wired_config=network/systemd-network/20-wired.network
tencent_wired_link=network/systemd-network/10-tencent-wired.link
obsolete_tencent_config=network/systemd-network/26-wireless-tencent.network

# networkd cannot tell an office port from a tether, so it takes the address and nothing else. A
# default route from the office gateway would outrank Wi-Fi at metric 100 and blackhole the host,
# which is why that decision waits for a probe instead of being accepted from the lease.
if [ "$(grep -Fxc 'UseGateway=false' "$wired_config")" -ne 1 ] ||
   [ "$(grep -Fxc 'UseRoutes=false' "$wired_config")" -ne 1 ]; then
    echo 'FAIL wired profile accepts a DHCP gateway it has not verified' >&2
    fail=1
fi
# Identifying the dongle is not identifying the network: the same adapter in a hotel port would claim
# to be the office LAN, and any other card in a real office port would be missed.
for source_file in "$wired_config" scripts/network-reconfigure; do
    if grep -Fq '00:0e:c6:5d:e7:88' "$source_file"; then
        echo "FAIL $source_file identifies the office network by adapter address" >&2
        fail=1
    fi
done
for obsolete in network/systemd-network/20-tencent-wired.network \
                network/systemd-network/21-wired.network
do
    if [ -e "$obsolete" ]; then
        echo "FAIL $obsolete was retired but still exists" >&2
        fail=1
    fi
    if ! grep -Fq "/etc/systemd/network/$(basename "$obsolete")" restore.sh; then
        echo "FAIL restore does not remove the deployed $(basename "$obsolete")" >&2
        fail=1
    fi
done
# Presenting the registered address is device identity and is not a judgement about the network. The
# office LAN check below is the judgement; this only lets the adapter authenticate at all. Matching
# the permanent address is what keeps the override alive across USB ports: the Path= match it carried
# until 2026-09-20 stopped applying when the adapter moved, and EAP-TLS failed from then on.
if [ "$(grep -Fxc 'PermanentMACAddress=00:0e:c6:5d:e7:88' "$tencent_wired_link")" -ne 1 ] ||
   [ "$(grep -Fxc 'MACAddress=08:3a:88:5a:b5:37' "$tencent_wired_link")" -ne 1 ]; then
    echo 'FAIL the registered wired MAC is not restored on the adapter permanent address' >&2
    fail=1
fi
reject 'the registered wired MAC is not bound to a USB port the adapter can move off' \
    '^Path=' "$tencent_wired_link"
# The first matching .link replaces 99-default.link outright for this device, and `keep` is what
# preserves the enp9s0u2u1u2 name that both the udev rule and the wpa_supplicant@ instance below are
# written against.
if [ "$(grep -Fxc 'NamePolicy=keep kernel database onboard slot path' \
        "$tencent_wired_link")" -ne 1 ]; then
    echo 'FAIL the registered wired link does not preserve the name it is addressed by' >&2
    fail=1
fi
if ! grep -Fq 'network/systemd-network/*.link' restore.sh; then
    echo 'FAIL restore does not deploy the registered wired link policy' >&2
    fail=1
fi
reject 'restore does not delete the registered wired link policy' \
    'rm -f /etc/systemd/network/10-tencent-wired\.link' restore.sh
# The office LAN is the link the office LAN authenticated. Anything weaker hands the office SmartDNS
# fragment, the resolver pins and the table 19 underlay to a network that never authorized us.
if ! grep -Fq "grep -Fqx 'suppPortStatus=Authorized'" scripts/network-reconfigure; then
    echo 'FAIL network-reconfigure does not identify the office LAN by its 802.1X authorization' >&2
    fail=1
fi
# A probe that could not be placed measured nothing. Reading that as success would install a default
# route on no evidence, which is the one outcome the probe exists to prevent.
if ! grep -Fq 'rc=$?' scripts/network-reconfigure ||
   ! grep -Fq '[ "$rc" -eq 0 ]' scripts/network-reconfigure; then
    echo 'FAIL wired internet probe does not require a conclusive success' >&2
    fail=1
fi
if ! grep -Fqx 'ExecStart=/usr/bin/wpa_supplicant -D wired -c /etc/wpa_supplicant/wpa_supplicant-wired.conf -i %I' \
        network/systemd/wpa_supplicant@.service.d/override.conf; then
    echo 'FAIL wired wpa_supplicant override does not select the wired driver' >&2
    fail=1
fi
if [ "$(grep -Fxc '[Install]' network/systemd/wpa_supplicant@.service.d/override.conf)" -ne 1 ] ||
   [ "$(grep -Fxc 'WantedBy=' network/systemd/wpa_supplicant@.service.d/override.conf)" -ne 1 ] ||
   [ "$(grep -Fxc 'WantedBy=sys-subsystem-net-devices-%i.device' \
        network/systemd/wpa_supplicant@.service.d/override.conf)" -ne 1 ] ||
   [ "$(grep -Fxc 'BindsTo=sys-subsystem-net-devices-%i.device' \
        network/systemd/wpa_supplicant@.service.d/override.conf)" -ne 1 ] ||
   [ "$(grep -Fxc 'After=sys-subsystem-net-devices-%i.device' \
        network/systemd/wpa_supplicant@.service.d/override.conf)" -ne 1 ]; then
    echo 'FAIL wired wpa_supplicant lacks the USB device-bound hot-plug contract' >&2
    fail=1
fi
if grep -Eq 'systemctl enable( --now)? wpa_supplicant@' restore.sh; then
    echo 'FAIL generic restore enables a machine-specific wired 802.1X instance' >&2
    fail=1
fi
if [ "$(grep -Fxc 'SUBSYSTEM=="net", ACTION!="remove", ATTRS{idVendor}=="0b95", ATTRS{idProduct}=="1790", ATTRS{serial}=="00000EC65DE788", TAG+="systemd", ENV{SYSTEMD_WANTS}="wpa_supplicant@enp9s0u2u1u2.service"' \
        network/udev/90-wired-8021x.rules)" -ne 1 ]; then
    echo 'FAIL wired 802.1X hot-plug rule does not survive the registered USB adapter rename' >&2
    fail=1
fi
# Across S3 suspend the AX88179 loses USB power and reloads its factory EEPROM MAC; with
# power/persist=1 the kernel runs ax88179_reset() in place and overwrites netdev->dev_addr back to
# 00:0e:c6:5d:e7:88 without a udev add event, silently undoing 10-tencent-wired.link. Disabling
# USB-persist forces a clean disconnect + re-enumeration on power-loss resume so 10-tencent-wired.link
# is reapplied before IFF_UP and wpa_supplicant@ restarts cleanly via BindsTo=.
if [ "$(grep -Fxc 'SUBSYSTEM=="usb", ENV{DEVTYPE}=="usb_device", ACTION!="remove", ATTR{idVendor}=="0b95", ATTR{idProduct}=="1790", ATTR{serial}=="00000EC65DE788", TEST=="power/persist", ATTR{power/persist}="0"' \
        network/udev/90-wired-8021x.rules)" -ne 1 ]; then
    echo 'FAIL wired 802.1X udev rule does not disable USB-persist for the AX88179 adapter' >&2
    fail=1
fi
reject 'wired 802.1X hot-plug is not limited to add or the post-link MAC' \
    'ACTION=="add"|ATTR\{address\}=="08:3a:88:5a:b5:37"' \
    network/udev/90-wired-8021x.rules
reject 'restore does not start or restart wired 802.1X' \
    'systemctl (start|restart|try-restart) wpa_supplicant@' restore.sh

if [ "$(grep -Fxc 'AddressRandomization=network' "$iwd_config")" -ne 1 ]; then
    echo 'FAIL iwd does not use stable per-network MAC addresses' >&2
    fail=1
else
    echo 'OK   iwd uses stable per-network MAC addresses'
fi
# Roaming can leave the station associated but unforwarded, and the tempting response is to
# stop iwd from roaming. It is the wrong response and was tried on 2026-09-18: the eleven roams that
# day were the low-signal path working correctly, one `roam-info` per `roam-scan` with no beacon or
# packet loss, which is what a station walking through a building is supposed to do. Suppressing it
# holds a dying access point instead of moving, and moving the RSSI thresholds does not even change the
# behaviour, because the roams happened above the -76 dBm default. The repair belongs in
# scripts/network-dhcp-refresh, which renews, runs a full DHCP and only then reassociates.
reject 'iwd roaming is not suppressed to work around a controller that stops forwarding' \
    '^(DisableRoamingScan|RoamThreshold|RoamThreshold5G|CriticalRoamThreshold|CriticalRoamThreshold5G)=' \
    "$iwd_config"
# The forwarding witness must be evidence about this segment, and a hardcoded address is not. The
# static target is Google, this country blocks it, and a segment that was forwarding perfectly well
# was declared dead for it: the DHCP T1 renewal retriggers the hook, so that was a forced
# reassociation every hour on the hour, 72 spurious repairs over two days. The lease's own resolvers
# are the only witness whose failure means anything, so a static target must never be able to deny
# forwarding on its own, and the two kinds have to stay distinguishable in the target list.
if ! grep -Fq "printf 'lease %s %s\\n' \"\$resolver\" \"\$LEASE_DNS_PORT\"" \
        scripts/network-dhcp-refresh; then
    echo 'FAIL the forwarding witness is not read from the DHCP lease' >&2
    fail=1
fi
if ! grep -Fq '[ "$lease_denied" -eq 1 ] && return 1' scripts/network-dhcp-refresh; then
    echo 'FAIL a static probe target is allowed to deny forwarding' >&2
    fail=1
fi
if ! grep -Fq 'off_link' scripts/network-dhcp-refresh; then
    echo 'FAIL a probe target on this segment is not rejected as evidence' >&2
    fail=1
fi
# iwd's exact-BSSID commands need developer mode, which only exists behind a drop-in that replaces
# ExecStart. That was deployed on 2026-09-18 and took wireless out completely: the accompanying
# ExecStartPost, needed because developer mode drops autoconnect, exited non-zero, so systemd tore
# iwd down after every start until the restart counter reached start-limit-hit. Directed roaming is
# not worth owning iwd's startup, so no drop-in may reintroduce it.
if compgen -G 'network/systemd/iwd.service.d/*' >/dev/null ||
   grep -Fq '"$DIR"/network/systemd/iwd.service.d' restore.sh; then
    echo 'FAIL an iwd drop-in overrides ExecStart, which already cost a full wireless outage' >&2
    fail=1
else
    echo 'OK   iwd keeps its packaged ExecStart'
fi
if [ "$(grep -Ec '^IgnoreCarrierLoss=' "$wireless_config")" -ne 1 ] ||
   [ "$(grep -Fxc 'IgnoreCarrierLoss=3s' "$wireless_config")" -ne 1 ]; then
    echo 'FAIL wireless does not keep DHCP state across a short carrier gap' >&2
    fail=1
else
    echo 'OK   wireless keeps DHCP state across a short carrier gap'
fi
reject 'wireless carrier grace is finite' \
    '^IgnoreCarrierLoss=(yes|infinite)$' "$wireless_config"
# The grace period suppresses the DHCP run that a Cisco WLC needs in order to relearn the station's
# address after it deauthenticates with reason 108, so it must never be deployed without the hook
# that reasserts the lease once per association. Keeping the two together is the whole fix.
if grep -Eq '^IgnoreCarrierLoss=' "$wireless_config"; then
    dhcp_refresh_missing=()
    [ -x scripts/network-dhcp-refresh ] || dhcp_refresh_missing+=(scripts/network-dhcp-refresh)
    for unit in path service; do
        [ -f "network/systemd/network-dhcp-refresh.$unit" ] ||
            dhcp_refresh_missing+=("network/systemd/network-dhcp-refresh.$unit")
    done
    grep -Fq 'network-dhcp-refresh.path' restore.sh ||
        dhcp_refresh_missing+=('restore.sh does not enable network-dhcp-refresh.path')
    grep -Fq '/home/amos/scripts/network-dhcp-refresh' \
        network/systemd/network-dhcp-refresh.service 2>/dev/null ||
        dhcp_refresh_missing+=('network-dhcp-refresh.service does not run the deployed script')
    # A burst of link transitions exceeds systemd's default start limit, and hitting it fails the
    # triggering path unit instead of just the service, which silently disables the hook. That is
    # how the 2026-09-18 resume went unrepaired.
    grep -Fxq 'StartLimitIntervalSec=0' network/systemd/network-dhcp-refresh.service 2>/dev/null ||
        dhcp_refresh_missing+=('network-dhcp-refresh.service keeps a start limit that fails its path unit')
    # Reconciliation is triggered by the same link changes and is far more frequent, so the identical
    # trap applies to it, and hitting it stops all policy reconciliation rather than just one repair.
    grep -Fxq 'StartLimitIntervalSec=0' network/systemd/network-reconfigure.service 2>/dev/null ||
        dhcp_refresh_missing+=('network-reconfigure.service keeps a start limit that fails its path unit')
    # Both path units watch /run/systemd/netif/links, so a repair and a policy reconciliation start
    # together, and the repair reassociates. Sharing network-reconfigure's lock is what stops the link
    # being torn down underneath policy that is being built against it.
    grep -Fq '/run/lock/network-reconfigure.lock' scripts/network-dhcp-refresh ||
        dhcp_refresh_missing+=('network-dhcp-refresh can reassociate during a policy reconciliation')
    # The same link change starts both units. Without this ordering systemd starts them together and
    # the reconciliation usually wins the lock, so a roam's repair waits behind it; on 2026-11-02 that
    # was 17 of the 32 seconds a roam was unforwarded.
    grep -Fxq 'After=network-dhcp-refresh.service' network/systemd/network-reconfigure.service ||
        dhcp_refresh_missing+=('a lease repair can be queued behind its own policy reconciliation')
    # The controller answers ARP while refusing to route, so an ARP reply proves the lease names the
    # right segment and nothing else. On 2026-09-18 at 13:20:17 that made the hook report success while
    # the station was unforwarded, and the outage ran another 78 seconds. Forwarding has to be measured
    # by something that crosses the gateway, pinned to the physical path so it cannot pass through the
    # tunnel it is testing.
    grep -Fq 'network-probe-tcp' scripts/network-dhcp-refresh ||
        dhcp_refresh_missing+=('network-dhcp-refresh trusts ARP alone and cannot see withheld forwarding')
    grep -Fq '0x80000' scripts/network-dhcp-refresh ||
        dhcp_refresh_missing+=('network-dhcp-refresh forwarding probe is not pinned to the probe mark')
    # A lease kept across a fast reassociation may belong to another VLAN, so reasserting it is not
    # enough on its own: the hook has to confirm the gateway and replace the lease when it cannot.
    grep -Fq 'reconfigure' scripts/network-dhcp-refresh ||
        dhcp_refresh_missing+=('network-dhcp-refresh cannot replace a lease from another segment')
    # Reassociation is the repair for a controller that has stopped forwarding. Directing it at a
    # specific BSSID is not available: that needs iwd developer mode, which cost a wireless outage.
    grep -Fq 'station "$IFACE" connect' scripts/network-dhcp-refresh ||
        dhcp_refresh_missing+=('network-dhcp-refresh cannot rebuild the association after a bad roam')
    grep -Fq 'REASSOCIATE_COOLDOWN' scripts/network-dhcp-refresh ||
        dhcp_refresh_missing+=('forced reassociation has no cooldown and can loop')
    # That cooldown is measured against /proc/uptime, which restarts at zero every boot, so its state
    # has to die with the boot. Under /var/lib a stamp from a longer previous boot stayed in the
    # future and closed the cooldown permanently, which is why the 2026-09-18 19:10 blackhole ran its
    # full three minutes with the repair firing and doing nothing.
    grep -Eq '^STATE_DIR=\$\{STATE_DIR_OVERRIDE:-/run/' scripts/network-dhcp-refresh ||
        dhcp_refresh_missing+=('network-dhcp-refresh keeps uptime-based state outside /run')
    if [ "${#dhcp_refresh_missing[@]}" -ne 0 ]; then
        printf 'FAIL carrier grace is deployed without the per-association DHCP renew: %s\n' \
            "${dhcp_refresh_missing[*]}" >&2
        fail=1
    else
        echo 'OK   carrier grace is paired with the per-association DHCP renew'
    fi
fi
if [ -e "$obsolete_tencent_config" ]; then
    echo 'FAIL obsolete Tencent no-gateway networkd config still exists' >&2
    fail=1
else
    echo 'OK   Tencent-WiFi uses the generic physical Wi-Fi configuration'
fi

if [ ! -f "$foreign_routing_config" ] ||
   [ "$(grep -Fxc 'ManageForeignRoutingPolicyRules=no' "$foreign_routing_config")" -ne 1 ] ||
   [ "$(grep -Fxc 'ManageForeignRoutes=no' "$foreign_routing_config")" -ne 1 ]; then
    echo 'FAIL networkd does not preserve foreign routes and rules' >&2
    fail=1
else
    echo 'OK   networkd preserves foreign routes and rules'
fi
if ! grep -Fq 'systemd-networkd.conf.d/foreign-routing.conf' restore.sh; then
    echo 'FAIL foreign-routing drop-in is not installed by restore' >&2
    fail=1
fi
# The stale 26-wireless-tencent.network cleanup was a one-time migration,
# retired from restore.sh (34350c0) after it had run everywhere; what remains
# load-bearing is the guarded reload.
if ! grep -Fq 'if sudo systemctl is-active --quiet systemd-networkd.service; then' restore.sh ||
   ! grep -Fq 'sudo networkctl reload' restore.sh; then
    echo 'FAIL restore does not safely reload networkd' >&2
    fail=1
else
    echo 'OK   restore only reloads active networkd'
fi
# Stale netctl unit disablement was likewise a one-time migration, retired
# from restore.sh (34350c0) after it had run everywhere; netctl is uninstalled.
reject 'restore does not stop legacy network owners during deployment' \
    "systemctl disable --now .*netctl|systemctl stop .*netctl|netctl stop" restore.sh
if ! grep -Fq 'sudo systemctl enable systemd-networkd.service iwd.service' restore.sh; then
    echo 'FAIL restore does not enable the network stack for the next boot' >&2
    fail=1
else
    echo 'OK   restore enables the network stack for the next boot'
fi
# The Tencent Android MAC override validation was a one-time deployment
# check, retired from restore.sh (34350c0); the installed profile carries it.
reject 'restore never prints Tencent credential profile contents' \
    'cat .*Tencent-WiFi\.8021x|sed .*Tencent-WiFi\.8021x|grep -v .*Tencent-WiFi\.8021x' \
    restore.sh
reject 'restore does not restart network owners for Wi-Fi policy deployment' \
    'systemctl (restart|try-restart) (systemd-networkd|iwd|tailscaled|smartdns|ngnclient)(\.service)?([[:space:]]|$)' \
    restore.sh
reject 'restore does not require the retired packet recorder dependency' \
    'tcpdump is required|\[ -x /usr/bin/tcpdump \]' restore.sh

if ! awk '
    /office\.conf/ && /sudo tee/ { office = NR }
    /dhcp-dns\.conf/ && /sudo cp/ { dhcp = NR }
    /smartdns-deploy\.sh/ { deploy = NR }
    END { exit !(office && dhcp && deploy && office < deploy && dhcp < deploy) }
' restore.sh; then
    echo 'FAIL restore does not seed SmartDNS fragments before safe deployment' >&2
    fail=1
else
    echo 'OK   restore seeds SmartDNS fragments before safe deployment'
fi

[ ! -e scripts/network-fallback ] || { echo 'FAIL network-fallback script remains'; fail=1; }
[ ! -e network/systemd/network-fallback.service ] || {
    echo 'FAIL network-fallback unit remains'; fail=1;
}
reject 'no fallback deployment references' \
    'cp .*network-fallback|systemctl enable( --now)? .*network-fallback' \
    restore.sh
# The fallback retirement sequence was a one-time migration, retired from
# restore.sh (34350c0) after it had run everywhere; the guards above keep it
# from being reintroduced.
if ! grep -Fq 'sudo rm -f /etc/systemd/system/tailscaled.service.d/transport.conf' \
        restore.sh; then
    echo 'FAIL restore does not remove the rejected DERP-only Tailscale policy' >&2
    fail=1
else
    echo 'OK   restore removes the rejected DERP-only Tailscale policy without restarting it'
fi
if ! grep -Fq 'sudo rm -f /var/lib/network-reconfigure/derp-ips' restore.sh ||
   ! grep -Fq '/var/lib/network-reconfigure/ioa-endpoints' restore.sh; then
    echo 'FAIL restore does not remove obsolete network cache files' >&2
    fail=1
fi
reject 'no exit-node mutation in local tools' \
    'tailscale (set --exit-node=|down|up)|systemctl restart tailscaled' \
    scripts/network-reconfigure scripts/netfix scripts/network-status
# portal-login opens a URL and nothing else. It must not authenticate, must not touch the exit
# node, and must not write to the recorded portal URL — that record belongs to the reconciler,
# which is the only thing that knows whether the link is actually captive.
if ! grep -Fq 'PORTAL_URL_STATE="${PORTAL_URL_STATE_OVERRIDE:-/run/network-reconfigure/captive-portal-url}"' \
        scripts/network-reconfigure; then
    echo 'FAIL the discovered portal URL is not recorded for portal-login to open' >&2
    fail=1
fi
if ! grep -Fq 'record_portal_url "$effective"' scripts/network-reconfigure; then
    echo 'FAIL the portal redirect URL is discovered but never recorded' >&2
    fail=1
fi
for entry in scripts/portal-login scripts/portal-notify; do
    [ -x "$entry" ] || { echo "FAIL $entry is not executable" >&2; fail=1; }
done
# The desktop offer follows the session, not the install-time GUI flag. network-reconfigure.service
# has an empty environment, so treating an unset GUI as headless never starts the notifier — which
# is what happened on 2026-10-01 after the portal had already been discovered. An explicit empty
# GUI remains the fixture's way to say headless. The notifier has to leave this unit's cgroup:
# Type=oneshot kills everything still in it, and setsid does not leave it.
if ! grep -Fq 'for bus in /run/user/*/bus' scripts/network-reconfigure ||
   ! grep -Fq '[ -z "$PORTAL_NOTIFY_GUI" ]' scripts/network-reconfigure; then
    echo 'FAIL the portal offer does not follow the desktop session' >&2
    fail=1
fi
if ! grep -Fq 'systemd-run --scope --quiet --collect' scripts/network-reconfigure; then
    echo 'FAIL the portal offer stays in the oneshot cgroup and dies with the script' >&2
    fail=1
fi
if ! grep -Fq 'setsid "$PORTAL_NOTIFY" >/dev/null 2>&1 &' scripts/network-reconfigure; then
    echo 'FAIL the portal offer has no fallback where there is no service manager' >&2
    fail=1
fi
# root cannot reach a user's dunst: the session bus authenticates by uid. Dropping to the session
# owner first is the whole mechanism, and without it the notification silently goes nowhere.
if ! grep -Fq 'setpriv --reuid="$uid" --regid="$uid" --init-groups' scripts/portal-notify; then
    echo 'FAIL the notification is not sent with the session credentials' >&2
    fail=1
fi
netfix_runtime_contract() {
    local sandbox fakebin log candidate output rc command
    sandbox=$(mktemp -d)
    fakebin="$sandbox/bin"
    log="$sandbox/calls"
    mkdir -p "$fakebin"

    if grep -Eq 'NETFIX_TEST|RECONFIGURE=\$\{RECONFIGURE' scripts/netfix; then
        echo 'FAIL netfix contains production test hooks' >&2
        rm -rf "$sandbox"
        return 1
    fi
    # shellcheck disable=SC2016 # literal source lines, not shell expressions
    if [ "$(grep -Fxc 'RECONFIGURE="$REPO/scripts/network-reconfigure"' scripts/netfix)" -ne 1 ] ||
       [ "$(grep -Fxc '    main "$RECONFIGURE"' scripts/netfix)" -ne 1 ]; then
        echo 'FAIL netfix CLI does not pass the fixed reconciler to main exactly once' >&2
        rm -rf "$sandbox"
        return 1
    fi
    # shortcut: the runtime allowlist covers current external calls; reject known absolute
    # sensitive paths statically and extend both lists when netfix gains a command.
    if grep -Eq '/usr/(s?bin)/(ip|iptables|ipset|nft|systemctl|tailscale)([[:space:]]|$)' \
        scripts/netfix; then
        echo 'FAIL netfix bypasses PATH for a sensitive command' >&2
        rm -rf "$sandbox"
        return 1
    fi

    cat >"$fakebin/fake-command" <<'EOF'
#!/usr/bin/env bash
command=${0##*/}
printf '%s' "$command" >>"$NETFIX_COMMAND_LOG"
case "$command" in
    jq) printf '|%s\n' "$1" >>"$NETFIX_COMMAND_LOG" ;;
    *) printf '|%s' "$@" >>"$NETFIX_COMMAND_LOG"; printf '\n' >>"$NETFIX_COMMAND_LOG" ;;
esac
case "$command" in
    ip)
        case "$*" in
            '-4 route show table main default') echo 'default via 192.0.2.1 dev wlan0' ;;
            '-4 rule show pref 500') echo '500: from all fwmark 0x80000/0xff0000 lookup main' ;;
            '-4 rule show pref 1000')
                echo '1000: from all lookup main suppress_prefixlength 0'
                ;;
            '-4 rule show pref 1500') echo '1500: from all fwmark 0x2 lookup main' ;;
            '-4 rule show pref 1501') echo '1501: from all fwmark 0x2 prohibit' ;;
            '-4 rule show pref 1150')
                echo '1150: from all fwmark 0x1 lookup ioa'
                echo '1150: from all to 10.0.0.0/8 fwmark 0 lookup ioa'
                echo '1150: from all to 192.168.255.0/24 fwmark 0 lookup ioa'
                ;;
            '-4 rule show pref 3000') echo '3000: from all to 100.64.0.0/10 lookup 52' ;;
        esac
        ;;
    ipset)
        [ "$*" = 'save cn_direct' ] && echo 'add cn_direct 1.0.1.0/24'
        ;;
    curl) printf '204' ;;
    dig) echo '142.250.72.14' ;;
    tailscale) echo '{"Health":[]}' ;;
    jq) echo '       exit node: none' ;;
    timeout) shift; "$@" ;;
esac
EOF
    chmod +x "$fakebin/fake-command"
    ln -s /usr/bin/bash "$fakebin/bash"
    for command in ip iptables ipset nft systemctl tailscale curl timeout jq dig; do
        ln -s fake-command "$fakebin/$command"
    done
    for command in awk grep wc head env date; do
        ln -s "/usr/bin/$command" "$fakebin/$command"
    done
    cat >"$fakebin/reconfigure" <<'EOF'
#!/usr/bin/env bash
printf 'reconfigure|FORCE=%s|%s\n' "${FORCE-}" "$*" >>"$NETFIX_COMMAND_LOG"
EOF
    chmod +x "$fakebin/reconfigure"

    run_contract() {
        : >"$log"
        # shellcheck disable=SC2016 # positional parameters belong to the inner shell
        output=$(env -i NETFIX_COMMAND_LOG="$log" PATH="$fakebin" /usr/bin/bash -c \
            'source "$1"; main "$2"' bash "$1" "$fakebin/reconfigure" 2>&1)
        rc=$?
        if [ "$rc" -ne 0 ]; then
            printf 'runtime candidate failed (%s):\n%s\n' "$rc" "$output" >&2
            return 1
        fi
        while IFS= read -r command; do
            case "$command" in
                "timeout|120|env|FORCE=1|$fakebin/reconfigure|wlan0"| \
                'reconfigure|FORCE=1|wlan0'| \
                'ip|-4|route|show|table|main|default'| \
                'ipset|save|cn_direct'| \
                'ip|-4|rule|show|pref|500'| \
                'ip|-4|rule|show|pref|1000'| \
                'ip|-4|rule|show|pref|1500'| \
                'ip|-4|rule|show|pref|1501'| \
                'ip|-4|rule|show|pref|1150'| \
                'ip|-4|rule|show|pref|3000'| \
                'curl|-s|-o|/dev/null|-m|8|-w|%{http_code}|--resolve|connectivitycheck.platform.hicloud.com:80:117.27.249.81|http://connectivitycheck.platform.hicloud.com/generate_204'| \
                'curl|-s|-o|/dev/null|-m|8|-w|%{http_code}|--resolve|www.qualcomm.cn:80:124.225.84.98|http://www.qualcomm.cn/generate_204'| \
                'curl|-s|-o|/dev/null|-m|10|-w|%{http_code}|http://ioa.tencent.com'| \
                'dig|+short|+timeout=2|+tries=1|google.com|@127.0.0.1'| \
                'tailscale|status|--json'| \
                'jq|-r') ;;
                *) printf 'disallowed runtime command: %s\n' "$command" >&2; return 1 ;;
            esac
        done <"$log"
        [ "$(grep -Fxc 'reconfigure|FORCE=1|wlan0' "$log")" -eq 1 ] || {
            echo 'runtime contract requires exactly one FORCE=1 reconfigure' >&2
            return 1
        }
    }

    if ! run_contract scripts/netfix; then
        echo 'FAIL netfix function runtime command contract failed' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   netfix function commands are read-only except one FORCE=1 reconfigure'

    candidate="$sandbox/netfix-with-mutation"
    awk '/^    say "RESULT"/ { print "    iptables --flush" } { print }' \
        scripts/netfix >"$candidate"
    if run_contract "$candidate" >/dev/null 2>&1; then
        echo 'FAIL netfix runtime contract accepted an injected mutation' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   netfix runtime contract rejects an injected mutation'
    rm -rf "$sandbox"
}

if ! netfix_runtime_contract; then
    fail=1
fi

status_runtime_contract() {
    local sandbox fakebin log candidate output rc command mode mutation
    sandbox=$(mktemp -d)
    fakebin="$sandbox/bin"
    log="$sandbox/calls"
    mkdir -p "$fakebin"

    # shortcut: PATH interception covers the current sensitive tool set; extend it and the
    # allowlist together if network-status intentionally gains another read-only query tool.
    if grep -Eq '/usr/(s?bin)/(ip|iptables|ipset|nft|systemctl|tailscale)([[:space:]]|$)' \
        scripts/network-status; then
        echo 'FAIL network-status bypasses PATH for a sensitive command' >&2
        rm -rf "$sandbox"
        return 1
    fi

    cat >"$fakebin/sensitive-command" <<'EOF'
#!/usr/bin/env bash
command=${0##*/}
printf '%s' "$command" >>"$STATUS_COMMAND_LOG"
printf '|%s' "$@" >>"$STATUS_COMMAND_LOG"
printf '\n' >>"$STATUS_COMMAND_LOG"
case "$command|$*" in
    'ip|-4 -o addr show scope global') echo '2: wlan0 inet 192.0.2.10/24 scope global wlan0' ;;
    'ip|-4 route show table main default') echo 'default via 192.0.2.1 dev wlan0' ;;
    'ip|-4 route show table main scope link') echo '192.0.2.0/24 dev wlan0 scope link' ;;
    'ip|-4 rule show pref 1000') echo '1000: from all to 192.0.2.0/24 lookup main' ;;
    'ip|-4 rule show pref 1500') echo '1500: from all fwmark 0x2 lookup main' ;;
    'ip|-4 rule show pref 1501') echo '1501: from all fwmark 0x2 prohibit' ;;
    'ip|-4 route show table ioa') echo '10.0.0.0/8 dev tun0' ;;
    'ip|netns list') echo 'ioa (id: 0)' ;;
    'ip|-n ioa -4 -o addr show tun0') echo '8: tun0 inet 192.168.255.10/24 scope global tun0' ;;
    'ip|-4 rule show pref 1150') echo '1150: from all to 10.0.0.0/8 fwmark 0 lookup ioa' ;;
    'ip|-4 route show table 52') echo 'default dev tailscale0' ;;
    'ip|-4 rule show pref 3000') echo '3000: from all to 100.64.0.0/10 lookup 52' ;;
    'tailscale|status --json')
        case "${TAILSCALE_TEST-ok}" in
            failed) exit 1 ;;
            empty) exit 0 ;;
            malformed) printf 'not JSON\n' ;;
            *) printf '{"BackendState":"Running","Health":[]}\n' ;;
        esac
        ;;
    'ipset|save cn_direct') echo 'add cn_direct 203.0.113.0/24' ;;
esac
EOF
    chmod +x "$fakebin/sensitive-command"
    ln -s /usr/bin/bash "$fakebin/bash"
    for command in ip tailscale systemctl iptables ipset nft; do
        ln -s sensitive-command "$fakebin/$command"
    done
    for command in awk wc head sed tr; do
        ln -s "/usr/bin/$command" "$fakebin/$command"
    done
    cat >"$fakebin/jq" <<'EOF'
#!/usr/bin/env bash
IFS= read -r input || true
case "${TAILSCALE_TEST-ok}:$input" in
    failed:*|empty:*|malformed:*) exit 1 ;;
    ok:'{"BackendState":"Running","Health":[]}')
        printf '  backend       Running\n  exit node     none\n'
        ;;
    *) exit 1 ;;
esac
EOF
    chmod +x "$fakebin/jq"

    run_contract() {
        : >"$log"
        output=$(/usr/bin/env -i STATUS_COMMAND_LOG="$log" TAILSCALE_TEST="${mode-ok}" \
            PATH="$fakebin" /usr/bin/bash "$1" 2>&1)
        rc=$?
        if [ "$rc" -ne 0 ]; then
            printf 'runtime candidate failed (%s):\n%s\n' "$rc" "$output" >&2
            return 1
        fi
        while IFS= read -r command; do
            case "$command" in
                'ip|-4|-o|addr|show|scope|global'| \
                'ip|-4|route|show|table|main|default'| \
                'ip|-4|route|show|table|main|scope|link'| \
                'ip|-4|rule|show|pref|1000'| \
                'ipset|save|cn_direct'| \
                'ip|-4|rule|show|pref|1500'| \
                'ip|-4|rule|show|pref|1501'| \
                'ip|-4|route|show|table|ioa'| \
                'ip|netns|list'| \
                'ip|-n|ioa|-4|-o|addr|show|tun0'| \
                'ip|-4|rule|show|pref|1150'| \
                'ip|-4|route|show|table|52'| \
                'ip|-4|rule|show|pref|3000'| \
                'tailscale|status|--json') ;;
                *) printf 'disallowed network-status command: %s\n' "$command" >&2; return 1 ;;
            esac
        done <"$log"
        [ "$(grep -Fxc 'tailscale|status|--json' "$log")" -eq 1 ] || {
            echo 'runtime contract requires exactly one tailscale status query' >&2
            return 1
        }
    }

    mode=ok
    if ! run_contract scripts/network-status ||
       ! grep -Fq 'backend       Running' <<<"$output"; then
        echo 'FAIL network-status runtime command contract or status data failed' >&2
        rm -rf "$sandbox"
        return 1
    fi
    echo 'OK   network-status runtime commands are read-only status queries'

    for mutation in 'ip rule del pref 1000' 'tailscale down'; do
        candidate="$sandbox/network-status-with-mutation"
        awk -v mutation="$mutation" '/^set -u$/ { print mutation } { print }' \
            scripts/network-status >"$candidate"
        if run_contract "$candidate" >/dev/null 2>&1; then
            printf 'FAIL network-status runtime contract accepted injected %s\n' "$mutation" >&2
            rm -rf "$sandbox"
            return 1
        fi
    done
    echo 'OK   network-status runtime contract rejects injected mutations'

    for mode in failed empty malformed; do
        if run_contract scripts/network-status &&
           grep -Fq 'tailscaled not responding' <<<"$output"; then
            printf 'OK   network-status reports %s tailscale JSON without mutation\n' "$mode"
        else
            printf 'FAIL network-status hides %s tailscale JSON or violates contract\n' \
                "$mode" >&2
            rm -rf "$sandbox"
            return 1
        fi
    done
    rm -rf "$sandbox"
}

if ! status_runtime_contract; then
    fail=1
fi
reject 'operator tools do not inspect DERP or IOA endpoint caches' \
    'DERP_CACHE|derp-ips|IOA_ENDPOINT_CACHE|ioa-endpoints|IOA_BOOTSTRAP_HOSTS' \
    scripts/netfix scripts/network-status
reject 'no obsolete underlay staging tables' \
    '(^|[^A-Z_])UNDERLAY_(TABLE|STAGE)|lookup underlay|table 50[01]' \
    scripts/network-reconfigure scripts/netfix scripts/network-status
reject 'no broad private bypass' \
    'PRIVATE_NETS|192\.168\.0\.0/16.*lookup main|172\.16\.0\.0/12.*lookup main|169\.254\.0\.0/16.*lookup main' \
    scripts/network-reconfigure
reject 'no static 9/8 IOA rule' 'IOA_STATIC_CIDRS=.*9\.0\.0\.0/8' \
    scripts/network-reconfigure
reject 'no static 21/8 IOA rule' \
    'IOA_STATIC_CIDRS=.*21\.0\.0\.0/8|ip rule add to 21\.0\.0\.0/8.*lookup ioa' \
    scripts/network-reconfigure
reject 'no static 100.12/16 IOA rule' \
    'IOA_STATIC_CIDRS=.*100\.12\.0\.0/16|ip rule add to 100\.12\.0\.0/16.*lookup ioa' \
    scripts/network-reconfigure
reject 'active policy no longer intersects SmartDNS results with a static prefix set' \
    'IOA_INTRANET|--match-set ioa_intranet|ipset (create|add|flush) ioa_intranet' \
    scripts/network-reconfigure network/README.md
reject 'namespace harness retains an outer process for host verification' \
    'exec unshare -rn' network/test-reconfigure.sh
for contract in \
    'host_test_state()' \
    'host_before=$(host_test_state)' \
    'host_after=$(host_test_state)' \
    'network namespace test changed host networking state'
do
    if ! grep -Fq "$contract" network/test-reconfigure.sh; then
        echo "FAIL namespace harness lacks host-zero-impact contract: $contract" >&2
        fail=1
    fi
done
# The exit-node watchdog is retired: it restarted tailscaled on the theory that a roam leaves
# magicsock bound to a dead path without any netlink event, but the 2026-09-14 journal shows
# tailscaled did log LinkChange and rebind, and the outage outlived both that rebind and an
# ngnclient stop. Nothing may reintroduce an automatic tailscaled restart on link changes.
for retired in \
    scripts/network-exit-watchdog \
    network/systemd/network-exit-watchdog.service \
    network/systemd/network-exit-watchdog.path \
    network/systemd/network-exit-watchdog.timer \
    network/test-exit-watchdog.sh
do
    if [ -e "$retired" ]; then
        echo "FAIL retired exit-node watchdog file must not exist: $retired" >&2
        fail=1
    fi
done
if grep -Fq 'rm -rf /var/lib/network-exit-watchdog' restore.sh &&
   ! grep -Eq '^[^#]*systemctl enable network-exit-watchdog' restore.sh; then
    echo 'OK   exit-node watchdog is retired and its units are actively removed'
else
    echo 'FAIL restore.sh must retire the exit-node watchdog rather than deploy it' >&2
    fail=1
fi
# Deployed code only; the test files below quote the pattern in order to forbid it.
if grep -rlE 'systemctl (restart|try-restart) tailscaled' \
       --exclude='test-*' scripts network >/dev/null 2>&1; then
    echo 'FAIL no deployed code may restart tailscaled automatically' >&2
    fail=1
else
    echo 'OK   no deployed code restarts tailscaled behind your back'
fi
if [ -e scripts/addroutes ] || [ -e scripts/addroutes_ipv4 ]; then
    echo "FAIL retired addroutes scripts must not exist" >&2
    fail=1
else
    echo "OK   retired addroutes scripts are absent"
fi
reject 'CN promotion does not launch one ip process per route' \
    'ip route replace \\$route table "\\$CN_TABLE"|grep -Fqx "\\$route" <<<"\\$stage_routes"' \
    scripts/network-reconfigure
reject 'CN reconciliation does not clear its live rule before replacement' \
    'clean_pref "\\$P_CN"' scripts/network-reconfigure
reject 'table 19 is used only by the ioa namespace underlay, never business payload' \
    'P_OFFICE|fwmark \\$IOA_MARK lookup \\$WIRED_UNDERLAY_TABLE|to \\$cidr.*\\$WIRED_UNDERLAY_TABLE' \
    scripts/network-reconfigure
reject 'wired advertisement does not mutate tunnel-owned tables' \
    'ip route (flush|del|replace).*table (52|ioa)' scripts/network-reconfigure
reject 'the host never touches SmartGateAgent tables 20/230; they live in the ioa namespace' \
    'table (20|230)\b' scripts/network-reconfigure
for statement in \
    'IgnoreCarrierLoss=3s' \
    'AddressRandomization=network' \
    'AddressOverride=1e:dc:46:00:66:1b' \
    'network/ioa-netns.md' \
    'table `wired_underlay` has absolute preference' \
    'not on hard-coding `wlan0`' \
    'restore.sh'
do
    if ! grep -Fq "$statement" network/README.md; then
        echo "FAIL network README omits current deployment policy: $statement" >&2
        fail=1
    fi
done
legacy_network_sources=(
    restore.sh
    network/README.md
    network/iwd
    network/smartdns
    network/systemd
    network/systemd-network
    network/systemd-networkd.conf.d
    network/udev
    scripts
    .config/fish/conf.d/completions.fish
)
legacy_network_pattern='dhcpcd|ncswitch|network/migrate\.sh|network/rollback'
if grep -RInE "$legacy_network_pattern" "${legacy_network_sources[@]}" \
        >/tmp/network-legacy.$$ 2>/dev/null; then
    echo 'FAIL current network sources still reference the retired migration stack' >&2
    cat /tmp/network-legacy.$$ >&2
    fail=1
else
    echo 'OK   current network sources do not reference the retired migration stack'
fi
rm -f /tmp/network-legacy.$$
for retired in network/migrate.sh network/rollback scripts/ncswitch old_README.org; do
    if [ -e "$retired" ]; then
        echo "FAIL retired network artifact still exists: $retired" >&2
        fail=1
    fi
done

exit "$fail"
