// SPDX-License-Identifier: GPL-2.0
// Bound how long SmartDNS's upstream TCP/TLS connections (e.g. DoT 8.8.8.8:853, 1.1.1.1:853)
// may survive after the egress path changes silently (such as switching Tailscale exit nodes,
// Wi-Fi roaming, or suspend/resume).
//
// Attached by systemd to smartdns.service's cgroup (BPFProgram=sock_ops:...), so it sees every
// socket SmartDNS opens and nothing else. On each active non-loopback connect it sets a short
// TCP_USER_TIMEOUT before the SYN leaves.
//
// Without TCP_USER_TIMEOUT, switching Tailscale exit nodes leaves tailscale0 up with the same
// local IP while NAT egress changes, turning established DoT TCP sockets into blackholes.
// Because clients keep sending DNS queries into those sockets, tcp-idle-time never fires and
// Linux's tcp_retries2=15 keeps retransmitting for 4+ minutes while SmartDNS returns SERVFAIL
// for every default-group domain. With TCP_USER_TIMEOUT=2500ms, the kernel aborts the dead
// socket with ETIMEDOUT in 2.5s so SmartDNS tears it down and reconnects over the new path.

#include <asm/socket.h>
#include <linux/bpf.h>
#include <linux/in.h>
#include <linux/tcp.h>
#include <bpf/bpf_endian.h>
#include <bpf/bpf_helpers.h>

#ifndef SMARTDNS_USER_TIMEOUT_MS
#define SMARTDNS_USER_TIMEOUT_MS 2500
#endif

#define AF_INET 2
#define AF_INET6 10

static __always_inline int is_loopback(const struct bpf_sock_ops *skops)
{
    if (skops->family == AF_INET)
        return (bpf_ntohl(skops->remote_ip4) >> 24) == 127;
    if (skops->family == AF_INET6) {
        __u32 a = skops->remote_ip6[0], b = skops->remote_ip6[1];
        __u32 c = skops->remote_ip6[2], d = skops->remote_ip6[3];
        if (!a && !b && !c && d == bpf_htonl(1))
            return 1;  // ::1
        if (!a && !b && c == bpf_htonl(0xffff))
            return (bpf_ntohl(d) >> 24) == 127;  // ::ffff:127.0.0.0/104
    }
    return 0;
}

SEC("sockops")
int smartdns_user_timeout(struct bpf_sock_ops *skops)
{
    int timeout = SMARTDNS_USER_TIMEOUT_MS;

    if (skops->op == BPF_SOCK_OPS_TCP_CONNECT_CB && !is_loopback(skops)) {
        bpf_setsockopt(skops, IPPROTO_TCP, TCP_USER_TIMEOUT, &timeout, sizeof(timeout));
    }
    return 1;
}

char LICENSE[] SEC("license") = "GPL";
