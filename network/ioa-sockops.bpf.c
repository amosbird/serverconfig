// SPDX-License-Identifier: GPL-2.0
// Bound how long iOA.bin's own TCP connections may survive after a peer goes silent, both with
// unacknowledged data in flight and while idle between heartbeats.
//
// Attached by systemd to ngnclient.service's cgroup (BPFProgram=sock_ops:...), so it sees every
// socket iOA.bin and SmartGateAgent open and nothing else. On each active open by iOA.bin it sets
// TCP_USER_TIMEOUT and short TCP keepalive parameters before the SYN leaves (after iOA.bin's own
// pre-connect setsockopt(TCP_KEEPIDLE=120)).
//
// Without TCP_USER_TIMEOUT, the stock retransmission budget (tcp_retries2=15) keeps a dead
// connection "alive" for ten to fifteen minutes after a suspend or a network change. Without short
// keepalive, iOA's 60s ngn heartbeat resets its own 120s TCP_KEEPIDLE timer on every beat, so a
// connection killed during suspend sits undetected until the next beat writes into it and waits a
// full extra 60s cycle. With keepalive (10s/3s*3) plus TCP_USER_TIMEOUT (20s), the kernel reaps an
// idle dead socket in ~10-20s so the next heartbeat reconnects immediately. See network/README.md.
//
// Two classes of sockets are skipped:
//   1. Loopback: iOA's GUI channels (:56100/:56101) and local resolvers cannot stall that way,
//      and a deliberately idle local peer must never be torn down by a timeout meant for the WAN.
//   2. SmartGateAgent: Go's net.Dialer sets TCP_KEEPIDLE=15s / TCP_KEEPINTVL=15s / TCP_KEEPCNT=9
//      after connect() without touching TCP_USER_TIMEOUT. Because Linux's tcp_keepalive_timer()
//      ignores TCP_KEEPCNT whenever TCP_USER_TIMEOUT > 0 and 15s + 15s >= 20s, leaving our 20s
//      TCP_USER_TIMEOUT on SmartGateAgent kills healthy idle proxy tunnels after losing a single
//      keepalive probe, and cuts active tunnels ahead of OpenSSH's own keepalive budget.

#include <asm/socket.h>
#include <linux/bpf.h>
#include <linux/in.h>
#include <linux/tcp.h>
#include <bpf/bpf_endian.h>
#include <bpf/bpf_helpers.h>

#ifndef IOA_USER_TIMEOUT_MS
#define IOA_USER_TIMEOUT_MS 20000
#endif

#ifndef IOA_KEEPIDLE_S
#define IOA_KEEPIDLE_S 10
#endif

#ifndef IOA_KEEPINTVL_S
#define IOA_KEEPINTVL_S 3
#endif

#ifndef IOA_KEEPCNT
#define IOA_KEEPCNT 3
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

static __always_inline int is_smartgate_agent(void)
{
    // Match the 14-byte prefix "SmartGateAgent" so both the symlinked binary ("SmartGateAgent")
    // and direct execution of the versioned binary ("SmartGateAgent.bin.*", truncated by the
    // kernel to TASK_COMM_LEN-1 = "SmartGateAgent.") are skipped.
    char comm[16];
    const char prefix[] = "SmartGateAgent";

    if (bpf_get_current_comm(comm, sizeof(comm)) != 0)
        return 0;

#pragma unroll
    for (int i = 0; i < 14; i++) {
        if (comm[i] != prefix[i])
            return 0;
    }
    return 1;
}

SEC("sockops")
int ioa_user_timeout(struct bpf_sock_ops *skops)
{
    int timeout = IOA_USER_TIMEOUT_MS;
    int keepalive = 1;
    int keepidle = IOA_KEEPIDLE_S;
    int keepintvl = IOA_KEEPINTVL_S;
    int keepcnt = IOA_KEEPCNT;

    if (skops->op == BPF_SOCK_OPS_TCP_CONNECT_CB && !is_loopback(skops) && !is_smartgate_agent()) {
        bpf_setsockopt(skops, IPPROTO_TCP, TCP_USER_TIMEOUT, &timeout, sizeof(timeout));
        bpf_setsockopt(skops, SOL_SOCKET, SO_KEEPALIVE, &keepalive, sizeof(keepalive));
        bpf_setsockopt(skops, IPPROTO_TCP, TCP_KEEPIDLE, &keepidle, sizeof(keepidle));
        bpf_setsockopt(skops, IPPROTO_TCP, TCP_KEEPINTVL, &keepintvl, sizeof(keepintvl));
        bpf_setsockopt(skops, IPPROTO_TCP, TCP_KEEPCNT, &keepcnt, sizeof(keepcnt));
    }
    // sock_ops must return 1; anything else is reported back to the stack as a failure.
    return 1;
}

char LICENSE[] SEC("license") = "GPL";
