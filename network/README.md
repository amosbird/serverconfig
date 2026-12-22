# Network Stack

This directory defines local policy routing around two independent tunnels: SmartGateAgent
(IOA) and Tailscale. The repository selects traffic for those tunnels, but it does not own
their bootstrap, health, or recovery.

The intended outcomes are:

- the current LAN and its infrastructure use the physical network;
- destinations in `~/.routefile` use the physical network;
- Tencent intranet traffic selected by static ranges or SmartDNS uses IOA;
- all unmatched traffic uses the selected Tailscale exit node.

## Components and ownership

Ownership is deliberately narrow:

- **systemd-networkd and the kernel** own `main`, interface addresses, connected routes, and
  the physical default route. The repository installs `ManageForeignRoutingPolicyRules=no` and
  `ManageForeignRoutes=no`, so networkd does not garbage-collect route/rule objects owned by
  Tailscale, SmartGateAgent, or `network-reconfigure`.
- **`scripts/network-reconfigure`** owns the repository's rules at priorities 500, 1000, 1150, 1151,
  1500, 1501, and 3000; the atomic `cn_direct`/`cn_direct_next` ipsets; the `NETMODE_IOA` chain and
  its OUTPUT hook; the exact CN MASQUERADE rule; the post-srcnat source guard; table
  `wired_underlay` (19); and the generated DHCP and office SmartDNS fragments.
- **SmartDNS** owns the domain-derived `ipset ioa` membership.
- **`network/ioa-netns`** (`ioa-netns.service`) owns the `ioa` network namespace that iOA runs in,
  the `veth-ioa` pair, host rules 600-602, its `ioa_netns` nft tables, and the default in table
  `ioa` that hands the host's tunnel traffic to the namespace. See `network/ioa-netns.md`.
- **SmartGateAgent**, inside the namespace, owns `tun0`, mark `0xa38`, and its tables `20` and
  `230` there. It routes exactly as the vendor intends; nothing intercepts its `ip` calls.
- **Tailscale** owns `tailscale0`, mark `0x80000/0xff0000`, table `52`, DERP and control-plane
  selection, the exit-node preference, and tunnel recovery. No local policy forces DERP or disables
  direct UDP.

Operator tools respect the same boundary. `scripts/network-status` observes repository and
owner state without changing it. `scripts/netfix` may force reconciliation of repository-owned
objects, but it does not change tunnel preferences or owner-managed tables.

`/usr/lib/iOA/bin/iOA` and `/usr/lib/iOA/bin/SmartGateAgent` are symlinks to the versioned vendor
ELFs, installed by `restore.sh`; there are no wrappers. `ngnclient.service` starts `iOA` inside the
namespace (`ngnclient.service.d/netns.conf`), and `iOA` launches the agent by its full path, so the
agent's comm is `SmartGateAgent` (what `killall SmartGateAgent` matches) and its argv[0] is the
launch path (what the GUI scans `/proc/*/cmdline` for). `ioagui.service` starts the GUI only while
`ngnclient.service` is active, so a GUI without its daemon is skipped rather than looping.

The GUI stays in the host namespace and reaches the daemon on `127.0.0.1:56100/56101` through the
`ioa-port@` socket proxies. It also opens its own HTTPS connections to the iOA cloud; those are
unmarked and follow the Tailscale exit node. That is deliberate: the GUI is a status display, and
its cloud traffic does not need the physical path.

## Effective policy

| Priority | Match | Lookup | Purpose |
|---:|---|---|---|
| 500 | `fwmark 0x80000/0xff0000` | `main` | Let Tailscale-owned transport packets reach the physical network. |
| 600 | `iif veth-ioa` | `wired_underlay` | iOA's own traffic prefers the authorized office wire (`network/ioa-netns`). |
| 601 | `iif veth-ioa`; `to 198.18.170.0/30` | `main` | Otherwise iOA uses the physical default; return path to the namespace. |
| 602 | `iif veth-ioa` | `prohibit` | Never let iOA's traffic fall through to Tailscale. |
| 1000 | `main` with `suppress_prefixlength 0`, plus current `scope link` routes, physical gateway, declared link-local destinations, captive-portal resolvers, and the office resolvers from the wired lease | `main` | Keep the actual LAN and its required infrastructure direct. |
| 1150 | exact `fwmark 0x1`, then unmarked `10.0.0.0/8` and `192.168.255.0/24` | `ioa` | DNS-classified IOA payload, a literal-address fallback for Tencent destinations, and iOA's own resolver network. |
| 1151 | exact `fwmark 0x1` | `prohibit` | Fail closed if table `ioa` has no route. |
| 1500 | exact `fwmark 0x2` | `main` | Send optional CN-accelerated traffic through the current physical default. |
| 1501 | exact `fwmark 0x2` | `prohibit` | Fail closed if main has no route; never fall through to Tailscale. |
| 3000 | `100.64.0.0/10` | `52` | Reach tailnet peers through Tailscale. |

Table `ioa` holds a single `default via 198.18.170.2 dev veth-ioa`: whatever 1150 selects enters the
namespace, where SmartGateAgent's own default carries it into `tun0` and the namespace masquerades it
to the tunnel address. iOA's control traffic never touches the host's policy above 600, so it needs
no owner mark. While the office wire is 802.1X-authorized, `network-reconfigure` keeps
`default via <gateway> dev <wired> onlink` in `wired_underlay` and flushes it otherwise, so
table `wired_underlay` has absolute preference for iOA's own traffic at the office. This follows
the authorization, not on hard-coding `wlan0` or assuming every Ethernet interface is Tencent
Ethernet.

tinyproxy's uid-owned upstream packets are marked `0x1` before the routefile mark, so every connection
it opens enters table `ioa`, including literal addresses the tailnet client already resolved. Replies
toward `100.64.0.0/10` are left unmarked so 1150 cannot pull the client return path into the tunnel.

Earlier versions ran iOA in the host namespace and needed an `ip` shim (fixing SmartGateAgent's
rules at 1100/1200), an owner mark `0x1000000` at 400/401 with its own MASQUERADE, and a `tun0`
MASQUERADE. All of it is gone; the cutover removed what it had left on this host.

### Routefile is optional acceleration

`scripts/updateroutes` generates `~/.routefile` as a canonical CIDR-per-line data file.
`network-reconfigure` validates it into the inactive `cn_direct_next` hash:net set and swaps that
set with `cn_direct` atomically. `NETMODE_IOA` consults SmartDNS's `ioa` set first and classifies a
matching unmarked destination as exact mark `0x1`; priority 1150 sends that mark into table `ioa`.
Only destinations the business classification does not claim reach the routefile, which classifies
them as exact mark `0x2`, rerouted through `main` by priority 1500.

Business classification leads despite the routefile being the more specific list, because the two
are not comparable kinds of evidence. `ioa` is a hand-curated set of the domains and addresses that
are reachable through the tunnel, while the routefile is thousands of APNIC country prefixes
regenerated wholesale. A destination can easily be both — work mail resolves to public addresses
that sit inside CN allocations — and there the curated judgement is the one that is right: the
service is reachable, and payable, only as an intranet client. Letting the coarse list win sent
those requests out the physical interface as ordinary Chinese traffic, which the service answered
with an IP restriction instead of the mailbox.

The ordering cannot cost anything on the intranet itself: `updateroutes` takes only APNIC's CN
public allocations, so `cn_direct` holds no `10/8` member and never competes with the business set
there. Its cost is bounded to public addresses that SmartDNS has deliberately claimed for the
tunnel, which is the one class of destination the routefile should not be deciding.

The routefile is never required for connectivity. Missing, empty, or comment-only input
atomically disables CN acceleration. Malformed input preserves the last known-good set and
does not fail reconciliation of LAN, IOA, Tailscale, DNS, or firewall policy.

CN acceleration is also gated adaptively on whether the physical uplink is actually in China:
`scripts/network-probe-uplink-ip` observes the physical uplink's public IPv4 over a pinned
(`SO_MARK` + `SO_BINDTODEVICE` + source bind) TLS probe, cached per association
(`interface|SSID|BSSID|gateway`) in `/run/network-reconfigure/uplink-locality`. When that public
address falls outside `~/.routefile` (i.e. an overseas gateway), `network-reconfigure` atomically
empties `cn_direct` and removes priorities 1500/1501 so domestic traffic follows the selected
Tailscale exit node instead of leaking out the foreign physical link. Roaming back onto a CN
uplink re-enables `cn_direct` automatically; inconclusive probes (captive portal or timeout) are
not cached so the next run retries. A stale set can
only choose direct physical egress for additional destinations; it contains no interface or
gateway and therefore cannot blackhole traffic after an AP change. The retired tables `cn`
and `cn_stage` are flushed, their names are removed from `rt_tables`, and no policy rule
consults them.

`updateroutes` accepts only exact APNIC `CN|ipv4` records whose status is `allocated` or
`assigned`, validates power-of-two counts and network alignment, collapses the result, and rejects
an implausibly small response. It writes and fsyncs a temporary file beside `~/.routefile`, then
uses `os.replace`; an interrupted download, parse failure, short response, or write failure leaves
the previous file byte-for-byte intact. Identical output is a true no-op. The path unit watches
the routefile, so only a successful changed replacement requests reconciliation.

Only networks currently present as kernel `scope link` routes are considered local. Broad
RFC1918 assumptions are intentionally absent: an unrelated private destination follows the
normal unmatched policy. The physical gateway is an explicit priority-1000 exception because a
LAN can overlap `10/8`. DHCP resolvers receive an exception only while the lease advertises an
RFC 8910 captive portal; without that portal SmartDNS does not use them and sending arbitrary
traffic to their possibly public addresses outside the exit node would violate fail-closed.
Declared link-local destinations are covered below.
While an 802.1X-authorized wired link has both an address and a DHCP gateway, `network-reconfigure`
takes the office resolver addresses from that link's DHCP lease, pins those exact addresses to
`main`, and gives each one a host route through the wired gateway; it removes all of that with the
office fragment when the link disappears. Both halves are necessary. The addresses come from the
lease rather than a checked-in list because each office advertises its own resolvers — this site
hands out `21.7.193.132`, `21.7.193.156` and `10.76.9.15`, none of which were among the three
addresses the repository hardcoded until 2026-09-20, so the pins named resolvers that do not exist
here. The host routes exist because the office link deliberately contributes no default route to
`main`, so a pin to `main` had nothing to resolve the address through: all three timed out while the
same queries answered in milliseconds once routed through the wired gateway.

Those enumerated pins are a snapshot, so priority 1000 also carries `from all lookup main
suppress_prefixlength 0`. It asks the kernel for `main` without its default route, which is exactly
the set of destinations that are on-link at this instant, and needs no snapshot to stay correct.
This matters because the priority-1150 `10.0.0.0/8` rule and table `ioa` both outlive any single
reconciliation: roaming between two different `10/8` subnets leaves the pins naming the previous
LAN while the new gateway is itself inside `10/8`, so without the suppressed lookup the new gateway
is routed into `tun0` until the next run finishes — observed at up to 21 seconds. The interface
holds an address and a default route while nothing beyond it is reachable, which is
indistinguishable from a dead network. Suppressing prefix length 0 is deliberately not a bypass of
IOA selection: a `10/8` destination that is not on-link still has no route in `main` other than the
suppressed default, so it falls through to priority 1150 and table `ioa` as before.

### A link-local destination is not a private one

The selected exit node is a default route, so every destination without a more specific route
leaves for the far end of the tunnel. Most of the time that is the intent. It is wrong for a
destination that only means something on the network the machine is attached to, and no property
of an address distinguishes the two: a hotel can give its portal any public address it owns.

On 2026-09-24 JinJiang's portal on `172.16.16.1` redirected to a login page at
`portal.linkbroad.com`, which resolved to `1.1.1.5`. Everywhere except that LAN, `1.1.1.5` is
Cloudflare anycast. The request went to the exit node in Singapore, a real Cloudflare host
answered, that host had no certificate for the name, and Chrome reported
`ERR_SSL_VERSION_OR_CIPHER_MISMATCH` — a TLS error describing a routing fault, with the portal
never contacted at all. The network's own resolver was answering `1.1.1.5` for that name the whole
time: the interception hotels apply to cleartext UDP DNS was returning the useful answer, while
the truthful public answer `106.14.39.79` serves an empty placeholder page. This is also why the
portal name must be resolved by the network, not by a truthful resolver.

Two sources declare the set, and both end up in the priority-1000 band with a host route through
the current physical gateway:

- `network/direct.conf`, an operator-declared list of addresses, prefixes, and hostnames.
- The lease's RFC 8910 option 114, when a network advertises one. This hotel network does not,
  which is why the file exists at all.

A hostname from either source is resolved through the lease's resolver **bound to the physical
address**, and that binding is the mechanism rather than a detail. An unbound query is settled by
the first route lookup, which is the tailnet's table 52 whenever an exit node is selected, and it
returns the public placeholder — so the pin would name the wrong host, which is worse than no pin.
Binding to the interface's own address matches its source rule and puts the query on the physical
path, where the network's real answer lives.

"The resolver could not be reached" and "the resolver says this name has no address" are different
answers, and conflating them is what turns a DHCP renewal into a broken portal. A lease mid-renewal
has no resolvers to ask, and treating that silence as evidence withdrew the pin on a run that still
exited zero, so nothing reported it — the failure mode was a portal that stopped working minutes
after the network wobbled, with no trace of why. Only a resolver that *answered* without an address
withdraws a pin; an unreachable one holds the last known answer, cached in
`/var/lib/network-reconfigure/link-local-resolved`, and logs a warning. The cache is keyed by the
entry as written and is rebuilt every run, so deleting a line from `network/direct.conf` still
withdraws its pin on the next run — the fallback cannot resurrect a destination the file no longer
declares.

The rule alone is also not enough. A rule that matches but whose `main` lookup finds nothing
continues at the next rule, so the route has to exist as well; both are reconciled together, and
the routes carry protocol `66` so withdrawal names exactly this script's own rows. Entries removed
from the file are withdrawn on the next run, and reconciliation happens before the no-change early
exit, so a DHCP renewal that drops the route is repaired by the next `network-reconfigure` instead
of by hand. That is the whole difference between this and the `/32` a person adds by hand, which
survives nothing.

Keep the list short. A declared destination outranks the IOA and CN bands, so a wrong entry sends
traffic that should have been tunnelled onto the local network, where nothing will answer.

### Finding the portal, and opening the page that can log in

The name of the portal is not the page that authenticates a station, and reaching the wrong one looks
like a broken network. Two networks, two different symptoms, same cause:

| Network | Bare hostname serves | What can log in |
|---|---|---|
| JinJiang | a 78-byte empty page | the same host, at `/reurl.php` |
| Atour | the single character `1` — a health check | `…/web/mobile.html?gx_token=…` |

The URL that works is the one the gateway itself produced, because it carries a session token minted
for that association. Nothing can construct it; it has to be observed.

`network-reconfigure` observes it with `curl -L -o /dev/null -w '%{http_code} %{url_effective}'`
against three well-known cleartext canaries on the **physical** interface, and records the landing URL
at `/run/network-reconfigure/captive-portal-url` — under `/run`, because the token it carries is only
meaningful for the association that produced it. Four things about that probe are load-bearing:

- `%{url_effective}` alone is not enough. **A failed request reports the URL it failed to reach**, so a
  canary that never connected is byte-identical to one the link answered as itself. Comparing only the
  URL therefore reads "not gated" from a link that has merely not come up yet — which is what made the
  first version return nothing twenty-two seconds after association and stop, without trying the
  canary that had come up. The status is what separates them: `000` is no evidence and the next canary
  is tried, while a real status on the original URL is a verdict that ends the search.
- The probe must be bound to the physical interface. The tunnel answers otherwise, and an exit node in
  another country answers a great deal.
- An address on this segment is never pinned, because reaching it needs no routing decision and pinning
  one installs a host route whose next hop is itself: Atour produced `192.168.64.254 via
  192.168.64.254`. When the redirect leads to a bare address, that address is asked for its page
  instead, which is where such a network keeps the hostname.
- A hostname from the redirect wins over an address, and a name is what gets pinned.

`scripts/portal-login` opens what was recorded. It prints the URL before launching the browser, so a
failure to launch still leaves something to paste, and `--print` and `--status` are there for scripts
and for asking rather than acting. When the reconciler has not run yet — a fresh association, or a link
whose probe found every canary unreachable — the script repeats the probe itself rather than sending
the operator to a page that answers `1`.

The probe has three answers, and they are not interchangeable:

| Verdict | What was observed | What happens |
|---|---|---|
| `open` | the canary's own success document, or RFC 8908 `"captive": false` | forget the login URL and take the notification down |
| `captive` | a redirect, or RFC 8908 `"captive": true` with `user-portal-url` | record that page and offer it once |
| `unknown` | timeout, DNS failure, HTTP `000` | leave the previous URL alone and do not notify |

A lease that carries RFC 8910 option 114 is asked for the RFC 8908 JSON first, on the physical
interface, resolved through that lease's own DNS. A definitive answer is the verdict. JinJiang and
Atour send no option 114, and an API that cannot be read is the same shape: the canary runs.
`generate_204` is open only on 204. The other canaries are open only on 200 whose body is their
success text. A 200 login page at the canary's own URL is not an open network.

`scripts/portal-notify` offers the recorded page as a desktop notification. Five details are not
optional:

- **It follows the session, not `GUI`.** `GUI` is an argument to `restore.sh`. The systemd unit's
  environment is empty, and treating that as headless is what dropped the offer on 2026-10-01 after
  the probe had already logged `wifiportal.yaduo.com`. A session bus under `/run/user` is the signal
  that someone can see a notification. An explicit empty `PORTAL_NOTIFY_GUI` still means headless.
- **It is offered once per association, not once per URL.** The association is the interface, the
  AP and the gateway. A hotel mints a new token on every probe; deduplicating on the URL would
  notify again for the same connection. The click reads the URL at the moment it is acted on, so
  the token can still be refreshed underneath a notice that is already up. Dismissing or letting
  the notice expire sticks for that association. A different association notifies again, and so
  does captivity that returns after the link was actually open.
- **It keeps checking while it is up.** Every few seconds `portal-login --verdict` asks the link
  again. One `open` is handed back to `network-reconfigure`; if the reconciler agrees, it deletes
  the login URL and `dunstctl close` withdraws notice id `99114`. That withdrawal is not a
  dismissal. If the reconciler still calls the link captive, polling stops and the click decides.
- **It runs in a transient scope.** The notification blocks until it is acted on or expires, and
  reconciliation must not wait two minutes for a click that may never come. `setsid` is not enough
  to outlive the script: this unit is `Type=oneshot`, and the default `KillMode` kills every process
  left in its cgroup, session or not. `systemd-run --scope` puts the waiter in a different cgroup.
- **It drops privileges before notifying.** root cannot reach a user's dunst — the session bus
  authenticates by uid, and a root process connecting to `/run/user/1000/bus` is refused with
  `Error sending credentials`. `setpriv --reuid=… --regid=… --init-groups` with `XDG_RUNTIME_DIR` and
  `DBUS_SESSION_BUS_ADDRESS` set is what makes it land. Opening the URL needs `HOME` too: without it
  `xdg-open` writes its MIME cache under `/root` and fails before reaching a browser.

The notice carries **one** action. `dunstctl action` invokes a notification's default action, and
with two registered it resolves to neither and only closes the notification — measured on dunst
1.13.2, where one action returns `open` and two return nothing. Dismissing is a decision for this
association, so nothing is retried until the association changes or the link has been open.

`dunstrc` also had to change. dunst's default left click is `close_current`, so clicking a
notification dismisses it and never reaches the action it advertises; a notice that says "click to
open" has to mean it, and `mouse_left_click = do_action, close_current` is what makes the click do
what it says.

Nothing in any of these places authenticates anything. The page is where a phone number, a room
number or a WeChat scan goes, and that is the user's to do.

### Which Ethernet link is the office LAN

The office LAN is the link that the office LAN authenticated. `office_wired_authorized` asks the
802.1X supplicant, and the office SmartDNS fragment, the resolver pins and the table 19
advertisement all hang off that one answer.

Two weaker judgements were tried on 2026-09-20 and both were wrong on the same axis. Matching any
Ethernet name hands all three to a phone tethered over USB, mapping intranet domains at the phone's
resolver and pointing SmartGateAgent's underlay at the phone's gateway. Matching the registered
adapter's hardware address identifies the dongle rather than the network: the same dongle in a hotel
port claims to be the office LAN, and any other card in a real office port is missed.

Rejecting the adapter as a way of classifying the network says nothing about whether that adapter's
registered address matters, and conflating the two is what broke authentication — see the registered
wired identity below.

Authorization is also the honest reading of a port that hands out a lease and then refuses to
authorize us. This one sat at `HELD`/`suppPortStatus=Unauthorized` after EAP-TLS failure: no
internet, and its resolvers answered some intranet names and not others. Declining to call that the
office LAN is what keeps iOA's bootstrap on the public endpoint it can actually reach. It has one
visible cost — while such a port is up and iOA's tunnel is not, intranet names time out in the `ioa`
group instead of being answered by resolvers that happen to work. That group is
`-exclude-default-group` on purpose, so there is no public fallback, and the state resolves itself
when the tunnel comes up.

A link with no supplicant at all — a tether, a hotel port — fails the same check for the same reason.

### Which wired gateway deserves the default route

`network/systemd-network/20-wired.network` matches every Ethernet link and takes the address and
nothing else. networkd cannot tell an office port from a tether, because what distinguishes them is
what the network does and `[Match]` cannot express that.

So `reconcile_wired_default_route` decides, and it installs nothing until one TCP handshake through
the offered gateway has crossed to the public anchor the debug captures already use. That direction
of fail-closed is the one that matters: the office gateway reaches the intranet and not the internet,
and a default route from it at metric 100 outranks Wi-Fi and blackholes the host, whereas a tether
that does reach the internet gets its route a moment after the lease instead of never. Accepting the
gateway from the lease is what made USB tethering look dead on 2026-09-18 — the address arrived and
nothing else did.

The probe needs a route to the anchor before any default route exists, which is what its temporary
host route is for; it is withdrawn on both outcomes. Exit 2 from `network-probe-tcp` means the probe
never reached the path and measured nothing, and is not read as success — installing a default route
on that would be installing one on no evidence. The route is removed by device rather than by
gateway, because a link that moved to another network leaves a default route naming the old gateway,
which is exactly the blackhole this exists to avoid.

### The registered wired identity

`network/systemd-network/10-tencent-wired.link` presents the registered address
`08:3a:88:5a:b5:37` on the office adapter. Tencent's NAC has that address on file for this adapter,
and its EAP-TLS authorization depends on it: a cryptographically valid session is still refused
without it. This is device identity and decides nothing about which network a link is on, which is
the separate question the section above answers.

The match is the adapter's `PermanentMACAddress=00:0e:c6:5d:e7:88`, not the USB port it occupies.
Until 2026-09-20 it was `Path=pci-0000:00:14.0-usb-0:1:1.0`; the adapter moved to `usb-0:6:1.0`, the
override silently stopped applying, and EAP-TLS failed from then on. The journal has both states,
readable from the link-local address each MAC produces:

| Date | Link-local | Result | Lease |
|---|---|---|---|
| 2026-08-24 | `fe80::a3a:88ff:fe5a:b537` (registered) | `EAP-SUCCESS` | `10.76.165.31/24` office |
| 2026-09-20 | `fe80::20e:c6ff:fe5d:e788` (hardware) | `EAP-FAILURE` | `10.76.76.210/26` quarantine |

Restoring the override on 2026-08-10 flipped the same machine from the quarantine lease to the office
one within a minute, which is the causal half of the same evidence.

The file was deleted on 2026-09-20 on the grounds that the override was not applying, which was the
wrong reading: an override that is not applying is one to repair. Deleting it did not cause that
day's failures — the port move had already disabled it, and the first failure at 14:41 predates the
deletion — but it would have made the regression permanent. Matching the permanent address cannot
fail the same way, because it survives moving the adapter.

`NamePolicy=` and `AlternativeNamesPolicy=` are copied verbatim from `99-default.link`. The first
matching `.link` replaces that file outright for the device, so omitting them would hand naming to a
different policy, and `keep` is what preserves the `enp9s0u2u1u2` name that the udev rule below and
the `wpa_supplicant@` instance are both written against. That name comes from
`/etc/udev/rules.d/70-persistent-net.rules`, which is not owned by this repository and lists both the
hardware and the registered address, so the name holds whether or not the override has been applied.

A hardware-restricted udev rule matches USB identity `0b95:1790:00000EC65DE788` on every non-remove
net event and requests `wpa_supplicant@enp9s0u2u1u2.service`; handling the rename `move` event
preserves the request after udev changes `eth0` to its persistent name. Other computers and Ethernet
adapters do not start Tencent EAP-TLS. `BindsTo=` stops the supplicant when the USB adapter is
removed, and reinsertion triggers a fresh authentication session. `restore.sh` installs this policy
but never enables or starts a machine-specific instance.

The same udev file sets `power/persist=0` on the USB device (`0b95:1790:00000EC65DE788`). Across S3
suspend the USB bus loses power and the AX88179 chip reloads its factory EEPROM address
(`00:0e:c6:5d:e7:88`) into `AX_NODE_ID`. With Linux's default `power/persist=1`, `usb_port_resume()`
invokes `ax88179_resume()` -> `ax88179_reset()` -> `ax88179_get_mac_addr()` in place, which
overwrites `netdev->dev_addr` back to `00:0e:c6:5d:e7:88` without firing a udev `add` event —
silently undoing `10-tencent-wired.link` while `wpa_supplicant@` stays running with its cached
address, causing EAP-TLS to fail into the `10.76.76.0/26` quarantine VLAN and leaving iOA on Wi-Fi.
Setting `power/persist=0` forces a clean logical disconnect and re-enumeration on power-loss resume,
stopping the stale supplicant via `BindsTo=`, reapplying `10-tencent-wired.link` before `IFF_UP`,
and starting a fresh 802.1X session.

### iOA bootstrap follows office authorization

The base SmartDNS configuration maps `smartgate.oa.tencent.com`, `sgw.woa.com` and
`ioa.tencent.com` to the public `china` group, so iOA can bootstrap over any ordinary Wi-Fi, tether,
or hotel Ethernet.

The office fragment overrides those same names to the lease-derived `office` resolver group only while
the wired supplicant reports `Authorized` and the link has an address and DHCP gateway. The same
condition fills table 19, which the namespace's traffic consults first (pref 600), so the DNS answer
and iOA's route move together. Internal DNS with iOA still on Wi-Fi produced unreachable SYNs forever
on 2026-09-20; public DNS after authorization left iOA `outer net`. Leaving the office publishes
public DNS first and only then flushes table 19. A phone tether or foreign Ethernet has no authorized
supplicant, so it can never enable any office half.

`network-reconfigure` records `office` or `external` in `/run` after publishing the matching routes
and DNS, and takes no action on that edge. iOA tracks its own location: SmartGateAgent refetches
the scene from SmartGate every five minutes and on each network-change event, and one agent process is
observed flipping between `EXTRA` and `INTRA` in place on 2026-09-20, so a stale mode corrects itself
without help.

An earlier version `try-restart`ed `ngnclient` on that edge. That is not a refresh, it is a logout:
restarting the service stops `iOA.bin`, SmartGateAgent goes with it, and the session does not survive —
both restarts on 2026-09-21 were followed by `Need login user name[...]`. Unplugging the wired link at
17:15 that day destroyed a tunnel whose new agent had already fetched `EXTRA` and bound its DNS server
one second earlier, and the tunnel only returned after an interactive login. The state that restart was
written to repair — iOA stuck on `outer net` at an office desk — came from the wired link failing
802.1X, which the registered MAC in `10-tencent-wired.link` fixes at the source.

The `office` DNS group and `ipset ioa` deliberately have different names and jobs. `office` contains
only resolvers from the authorized wired lease, so those queries cannot race the tunnel resolver.
The `ioa` ipset classifies the resulting business addresses for priority-1150 tunnel routing. Reusing
the tunnel's `ioa` resolver group for office DNS would make “wired preferred” nondeterministic.

### The tunnel resolver exists only off the office LAN

`192.168.255.10` is `tun0`'s own address, and the DNS server answering there is iOA's own: its access
log records SmartDNS querying `192.168.255.10:53` and SmartGateAgent forwarding to intranet resolvers
such as `10.221.106.95:53` or, for public names, `114.114.114.114:53`.

That server is conditional. SmartGateAgent fetches a scene from SmartGate and starts its DNS only for
scenes 2 (`EXTRA`) and 3 (`OVERSEA`). On the office LAN the answer is `sceneID:1, sceneName:INTRA`,
and every network change logs `[DNS] start dns server fail : scene 1 is not supported` followed by
`toggleDNS to start dnsFail to start Local DNS`. The local switch is on (`Local DNS enable : true`);
the scene gate is what refuses. Archived agent logs match the laptop's travel exactly: `OVERSEA` and
`EXTRA` throughout 2026-09-16..19 away from the office with the DNS server running, both scenes on
2026-09-20 in transit, `INTRA` only for every sample since arriving. So on the intranet iOA expects
the site resolvers to answer, and a connection refused on `192.168.255.10:53` is correct behaviour
rather than a fault.

The consequence is that on the office LAN the `ioa` group has no upstream at all, and because it
carries `-exclude-default-group`, each domain aimed at it resolves nowhere. Every such domain must be
claimed by the office fragment for as long as the LAN is authorized, so `network-reconfigure` derives
those `nameserver /<domain>/office` lines from the base config's own `/ioa` mappings instead of
repeating them in the fragment. The previously hand-kept list had drifted to one domain out of ten,
which is why `mirrors.tencent.com`, `oa.tencent.com`, `m.tencent.com`, `es.tencentyun.com`,
`tencentelasticsearch.com`, `mnet2.com`, `mytsearch.com`, `production.polaris` and `tco-es.polaris`
all failed to resolve from an office desk on 2026-09-21 while `woa.com` worked. The `ipset /<domain>/ioa`
mappings stay in the base config untouched, so which resolver answers never changes how the resulting
addresses are routed.

The tunnel resolver does not cover every domain assigned to its SmartDNS group. While logged in off
the office LAN on 2026-09-21 it returned `NXDOMAIN` for `es.tencentyun.com`, `oa.tencent.com`,
`m.tencent.com` and `tco-es.polaris`; an office resolver reached through that same tunnel answered
them, and the resulting intranet services were reachable. `network-reconfigure` therefore remembers
the resolvers advertised by an authorized office DHCP lease and adds the subset inside
`IOA_STATIC_CIDRS` to the `ioa` group. The addresses are learned, not checked in, because every site
advertises its own. This site's two `21.7.x` resolvers are rejected: outside the office they route to
Tailscale rather than iOA, while `10.76.9.15` routes into the tunnel.

Pref 1150 routes each learned upstream into the namespace; there is no `-interface` binding, since
`tun0` is not a host device. With iOA logged in, SmartGateAgent proxies queries to it and rewrites
names covered by its forward policy to the same `100.12.0.0/16` fake IPs; uncovered names receive the
real intranet resolver's answer. Without the tunnel the namespace refuses the query rather than
letting it fall through to Tailscale. The learned addresses persist across reboot in
`/var/lib/network-reconfigure/intranet-resolvers`.

## SmartDNS IOA classification

`/etc/resolv.conf` is exactly `nameserver 127.0.0.1` and immutable, so every host query goes to
SmartDNS. SmartGateAgent tries to replace it with its tunnel resolver
(`Setting system DNS servers: [192.168.255.10 114.114.114.114]`, by renaming the file to
`/etc/resolv_ngn_backup.conf` first). The flag makes that rename fail with EPERM: 109 attempts by
2026-11-18, all logged as `operation not permitted`, none succeeded. Its last successful write of
`/etc/resolv_ngn.conf` dates from 2026-07-27. The flag was set by hand and recorded nowhere; it is now
owned by `network/resolv-pin`, which `restore.sh` runs after deploying SmartDNS. A symlink is never
accepted as a pin, because SmartGateAgent can rename the link itself.

The iOA-owned upstream is permanently declared in the base SmartDNS configuration as
`server 192.168.255.10 -group ioa -exclude-default-group`; learned intranet upstreams supplement it
as described above. Neither is generated from `tun0` state: link down/up and address-change events do
not rewrite the configuration or restart SmartDNS. SmartDNS caching is disabled globally and on both
listeners: every client query reaches the selected upstream, expired answers are never served, and no
prefetch runs. `rr-ttl-min 0`
disables SmartDNS's built-in 600-second TTL floor so clients receive the upstream TTL unchanged.
When IOA is unavailable, IOA-group names fail closed and may wait for the upstream timeout; they do
not fall back to a public resolver. Ordinary default-group DNS remains independent and continues
through its default and DHCP upstreams. On the office LAN that upstream is not merely unavailable but
absent by iOA's own design, which is why the office fragment re-points those domains at the lease
resolvers — see “The tunnel resolver exists only off the office LAN”.

SmartDNS adds addresses resolved for configured IOA business domains to dynamic `ipset ioa`.
That set is authoritative for domain-derived IOA classification regardless of the answer's prefix.
`NETMODE_IOA` first returns every packet whose mark is non-zero. An unmarked packet whose
destination is in `ioa` receives exact full-width mark `0x1`; priority 1150 routes that mark through
table `ioa`. The first lookup may have selected a Tailscale source before OUTPUT applied the mark;
`network/ioa-netns` masquerades everything entering the namespace, so that source never reaches the
tunnel. Marks such as `0x80000` or another non-zero value remain untouched.

Broad business suffixes can contain SmartGate's own bootstrap or proxy transport names. SmartDNS
therefore applies more-specific exclusions:

```text
ipset /sgw.woa.com/-
ipset /smartgate.oa.tencent.com/-
ipset /*-smartgate.oa.tencent.com/-
ipset /cloud-smartvpn.oa.tencent.com/-
ipset /http-cloud-smartvpn.oa.tencent.com/-
ipset /ioa.tencent.com/-
```

The `sgw.woa.com` exclusion includes its proxy subdomains. The wildcard and `cloud-smartvpn`
exclusions cover the regional SmartGate discovery names and scene/policy control plane observed in
SmartGateAgent logs. This keeps transport endpoints out of `ioa` without guessing their changing IP
addresses. No static `9/8` or `21/8` IOA route exists:
those prefixes use IOA only when a configured business-domain query adds the exact answer to `ioa`.
`100.12/16` is also domain-derived only: observed services in that range are already classified by
SmartDNS, so the former broad static rule was redundant. `10.0.0.0/8` remains the sole static IOA
fallback for literal-address clients that make no DNS query, subject to the earlier actual-LAN and
routefile rules.

## Tunnel independence and failure semantics

There is no local tunnel-coordination state machine. Tailscale discovers and selects its own
DERP/control paths and recovers its own link. SmartGateAgent establishes `tun0` and its escapes
inside the `ioa` namespace. Repository code does not discover tunnel endpoints or construct
alternate transport paths. Without `tun0` the namespace rejects forwarded host traffic at once
instead of carrying it out of the physical uplink.

The selected Tailscale exit node is intentionally **fail-closed**. If the exit node is
unavailable, unmatched/default traffic stops rather than leaking onto the physical network.
Local code must not detach the exit node, bypass it through `main`, call `tailscale down` or
`tailscale up`, or edit the exit-node preference.

### The 2026-09-14 17:46 outage is unexplained, and nothing here automates a recovery

An earlier revision of this file claimed the roam produced no netlink change, that tailscaled's
link monitor saw no delta, and that it therefore never rebound. The journal contradicts all
three, so `scripts/network-exit-watchdog` and its path unit were removed rather than kept on a
false premise. What the journal actually shows:

| Time | Event | Effect on the outage |
|---|---|---|
| 17:46:04 | roam to BSSID `f8:c6:50:58:b8:0b`, carrier flaps | timeouts begin at 17:46:09 |
| 17:48:47 | `DEAUTH_LEAVING`, wlan0 down 41s, address and default withdrawn | continues |
| 17:49:30 | tailscaled logs `LinkChange: major, rebinding` (`default-if-changed,ips-changed`) | continues |
| 17:50:02 | `systemctl stop ngnclient`, SmartGate policy and `tun0` torn down | continues |
| 17:50:09, 17:53:32 | two further Wi-Fi reconnects | continues |
| 17:53:48 | `systemctl stop tailscaled` | ends; last timeout 17:53:44 |

So tailscaled did rebind, and rebinding did not help. Stopping iOA did not help either: the
timeouts ran for another three and a half minutes at 14–24 per minute. A stale SmartGate
underlay is also ruled out for this window — the gateway stayed `10.36.48.1` and the address
stayed `10.36.50.129` throughout, so the table `230` default installed at 17:36:23 still matched
`main`. By 17:53:30 tailscaled reported `netcheck: UDP is blocked` with every DERP region
unreachable and a 45s control map POST failure, meaning its own physical-path sockets were
failing, not merely its peer path.

The one defect with hard evidence is on this side: `network-reconfigure` aborted on **every**
run for the whole window (`aborted at line 103/402 (exit 1); active IOA marking left in place`,
at 17:46:05, 17:48:24, 17:48:48, 17:49:11, 17:50:03, 17:53:33). Bands are reconciled in a single
final loop, so an abort leaves the remaining bands untouched — including pref 500, the Tailscale
transport escape. Policy was not converging while the only thing responsible for converging it
exited non-zero each time. That was the `sort: write failed: Broken pipe` pipefail bug, now
fixed and covered by tests.

Until the wedge is reproduced with that bug absent, there is deliberately **no automatic
recovery**: no repository code restarts `tailscaled`, rebinds magicsock, or reacts to link
changes on the tunnel's behalf, and the static checks enforce that. Capture the next occurrence
with `network-debug-capture` and diagnose it from evidence instead.

Other failures stay within ownership boundaries:

- without a physical network, external traffic can fail;
- LAN, routefile, and IOA traffic continue through their explicit higher-priority paths when
  those paths are available;
- if the tunnel is down, marked IOA traffic is refused in the namespace or prohibited at 1151;
- if the physical default disappears, iOA's own traffic fails with `prohibit` at 602 instead of
  using Tailscale;
- a reconciliation failure must not change table `ioa`, the namespace, or Tailscale table `52`,
  preferences, and recovery state.

### A dead control connection blocks TGT renewal for 10-15 minutes

After a suspend, a roam, or a network change, the GUI shows logged in while every intranet request
is refused. `client.log` shows `ParseBusHead error code:103009` and `get ticket result:-2` for every
ST request, with no `handle:type:10003` (the ngn heartbeat that renews the TGT). The heartbeat keeps
writing into a connection that the suspend killed. The peer sends nothing back, not even an RST, so
the stock `tcp_retries2=15` budget keeps the socket alive until `close:N,2,110|104|113`. Across
9/27-10/24 seven outages lasted more than five minutes, and five of those came with no address
change. So reacting to address changes cannot fix it.

Live on 2026-10-26 18:05: four `iOA.bin` connections had `backoff:9..11`, `rto:120000` and
unacknowledged Send-Q, and tcpdump showed correctly NATed retransmissions leaving `wlan0` without
any answer. `ss -K` on just those four brought `type:10003` back within 36s and ST within 52s.

The fix is `TCP_USER_TIMEOUT=20s` plus short TCP keepalive (`10s` idle, `3s` interval, `3` probes)
on every non-loopback connection `iOA.bin` opens inside the ngnclient cgroup. `iOA.bin` sets
`TCP_KEEPIDLE=120s` before `connect()`, which never fires because its ngn heartbeat writes every 60s
and resets the idle timer; overriding keepalive in `BPF_SOCK_OPS_TCP_CONNECT_CB` lets the kernel
reap a dead control connection while idle (typically 10-20s after resume) instead of waiting for the
next beat to write into the dead socket and stall another full 60s cycle.
`network/ioa-sockops.bpf.c` sets these options from a cgroup `sock_ops` program,
`ioa-sockops.service` pins it, and `ngnclient.service.d/user-timeout.conf` attaches it with
`BPFProgram=`. Nothing is injected into the vendor process.

`SmartGateAgent` is explicitly skipped by checking `bpf_get_current_comm` against the 14-byte
`SmartGateAgent` prefix (covering both the symlink and direct execution of `SmartGateAgent.bin.*`).
Go's `net.Dialer` calls `SetKeepAlivePeriod(15s)` *after* `connect()` — overwriting BPF's keepalive
with `15s/15s*9` while leaving `TCP_USER_TIMEOUT` intact. Because Linux's `tcp_keepalive_timer()`
ignores `TCP_KEEPCNT` whenever `TCP_USER_TIMEOUT > 0` and `15s + 15s >= 20s` (or the earlier `30s`),
losing even a single keepalive probe at `t=15s` made the kernel abort healthy idle proxy tunnels
with `ETIMEDOUT` at `t=30s` (measured 11x increase in `ProxyHttp Read ETIMEDOUT`, from `0.06%` to
`0.65%`), and cut active SSH tunnels during 20-39s transient drops ahead of OpenSSH's own
`ServerAliveInterval 10 * 3` budget. `SmartGateAgent` already manages its own control-plane timeouts
and Go keepalive, so leaving its sockets untouched avoids both regressions.

The drop-in only `Wants=` the loader: systemd skips a missing pin with a warning, so a failed load
falls back to the old behaviour and never stops the tunnel. The option only affects new connections,
so it applies after the next ngnclient start.

SmartDNS suffers from the same long-lived TCP blackhole when switching Tailscale exit nodes:
`tailscale0` stays up with the same local IP while the remote NAT egress changes, so established
DoT connections (`8.8.8.8:853`, `1.1.1.1:853`) silently drop packets and stall default-group DNS
for 4+ minutes under `tcp_retries2=15` (`tcp-idle-time` never fires while queries keep writing).
`network/smartdns-sockops.bpf.c`, `smartdns-sockops.service`, and
`systemd/smartdns.service.d/user-timeout.conf` apply the same cgroup `sock_ops` pattern with
`TCP_USER_TIMEOUT=2500ms` (skipping loopback), so SmartDNS aborts dead DoT sockets and reconnects
over the new exit node within ~3 seconds.

Keeping sockets alive past 60 minutes exposes a second vendor bug in `iOA.bin 1.0.4.55`: its
`[TicketOwner]` pool holds ~30 persistent `ApplyST` connections, the server load balancer closes
any connection with FIN on the first request after 3600s, and `iOA.bin` responds to an in-flight
FIN by replying with a default fake ticket (`103000`, HTTP 401) instead of reconnecting and
retrying. When a connection is closed while idle (`app_extra1 == NULL`), `iOA.bin` removes it
silently and opens a fresh connection on the next request with zero 401s. `ioa-reap-idle.timer`
runs `/usr/local/lib/ioa/ioa-reap-idle` every 5 minutes (stateless) to `ss -K` only `iOA`
non-loopback `ESTABLISHED` sockets with `Recv-Q=0`, `Send-Q=0`, and kernel `tcp_info`
`lastsnd`/`lastrcv >= 300s` (application data only, unaffected by keepalive probes), leaving
active 60s heartbeats, `SmartGateAgent`, and loopback IPC untouched.

A dead connection is not the only cause of 103009. `Current ticket expired, time = 86400` means the
server has expired the TGT, and only logging in again in the GUI fixes it. While iOA.bin keeps
running it keeps using the ticket it holds. A running daemon held one for 66h on 2026-10-27..30;
others expired after 23.9h and 36.5h, so there is no fixed lifetime. Every restart of iOA.bin
(its own SIGSEGV, about once a day, or a manual `systemctl restart ngnclient`) re-validates the
TGT within a minute. If that fails, iOA goes offline, stops SmartGateAgent and waits for a QR-code
login. Deployments therefore never restart ngnclient: the BPF bound applies to connections opened
after the next natural restart.

## Wi-Fi roaming and MAC identity

The generic `25-wireless.network` applies `IgnoreCarrierLoss=3s` to every WLAN. A carrier gap shorter
than the grace period retains the address, connected route, and physical default route; a longer loss
expires the grace and performs normal DHCP teardown, so a roam to a BSSID on another IP subnet cannot
keep a stale gateway. The value is deliberately finite: `yes` and `infinite` are rejected by the
static checks because either could preserve an old lease indefinitely after leaving a network.

The grace covers two gaps that are not real network changes. iwd roaming between access points
briefly drops carrier, and the kernel deauthenticates (`Reason: 3=DEAUTH_LEAVING`) before entering
S3 suspend. Without the grace, resume produced an observable failure: networkd processed the
carrier loss only after resume, iwd reconnected and DHCP reacquired the same lease within the same
second, and networkd's subsequent `Reconfiguring with 25-wireless.network` deleted the just-installed
default route without reinstalling it. The interface stayed associated with its address, so the
machine looked connected while `main` had no physical default until the Wi-Fi was manually
reconnected. `ManageForeignRoutes=no` does not prevent this: it stops networkd from collecting
routes owned by others, not from tearing down its own DHCP default route.

`network/iwd/main.conf` sets `AddressRandomization=network`, so ordinary SSIDs receive a stable
per-network MAC. The local secret profile `/var/lib/iwd/Tencent-WiFi.8021x` additionally contains
`AddressOverride=1e:dc:46:00:66:1b`, the MAC registered for the Android identity. That profile and its
EAP-TLS secrets are not repository-owned. `Tencent-WiFi` uses the normal wireless DHCP gateway and
physical routing; there is no special no-gateway `.network` file.

The iwd global setting takes effect after the next natural iwd start. Do not restart iwd merely to
apply it during an active remote session. Validate the MAC and routing on the next natural
`Tencent-WiFi` connection, and validate DHCP reconfiguration on the next natural room-to-room roam.

### The carrier grace can keep a lease that does not belong to the attached segment

Access points of one SSID can sit on different VLANs, each leasing its own subnet and gateway. A
reassociation inside the grace period keeps the current lease and sends no DHCP, and nothing else
checks whether that lease is valid behind the new access point. When it is not, the machine holds an
address and a gateway from a segment it is no longer on, which is a total blackhole that looks
exactly like a physical fault.

Resume is the reliable way to hit this. The kernel deauthenticates with reason 3 before suspending,
networkd processes that carrier loss only after resume, and iwd reassociates within the same second.
On 2026-09-18 the 12:20:14 suspend resumed at 12:24:10 onto an access point in the other VLAN with no
DHCP run at all, and the `/21` address with gateway `10.36.40.1` survived. The recovery at 12:25:35
worked only because that reconnect outlasted the grace and forced a full DHCP, which is why stopping
`ngnclient` and `tailscaled` appeared to be part of the cure and was not. A fast roam between access
points in different VLANs is the same failure without the suspend.

`scripts/network-dhcp-refresh` closes this: on every new association it renews, then confirms the
gateway named by the lease answers ARP and that the segment forwards, and replaces the lease with a
full DHCP (`networkctl reconfigure`) when it does not. A forced reassociation on 2026-09-18 at
12:34:41 reproduced the kept-lease state and the hook repaired it in eight seconds unattended.

### Roaming leaves the station unforwarded, and the repair is timed to the second

A valid lease is not sufficient. After a roam the controller can keep relaying DHCP while it refuses
to forward anything else, so the gateway answers neither ARP nor routed traffic. Two different things
have restored forwarding:

- **A full DHCP** (`networkctl reconfigure`). From 2026-10-01 to 2026-11-02 every one of 33 repairs
  was a full DHCP; the reassociation tried before it never helped once. The controller appears to
  need to relearn the station's address from a fresh DORA.
- **A reassociation** through `iwctl`, which rebuilt the controller's per-station authorisation on
  2026-09-18 when DHCP alone did not.

The ladder per association is therefore: renew, confirm; full DHCP, confirm; reassociate, confirm;
full DHCP again, confirm. Each step is attempted at most once, and every step logs its elapsed time,
for example `not forwarding after renew (+3.1s); running a full DHCP` and
`full DHCP restored forwarding (+4.4s)`, so an outage can be timed straight from the journal.

Confirmation is built to answer as soon as forwarding returns:

- every witness is probed in parallel, the first handshake decides, and the losing probes are killed;
- each probe times out after one second, and a step is re-polled every half second until its settle
  window (3s after a renew, 6s after a DHCP or reassociation) ends;
- `network-reconfigure.service` is ordered `After=network-dhcp-refresh.service`. Both path units fire
  on the same link change, and without the ordering the reconciliation usually took the shared lock
  first, so the repair waited behind it.

On 2026-11-02 at 16:39:19 the old ladder took 32 seconds: 17 waiting behind the reconciliation, then
renew, a futile reassociation and 8 seconds of settle before the full DHCP that fixed it. The same
sequence now reaches the full DHCP after the renew window, about three seconds after the roam.

`iwctl station disconnect` also clears iwd's autoconnect, so the reconnect is explicit and uses the
SSID read from the current link.

`REASSOCIATE_COOLDOWN` defaults to 20 seconds and is the only thing preventing a reassociation loop: a
forced reassociation produces a new association, which retriggers the hook. Walking through a
building produced a roam every ten to twenty-five seconds, so the floor stays short; inside it the
ladder stops after the full DHCP and reports failure.

### Do not try to stop iwd from roaming

This was tried on 2026-09-18 and reverted the same day. It is the wrong instinct twice over.

Moving `RoamThreshold`/`RoamThreshold5G` does not even change the behaviour that was observed. The
`signal:` field in iwd's `event: roam-info` line is the *candidate's* signal, not the current link's, and
reading it as the latter produced a false conclusion that RSSI was not the trigger. It was: each of the
day's eleven roams was preceded by exactly one `event: roam-scan`, which iwd only activates once the
current signal falls below the threshold, and none were `beacon-loss-roam` or `packet-loss-roam`.

Eleven `roam-scan` events producing eleven roams is a station walking through a building and correctly
following the signal. `DisableRoamingScan=true` suppresses that, and iwd documents the cost: the
station cannot roam properly, so walking out of range means holding a dying access point until it drops
rather than moving to a live one. Suppressing correct client behaviour to work around a controller that
stops forwarding trades a repairable two-second outage for an unrepairable one.

`network/test-static-policy.sh` fails if any of these directives reappears in `iwd/main.conf`.

### Do not aim the repair at a chosen BSSID either

The 2026-09-18 capture is genuine and unexplained by anything above: three 5GHz BSSIDs accepted
association, ARP and DHCP while dropping all 51 pinned SYNs, the controller eventually deauthenticated
the station, iwd selected the same AP's 2437MHz BSS, and the first SYN-ACK came back one second later.
The obvious repair is to reassociate to a specific 2.4GHz BSS rather than to the SSID.

It is not available. `iwctl station <dev> connect` takes an SSID; only `net.connman.iwd.StationDebug`
accepts a BSSID, and that interface exists solely in developer mode, which needs a drop-in replacing
iwd's `ExecStart`. Deploying that cost the machine all wireless: developer mode also drops
autoconnect, the `ExecStartPost` added to restore it exited non-zero, systemd therefore tore iwd down
after each start, and five restarts later the unit sat in `start-limit-hit` with no station at all.

Two things make that a bad trade even if the `ExecStartPost` were fixed. Owning the `ExecStart` of the
daemon that carries the only link means every iwd upgrade can strand the machine, and the failure mode
is total rather than the repairable outage it was meant to shorten. And the repair burned its own
reassociation cooldown slot before calling the unavailable command, so the generic reassociation that
does work was skipped entirely — the workaround was strictly worse than no workaround.

So the repair reconnects to the SSID and lets iwd choose. On a 5GHz blackhole that can reselect the
broken plane, and then the next association triggers the hook again. `network/test-static-policy.sh`
fails if any `iwd.service.d` drop-in reappears.

### The repair and the policy reconciliation raced, which is why roaming only broke with the tunnels up

On 2026-09-18 roaming recovered by itself with `tailscaled` and `ngnclient` stopped, and did not with
them running. That asymmetry is the evidence, and it points at neither service being special: it points
at how much work `network-reconfigure` has to do.

`network-reconfigure.path` and `network-dhcp-refresh.path` both watch `/run/systemd/netif/links`, so
one association starts both of them at the same instant. `network-reconfigure` serialises itself with
`flock -w 60 /run/lock/network-reconfigure.lock`, and the journal shows it taking one to five seconds
per run. `network-dhcp-refresh` took no lock at all, and its repair for an unforwarded station is
`iwctl station disconnect` followed by `connect`. So the repair removed the link while reconciliation
was building policy against it, and the result is table `ioa`, Tailscale table `52` and the pref 500
transport escape all referring to an address that had just been withdrawn.

With both tunnels stopped there is almost nothing for reconciliation to build, so the same race is
harmless and the repair looks reliable. Starting them does not introduce a new fault; it makes an
existing one reachable.

The fix is that `network-dhcp-refresh` now takes the same lock. Nothing else needs coordinating,
because a reassociation changes `/run/systemd/netif/links` and reconciliation therefore runs again
against the repaired link. `network-reconfigure.service` also gained `StartLimitIntervalSec=0`: it is
triggered far more often than the repair is, so a roam every ten to twenty-five seconds would exceed
the default five-in-ten allowance, fail its path unit, and stop all policy reconciliation silently —
the same trap that had already disabled the repair hook.

`network/test-dhcp-refresh.sh` holds the lock and asserts the repair blocks on it, measured by elapsed
time so that removing the `flock` fails the test rather than passing it.

This also puts the 2026-09-14 17:46 outage back in play as **an unconfirmed hypothesis**, not a
conclusion. That window is attributed above to stopping `tailscaled` at 17:53:48, but there was a
Wi-Fi reconnect at 17:53:32, sixteen seconds earlier, and today's measurements show the unforwarded
state clears only on a reassociation and takes about seven seconds to do so, with timeouts trailing.
The reconnect is therefore a candidate cure that stopping `tailscaled` may have been credited for.
`netcheck: UDP is blocked` with every DERP region unreachable is also what an unforwarded station looks
like from inside `tailscaled`. Confirming this needs a capture where the gateway is ARPed throughout;
until then the window stays listed as unexplained.

### ARP is necessary and not sufficient, and treating it as sufficient hid a whole outage

ARP proves the gateway is on this segment and that the lease names the right one. It does **not** prove
the station is being forwarded, because the controller answers ARP at layer two while still refusing to
route — which is the exact state this hook exists to repair.

That was not a theoretical gap. On 2026-09-18 the roam at 13:20:16 was followed one second later by
`association f8:c6:50:13:d4:44 on wlan0: lease confirmed on this segment`, and the network was dead for
another 78 seconds until `tailscaled` was stopped by hand at 13:21:35. The physical path was not
working during that window: `tailscaled`'s bootstrap DNS dials, which go direct and not through the
tunnel, timed out against every DERP address, and `open-conn-track` reported `lastRecv` to the exit node
climbing 3s, 12s, 19s, 23s, 31s, 39s, 48s, 58s. ARP answered throughout, so the hook saw a healthy
segment and stopped escalating in the middle of the outage it was written to fix.

Forwarding is measured by `scripts/network-probe-tcp`, a TCP handshake that has to cross the
gateway, on the same `0x80000` probe mark. It stays pinned to interface, source and mark, and the
probe sets all three before `connect()`: marking an already-connected socket emits the tailnet source
address on `wlan0` and can get the host blocked. Exit code 2 means the probe never reached the path
and measured nothing, so it is treated as inconclusive rather than as failure — otherwise a broken
probe would reassociate on every association.

**Which address it dials decides whether the verdict is worth anything, and a hardcoded one is not.**
The witness is now a resolver the link's own DHCP lease advertises, on port 53, with
`216.239.32.117:80` demoted to a last-resort fallback. The two are not interchangeable evidence, and
`forwarding_targets` tags each one so `forwarding_works` can tell them apart:

- A resolver the lease advertises is one every client on the segment is told to use, so the operator
  needs it working. A handshake to it failing is evidence about *this segment*, and only this kind of
  witness may return "not forwarding".
- A hardcoded address is a guess about the outside world. `216.239.32.117` is Google, this country
  blocks it, and so the probe **failed on a segment that was forwarding perfectly well**. Because the
  DHCP T1 renewal retriggers this hook, that produced a forced reassociation every hour on the hour:
  72 spurious repairs over two days, each a visible drop, and the TLS handshake that the portal
  failure had already made fragile was torn down for a Google address that was never reachable.

So a static target may only ever confirm forwarding, never deny it. When it is the only witness that
denied, the hook logs `only a static probe target denied forwarding` and returns inconclusive instead
of repairing. A lease that is mid-renewal advertises no resolver at all, so that is the ordinary way
to reach the branch, not an exotic one.

A witness on this segment cannot decide anything and is skipped: reaching it needs no routing
decision, which is the same reason ARP proves so little. `off_link` asks `ip route get <addr> oif
<iface>` for a next hop, and it has to name the interface explicitly because the default route on
this machine belongs to the exit node.

ARP is still checked first, because it is cheap and fails fast when the lease belongs to another VLAN,
and because ICMP is not an alternative for either job: this network drops it outright, to the gateway
and beyond. `network/test-dhcp-refresh.sh` covers an answering gateway that does not forward, a
blocked static witness that must not repair, and a lease witness that still must; removing the probe,
collapsing the two kinds of witness, or letting a static target deny forwarding each fail it.

`arping` sends a real request rather
than reading the neighbour cache, so a stale entry cannot vouch for a gateway that is gone, and a
gateway from another VLAN cannot answer at all.

The hook records the association before acting, because reasserting a lease changes link state and
retriggers the hook. One renew and at most one full DHCP per association; a segment that stays broken
gets one attempt and the next association gets its own, so this converges instead of polling.

`network-dhcp-refresh.service` sets `StartLimitIntervalSec=0`. The path unit watches a directory
networkd rewrites on every link transition, and a burst exceeds systemd's default five starts per ten
seconds. Hitting that limit fails the *path* unit rather than just the service, which silently
disables the hook: that happened at 2026-09-17 20:38:29 and is why the 2026-09-18 resume went
unrepaired.

### The hook's state is uptime-based, so it has to die with the boot

Both stamps the hook keeps — the association start and the last reassociation — are derived from
`/proc/uptime`, which restarts at zero on every boot. The state directory was `/var/lib`, which does
not, so a stamp written during a long uptime outlived it and sat permanently in the future of a shorter
one. The cooldown compares `now - last` against 20 seconds, and with `last` in the future that
difference is negative forever: every reassociation was refused, silently, for the whole boot.

That is what the 2026-09-18 19:10 blackhole actually was. The roam at 19:10:49 took a correct lease on
the new segment, the gateway answered ARP once at 19:10:51 and then went quiet, and the hook ran on
that association and could do nothing but renew — the one step that provably does not help, because
DHCP is precisely the traffic the controller still relays. The stamp on disk read 84670 against an
uptime of 5718. The outage ran until 19:13:53, when the access point deauthenticated the station on its
own and reassociation to another BSS restored forwarding in a second: the same repair the hook was
holding off, three minutes late and not because of anything on this machine.

The state now lives in `/run/network-dhcp-refresh`, which is tmpfs and is therefore scoped to exactly
the same boot as the clock it stores. A stamp ahead of the current uptime is additionally treated as
absent rather than as a cooldown, so no future move of this state can reintroduce a silent refusal.
`restore.sh` deletes the old `/var/lib` directory, `network/test-static-policy.sh` fails if the state
leaves `/run`, and `network/test-dhcp-refresh.sh` covers a stamp from a previous boot.

### The three-minute roam outage is a source-address leak, and it is this machine's fault

The 2026-09-18 19:10 capture was read once as a controller-side problem on the grounds that the
blackhole began at the instant of the roam. That reading is wrong, and it missed that forwarding came
back in the middle and was destroyed again:

| time | event |
|---|---|
| 19:10:45–46 | roam to `f8:c6:50:58:b6:eb`; uplink dropped immediately, downlink never stopped |
| 19:10:49–50 | the repair reaches `networkctl reconfigure`, a full DHCP succeeds, `10.36.49.154` reacquired |
| 19:10:51.762651 | the gateway answers ARP — uplink is working again |
| 19:10:51.762787 | 136µs later, eight packets with source `100.88.203.53` leave `wlan0` |
| 19:10:56 onward | the gateway never answers again |
| 19:13:51 | the access point deauthenticates (reason 1); reassociation plus a full DHCP recovers in 9ms |

So there are two outages, not one. The first is about five seconds and is the known IP-learn story —
a full DHCP clears it, which is exactly what a roam looks like with both tunnels stopped. The second
is three minutes and starts 136µs after this station put an address it was never leased on the wire.

The leak is entirely repository-owned. `NETMODE_IOA` marks `cn_direct` destinations `0x2`, and
priority 1500 sends `0x2` to table main. All four leaked destinations were in the set
(`113.240.0.0/13`, `123.112.0.0/12`, `116.128.0.0/10`). The first route lookup happens before OUTPUT
marking and selects Tailscale's exit table, so the sockets themselves retain `100.88.203.53`; normal
operation reroutes them to main and source NAT presents `10.36.49.154` on wlan0.

The original diagnosis blamed an ipset refresh for changing that classification. The capture
disproves it: the before/after `cn_direct` files have identical SHA-256 hashes, and the before/after
mark chains are identical. The actual change was networkd removing the DHCP address and main default
at 19:10:49. Removing a MASQUERADE address also removes its connection state. A marked FIN then looked
up an empty main table; policy lookup failure continues at the next rule, so it fell into Tailscale
table 52 and created new no-NAT state. When main returned, the same exact `0x2` lookup selected wlan0,
but the ESTABLISHED no-NAT decision bypassed source NAT and exposed the tailnet source.

`-t nat -A POSTROUTING -o <physical> -m mark --mark 0x2 -j MASQUERADE` exists for precisely this and
works: with it in place and nothing else, `tcpdump 'src net 100.64.0.0/10'` on `wlan0` captures
nothing over 20 seconds while the rule's counter climbs by 19. What it cannot do is help an
already-established flow. The nat table is traversed only for a connection's first packet; once
conntrack has recorded that a flow needs no NAT, every later packet skips it. The eight leaked packets
were `FIN`s of long-lived connections, so nat was never consulted for them.

#### CN direct is one fail-closed lookup/stop band

Priority 1500 is now immediately followed by the exact same mark at priority 1501 with `prohibit`.
When main has a route, 1500 succeeds and nothing changes. During DHCP replacement, it cannot continue
into table 52: the socket gets `EACCES`, and no packet or no-NAT state reaches Tailscale. The lookup
and stop are installed and removed as one band — stop first when enabling, lookup first when disabling
— so an interrupted reconciliation can at worst leave CN traffic safely prohibited.

It is not connection pinning: fixing a connection
at `0x2` would still let an unsuccessful main lookup fall through, so it cannot repair this incident.

NAT reconciliation also used to delete every owned rule before adding the desired one. It now ensures
the desired output-device rule first and removes stale or duplicate copies afterward. During DHCP's
no-default interval it retains the rule for the requested physical interface, ready for the address
to return.

#### Final source validity belongs after srcnat

The obvious backstop — drop anything leaving the physical device with a tailnet source — was tried on
2026-09-18 and is wrong. `mangle POSTROUTING` runs at priority -150 and `srcnat` at 100, so at that
hook no packet has been through source NAT yet, including the ones about to be masqueraded correctly.
Installed live it dropped 19 healthy new CN connections per 20 seconds, visible as repeated `SYN`
retransmissions of the same source port. `network/test-static-policy.sh` now fails if such a rule
reappears there.

The final invariant is instead a native nftables filter chain at postrouting priority 110, ten after
srcnat. Healthy `0x2` packets have already been masqueraded and do not match. Any stale
ESTABLISHED packet still carrying a tailnet (`100.64.0.0/10`) source or a leaked `ioa` veth
(`198.18.170.0/30`) source is dropped before a physical interface sees it. The rule covers the same
wireless and wired name families accepted by `physical_device()`. Forwarded Tailscale traffic is
normally source-NATed before this guard as well; forwarding a raw tunnel source onto a
source-guarded LAN is invalid for the same reason as the local leak.

`tinyproxy` (uid 186) hits the same class of leak on socket close: it connects by IP on behalf of
tailnet clients so `-m owner --uid-owner` is the only rule marking those packets `0x1` into
`veth-ioa` (SNATed to `198.18.170.1`). Once `tinyproxy` closes a socket before the peer's FIN
arrives, kernel-emitted FIN/ACK/RST packets from the orphan socket carry no owning uid, miss
`-m owner`, fall through to `cn_direct` (`0x2`) or `main`, and leave on `wlan0` with the saved
`198.18.170.1` SNAT source — triggering a 180s WLC/FortiGate blackhole on `XLSMART Public`
(observed 2026-11-25 at 10:05:06, 10:08:15, and 10:27:41). `NETMODE_IOA` now persists the IOA mark
on conntrack bit `0x1/0x1` (disjoint from Tailscale's `0xff0000` mask) so orphan teardown stays on
`veth-ioa`, and `serverconfig_source_guard` also includes `198.18.170.0/30` as the post-srcnat
backstop. `network/test-tinyproxy-connmark.sh` reproduces the leak and verifies both layers.

`network/test-cn-fail-closed.sh` contains a required negative control, removes the physical address
and route, and proves all three layers: without 1501 a tailnet FIN enters table 52; with it table 52
sees nothing; after main returns the post-srcnat guard catches stale retransmissions while new
connections acquire physical MASQUERADE state.

### The carrier grace also suppresses the DHCP a Cisco WLC requires

The grace period has a second cost, behind a controller enforcing IP learning. A Cisco WLC
forwards a station's traffic only once it has learned that station's IP address, and it
deauthenticates with `reason: 108` (`CLIENT_DEAUTH_REASON_STA_NO_IP`) when it has not. The deauth
discards the client context, so the controller must learn the address again after the reassociation —
but a reassociation inside the grace period keeps the lease, so networkd sends no DHCP. Neither side
moves, and the controller deauthenticates again one IP-learn timeout later.

On `XLSMART Public` on 2026-09-17 this closed into an exact 2m01s loop. All three BSSIDs involved
(`f8:c6:50`, `88:9c:ad`, `5c:64:f1`) are Cisco; the default gateway `00:09:0f:09:00:12` is a
FortiGate. The correlation across that evening is exact:

| Reassociation | Next event |
|---|---|
| kept the lease, sent no DHCP (18:42, 18:44, 18:46, 18:48, 18:50, 19:03, 19:06) | `reason: 108` 2m01s later |
| ran a full DHCP, after a carrier gap outlasting the grace (19:00:49, 19:09:10) | loop ends |

Both `tailscaled` and `ngnclient` were stopped from 18:01:20 through 19:04:50, so neither takes part
in this. While the controller holds no address for a station it does not forward that station's data
either, which is what makes the state look like a physical fault: associated, correct routes, gateway
ARP unanswered.

The renew that `scripts/network-dhcp-refresh` already sends per association is what the controller
needs: DHCP is the one exchange it keeps forwarding while it holds no address for the station, and the
exchange is one request and one reply answered in about 4 ms. When the renew alone does not restore
forwarding, the gateway check fails and the same escalation to a full DHCP applies, which is a fresh
DORA and therefore relearns the address unconditionally.

An association is identified by BSSID plus the association start derived from `connected time`, so
`tun0` and `tailscale0` transitions on the same watched directory do not cause a renew.

`reason: 108` appears nowhere in the journal before 2026-09-17, and the 09-14, 09-15, and 09-16
incidents each show a completed DHCP transaction, so this particular loop does not explain them.

## Reconciliation and AP changes

`network-reconfigure.path` watches networkd link state and `~/.routefile`. Link-state changes,
including creation or removal of `tailscale0` and `tun0`, trigger an integrity reconciliation. Only
physical-link and DHCP data contribute routes: tunnel interfaces are not routing-rebuild inputs.
Tailscale and SmartGateAgent still receive link changes independently and repair their own state.
The extra reconciliation only restores repository-owned rules if another transition disturbed them.

The reconciler then:

1. atomically updates the generated DHCP and office SmartDNS fragments when their content changes;
2. derives actual connected-LAN and gateway rules, plus portal-scoped DHCP DNS rules when needed;
3. validates routefile prefixes into an inactive hash:net set and atomically swaps it active;
4. reconciles only the seven active repository-owned priority bands and removes the retired
   priority-1400 mark rule;
5. restores the dual-ipset, mark-0-only firewall policy and exact IOA NAT rule;
6. records the physical state only after a successful run.

### Failure-safe CN classification

The preferred routefile grammar is one IPv4 CIDR per non-comment line. The legacy
`route add|replace IPv4[/prefix] via GATEWAY table cn` representation remains read-only compatible
so an existing file can migrate without an outage; neither form is executed as shell or `ip`
input. Duplicate or invalid prefixes reject the candidate.

The candidate is loaded into `cn_direct_next`, exclusions are added as hash:net `nomatch`
entries, and one `ipset swap` publishes the complete set. Failed parsing or loading never changes
the active set. The saved state records both input hashes and a hash of the actual active entries,
so same-count drift is detected without coupling the classifier to a gateway. Missing or empty
input swaps an empty set active and removes priority 1500.

### Fingerprints and convergence

The saved physical identity is only an early-exit hint. Before skipping work, the reconciler
also compares desired and actual fingerprints for every owned priority band, checks the active
CN set hash, and verifies the complete firewall, ipset, and NAT shape. Comparison is
bidirectional: missing owned objects and unexpected objects inside an owned band both trigger
repair. Desired rules are added before stale rules are removed, and the final band must match
exactly.

This retains three important invariants across AP changes: captive-portal DNS remains reachable
without creating a permanent public bypass, CN acceleration immediately follows the current
`main` default without rebuilding, and tunnel-owned tables and marks remain untouched.

## Manual incident capture

There is no constant packet recorder. Arm the manual command before a planned roam to collect
before/after state and parallel captures on `wlan0` and `tailscale0`. The default window is 180
seconds:

```bash
scripts/network-debug-capture --duration 240 \
    "XLSMART planned roam: room A to room B"
```

The command uses non-interactive `sudo -n`, writes a root-only incident under
`/var/log/network-debug/incidents`, and retains the newest five incidents. It never changes routes,
firewall rules, tunnel preferences, or network services. `tailscale netcheck` does perform active
connectivity probes while collecting diagnostics. Individual diagnostic failures and timeout return
codes are recorded in `manifest.tsv` instead of aborting collection. Text command output is capped at
1 MiB per command and marked `truncated=true`; each deep pcap is capped at 8 MB. The route-event
summary is bounded separately: it keeps counts and first/last events, then retains the latest matching
events in a 900 KB byte ring (at most 5,000, with each line capped at 512 bytes), so it remains below
1 MiB without discarding the newest timeline tail. The snapshots include TCP/UDP sockets and
conntrack state, kernel network counters, interface statistics, packet counters, the `ioa` classifier,
the `ioa` namespace's addresses, rules and routes, iOA vendor logs, policy-owner logs, bounded
tailscaled goroutines, and this route-event timeline. During the capture,
`connectivity-timeline.tsv` probes four paths in parallel and records all three kernel route decisions
and the current BSSID on every sample, so a physical, Tailscale, iOA, or policy-routing failure can be
separated without restarting anything. Do not put passwords, tokens, or other secrets in the incident
note or command line.

| Column | Path it proves | How it stays independent |
|---|---|---|
| `ac` | whether mains power was connected at that sample | read from sysfs, so plugging in mid-capture is visible |
| `gateway_tcp` | TCP handshake with the default gateway | priority 1000 pins the gateway to `main` |
| `underlay_tcp` | TCP handshake with the Internet over the physical link | mark, device, and physical source are fixed before `connect()` |
| `exit_http` | the normal path, whatever policy currently selects | unmarked, so it follows the exit node |
| `ioa_http` | `ioa.tencent.com` over the corporate tunnel | unmarked, matched by the `ioa` classifier |

Only TCP is a liveness signal. Networks in use here answer ARP unreliably and drop ICMP outright, so
`underlay_icmp` and the `*-shape` snapshot probes record shape only: a failure there proves nothing,
and a success does not clear the path either. Treating a failed `arping` or `ping` as an outage
produced three wrong root causes on 2026-09-15; the marked TCP probes exist to prevent that.

The TCP columns and `manifest.tsv` carry the probe's exit code, and the three values mean different
things. Conflating the last two is what made the earlier captures unreadable:

| Code | Meaning | How to read it |
|---|---|---|
| 0 | the path carried a handshake | that path was alive at that instant; a success writes no output |
| 1 | timeout, refused, unreachable, or blocked | that path was dead, and the column identifies which one |
| 2 | the probe never reached the wire | it measured nothing, so it is not evidence either way |

Code 2 is expected during a roam: the sampler recomputes the physical source every second, and for a
moment after the address is withdrawn there is no source to bind. Reading that as an outage would
invent a failure the network did not have.

`scripts/network-probe-tcp` sets `SO_MARK` 0x80000, `SO_BINDTODEVICE`, and the current physical IPv4
source before calling `connect()`. All three are required, and the ordering is the whole point: the
first marked-TCP implementation applied the generic socat socket option after connecting, so the
kernel dropped the cached route, rerouted an established `100.88.203.53` socket onto `wlan0`, and
kept the source the first route had chosen. In incident `20260915T033547Z.YuwSeJ` the gateway's
final response was 19 ms before that leak and the physical path stopped responding on the next
sample. That capture is therefore probe-induced and cannot attribute the original outage to
Tailscale or iOA.

Two checks keep that defect from returning. `network/test-probe-source-isolation.sh` builds a
namespace with a physical and a tailnet interface, runs a deliberately wrong probe that marks an
already-connected socket, and requires it to leak the tailnet source onto the physical device before
requiring the real probe not to. A check that cannot detect the defect proves nothing, so the wrong
implementation is part of the test rather than a comment about it. `network/test-debug-capture.sh`
then rejects any capture that builds a marked socket itself, invokes the probe without pinning
device and source, or marks a `ping` without binding an interface.
`curl` cannot set `SO_MARK`, so an interface-bound `curl` is not an underlay probe — Tailscale's
fail-closed exit routing captures it and it times out whenever `tailscaled` is up, regardless of
physical health.

For a planned test, wait until the command prints `Capture armed` before walking to the other AP.
Keep one ordinary Internet request and one iOA page active during the move. If connectivity fails,
do not disconnect Wi-Fi and do not stop `ngnclient` or `tailscaled` until the command prints
`Network debug capture complete`; those actions destroy the state needed to identify the owner.
After completion, manual recovery is safe. Run one capture per roam direction.

`--bugreport` additionally runs `tailscale bugreport --diagnose`. This can upload diagnostic logs
to Tailscale and return a shareable identifier, so it is never run by default:

```bash
scripts/network-debug-capture --bugreport "incident note"
```

## Ruled out explanations for the XLSMART outages

Each of these was proposed, tested against recorded evidence, and refuted. They are listed so they
do not get re-proposed: a hypothesis that already has a counterexample is not worth another capture.

| Explanation | Refuted by |
|---|---|
| mains power versus battery | `tailscaled` started at 2026-09-14 17:18:40 while charging, on `XLSMART Public`, and the 17:46 outage still happened; the 18:14:20 start was also on mains and wedged around 18:53 |
| Wi-Fi power save | `iw dev wlan0 get power_save` reads `off` in the before and after snapshot of all five captures, on battery and on mains, and `iwlwifi.power_save=N`; TLP sets `WIFI_PWR_ON_AC` and `WIFI_PWR_ON_BAT` both to `off` |
| PCIe ASPM on battery (`PCIE_ASPM_ON_BAT=powersupersave`) | `wlan0` is `00:14.3`, a CNVi *Root Complex Integrated Endpoint*, so it has no PCIe link and reports no `LnkCtl`, `LnkSta`, or ASPM state at all |
| iOA being present | `ngnclient` started 2026-09-15 11:04:07 and ran continuously across both the 11:05 and 11:09 failures and the 12:19 success |
| `tailscaled` being inherently incompatible | it ran 87 minutes on `RCMK` on battery, and overnight across a suspend, with no outage |

A long healthy run on `RCMK` is not evidence about `XLSMART Public`. Compare captures only within
the same SSID.

The failures also separate into two shapes, and treating them as one produced contradictory
conclusions. Keep them apart:

| Shape | Signature | Instances |
|---|---|---|
| slow wedge | `tailscaled` healthy for tens of minutes, then a roam or a `tun0` transition breaks the exit path | 2026-09-14 17:46 (28 min in, roam) and ~18:53 (39 min in, iOA GUI restart) |
| fast failure | connectivity fails within seconds of starting `tailscaled` | 2026-09-15 11:05 (26 s) and 11:09 (13 s) |
| IP-learn kick loop | AP-initiated `reason: 108` exactly 2m01s after every reassociation that sent no DHCP, with both services stopped | 2026-09-17 18:21 through 19:08 |
| lease from another VLAN | a reassociation inside the carrier grace keeps an address and gateway from the previous segment, with no DHCP in the journal | 2026-09-18 resume at 12:24:10, reproduced at 12:34:41 |

The third and fourth shapes are explained, and `scripts/network-dhcp-refresh` addresses both. The
first two remain open; `reason: 108` appears in neither, and both show a completed DHCP transaction, so
neither is a stale-lease case either.

There is still no uncontaminated capture of the first two shapes: the 11:25 and 11:35 captures predate
the probe fix, and the 12:19 capture is the first clean one but records a success. It is the healthy
baseline to diff a future failure against.

## Testing and diagnostics

Run the network checks:

```bash
bash network/test-ioa-entrypoints.sh
bash network/test-ioa-user-timeout.sh
sudo -n bash network/test-nft-direct-routing.sh
bash network/test-smartdns-no-cache.sh
bash network/test-resolv-pin.sh
bash network/test-install-ioa-62.sh
sudo -n bash network/test-ioa-static-lan-overlap.sh
sudo -n bash network/test-reconfigure.sh
bash network/test-tinyproxy-connmark.sh
bash network/test-ioa-netns.sh
bash network/test-ioa-netns-wiring.sh
bash network/test-static-policy.sh
bash network/test-dhcp-refresh.sh
bash network/test-portal-login.sh
bash network/test-portal-notify.sh
bash network/test-debug-capture.sh
bash network/test-network-probe-tcp.sh
bash network/test-probe-source-isolation.sh
python3 network/test-updateroutes.py
```

`network/test-reconfigure.sh` runs destructive routing, firewall, roaming, cold-start, and
mutation checks inside an isolated network namespace. Its mutation checks ensure assertions
actually fail when reconciliation safeguards are removed. The static-policy checks use local
fixtures and command contracts.

Live inspection is read-only:

```bash
scripts/network-status
```

It reports interfaces, connected routes, repository priority bands, optional CN-set and IOA state,
whether the `ioa` namespace exists and `tun0` is up in it, Tailscale table `52`, and exit-node
health without repairing or mutating them.

## Deployment

`restore.sh` is the only repository deployment entry point. With `GUI=1`, it installs the iwd,
networkd, udev, and systemd configuration, removes obsolete installed repository files, validates
SmartDNS before replacement, and reloads configuration without taking ownership of tunnel recovery.
`restore.sh` also disables any stale `netctl@*.service` boot links without stopping the active
connection, so an old interface-specific profile cannot race iwd after the next reboot. It does
not copy ordinary Wi-Fi credentials: iwd profiles under `/var/lib/iwd` remain local secret state.
There is no supported return to the retired pre-iwd network stack.

For a focused network-only update, copy the changed repository files to their matching `/etc` paths,
remove obsolete installed files explicitly, and use `networkctl reload`. A changed `.network` causes
networkd to reconfigure matching links; it should retain or immediately reacquire the current lease, and
the new carrier-loss behavior applies to the next roam. Do not restart iwd, systemd-networkd,
Tailscale, SmartGateAgent, or SmartDNS merely to apply the Wi-Fi roaming policy. Installed pre-iwd
files under `/etc` are intentionally left for a separate inventoried cleanup so the wired 802.1X
credential path is not removed accidentally.
