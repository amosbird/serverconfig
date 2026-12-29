# rmi-smbus-fix

Out-of-tree DKMS override for `rmi_smbus.ko` targeting the ThinkPad X1 Extreme Gen 3 /
P1 Gen 3 Synaptics RMI4/SMBus touchpad (`LEN040f`, `TM3625-010`).

## Why this exists

Stock Linux `rmi_smbus` + `psmouse` currently miss two fixes needed by `LEN040f` in
InterTouch (RMI4/SMBus) mode:

1. **Missing F01 `doze_interval = 6`**: Lenovo's Windows driver (`SynPD.inf`,
   `AdjustFWDozeInterval`) programs `doze_interval = 6` on `LEN040F`. Without it, the
   sensor immediately enters doze on finger lift, dropping short taps and mangling the
   first frame of two-finger touches.
2. **Insufficient settle time before RMI4 reconfiguration**: On S3 resume (after
   `psmouse_smbus_reconnect()` sends PS/2 `0xF5`) and on probe/rebind (after PS/2
   reset), writing RMI4 configuration registers within `<100 ms` leaves the firmware
   with stale first-frame touch delays/jumps or degraded 80 Hz merged frames. Waiting
   `300 ms` after enabling SMBus mode fixes both.

Overriding only `rmi_smbus.ko` (a single C file using only public `<linux/rmi.h>` APIs)
applies both fixes without forking the 26-file `psmouse` module.

## Install & live hot-swap

```bash
tools/rmi-smbus-fix/install
```

This installs the DKMS module into `/usr/lib/modules/<kver>/updates/dkms/rmi_smbus.ko.*`
for every kernel with headers (Arch's DKMS pacman hook rebuilds it automatically on
kernel upgrades) and hot-swaps `rmi_smbus` live without rebooting.

## Verify

```bash
dkms status
modinfo -n rmi_smbus
head /sys/module/rmi_smbus/parameters/{doze_interval,settle_delay_ms}
dmesg | grep -E 'rmi4_smbus|TM3625|TrackPoint' | tail -n 10
```

## Uninstall

```bash
tools/rmi-smbus-fix/uninstall
```

## Sunset

Retire this package once mainline Linux carries both the `rmi_smbus` post-reset settle
delay and the `synaptics.c` `LEN040F` `doze_interval = 6` quirk.
