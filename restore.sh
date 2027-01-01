#!/usr/bin/env bash

set -e
set -x

setup_vinput() {
    if ! command -v vinput >/dev/null || ! command -v jq >/dev/null; then
        echo "setup_vinput: skipping (requires vinput and jq)" >&2
        return 0
    fi

    local model=onnx-xasr-zh-en-960ms-punct-stream
    local models providers
    models=$(vinput -j model list)
    providers=$(vinput -j provider list)

    if jq -e --arg id "$model" \
        'any(.[]; .id == $id and .status == "active")' <<<"$models" >/dev/null &&
        jq -e 'any(.[]; .id == "sherpa-onnx" and .active)' \
            <<<"$providers" >/dev/null &&
        systemctl --user is-enabled --quiet vinput-daemon.service &&
        systemctl --user is-active --quiet vinput-daemon.service; then
        return 0
    fi

    [[ -f "$HOME/.config/vinput/config.json" ]] || vinput init
    if ! jq -e --arg id "$model" 'any(.[]; .id == $id)' <<<"$models" >/dev/null; then
        vinput model add "$model"
    fi
    if ! jq -e --arg id "$model" \
        'any(.[]; .id == $id and .status == "active")' <<<"$models" >/dev/null; then
        vinput model use "$model"
    fi
    if ! jq -e 'any(.[]; .id == "sherpa-onnx" and .active)' \
        <<<"$providers" >/dev/null; then
        vinput provider use sherpa-onnx
    fi
    if ! systemctl --user is-enabled --quiet vinput-daemon.service ||
        ! systemctl --user is-active --quiet vinput-daemon.service; then
        systemctl --user enable --now vinput-daemon.service
    fi
}

select_nvidia_rtd3_conf() {
    local dir=$1
    if pacman -Qq nvidia-open nvidia-open-dkms nvidia-open-lts >/dev/null 2>&1 ||
        modinfo -F license nvidia 2>/dev/null | grep -qi GPL; then
        printf '%s/modprobe.d/nvidia-rtd3-open.conf\n' "$dir"
    else
        printf '%s/modprobe.d/nvidia-rtd3.conf\n' "$dir"
    fi
}

ensure_rt_tables() {
    local rt=/etc/iproute2/rt_tables
    sudo mkdir -p /etc/iproute2
    if [[ ! -f "$rt" ]]; then
        printf '255\tlocal\n254\tmain\n253\tdefault\n0\tunspec\n' | sudo tee "$rt" >/dev/null
    fi
    local entry id name
    for entry in "19 wired_underlay" "230 ioa_src" "400 ioa" "500 underlay"; do
        id=${entry%% *}
        name=${entry#* }
        if ! awk -v n="$name" '$0 !~ /^[[:space:]]*#/ && $2 == n { found = 1 } END { exit !found }' "$rt"; then
            printf '%s %s\n' "$id" "$name" | sudo tee -a "$rt" >/dev/null
        fi
    done
}

cd $HOME

mkdir -p $HOME/.config

DIR="git/serverconfig"

mkdir -p $HOME/.lc
ln -sf "../$DIR/lc/config.json" $HOME/.lc/

configs=(
    .globalrc
    .clang_complete
    .editorconfig
    .gdbinit
    .gdbinit.d
    .cgdb
    .docker
    .direnvrc
    .clang-format
    .ctags
    .gitconfig
    .Xresources
    .xprofile
    .xinitrc
    .xserverrc
    .bashrc
    .perltidyrc
    .wgetrc
    .npmrc
    .prettierrc
    .bash_profile
    .chisels
    .gitignore_global
    .fakevimrc
    .terminfo
    .xsettingsd
    .proxychains
    .ideavimrc
    .lldbinit
    scripts
)

for config in "${configs[@]}"; do
    rm -rf "$HOME/$config"
    ln -sf "$DIR/$config" $HOME/
done

for dotconfig in "$DIR/.config/"*; do
    rm -rf "$HOME/.config/$(basename "$dotconfig")"
    ln -sf "../$dotconfig" $HOME/.config/
done

if [[ ! -f "$HOME/.config/fish/fish_variables" ]]; then
    printf '# VERSION: 3.0\nSETUVAR __fish_initialized:4300\n' > "$HOME/.config/fish/fish_variables"
fi

mkdir -p $HOME/.local/share/

for share in "$DIR/.local/share/"*; do
    rm -rf "$HOME/.local/share/$(basename "$share")"
    ln -sf "../../$share" $HOME/.local/share/
done

rm -rf $HOME/.tmux
rm -rf $HOME/.tmux.conf
ln -sf "$DIR/.tmux" $HOME/
ln -sf "$DIR/.tmux/.tmux.conf" $HOME/

ln -sf "$DIR/.abemacs" $HOME/

# Retire the old Gentoo Prefix Emacs checkout without touching a real directory.
if [[ -L "$HOME/.emacs.d" && ! -e "$HOME/.emacs.d" ]]; then
    rm "$HOME/.emacs.d"
fi

mkdir -p -m 700 $HOME/.ssh
cp "$DIR"/id_rsa.pub $HOME/.ssh/

if [[ $# == 0 ]]; then
    if [ ! -d $HOME/.password-store/.git ]; then
        rm -rf $HOME/.password-store
        git clone git@github.com:amosbird/pass-store $HOME/.password-store
    fi
    (cd $HOME/.password-store && git pull)

    gpg --keyserver keyserver.ubuntu.com --recv-keys 80D430DCBECFEDB4
    echo -e "5\ny\n" | gpg --command-fd 0 --expert --edit-key 80D430DCBECFEDB4 trust
    gpg --keyserver keyserver.ubuntu.com --recv-keys C3BFA922206F41DA
    echo -e "5\ny\n" | gpg --command-fd 0 --expert --edit-key C3BFA922206F41DA trust
fi

"$HOME/scripts/mise-sync"

"$HOME/scripts/update-mambatools"

if [[ -n $GUI ]]; then
    setup_vinput

    "$HOME/scripts/package-external-links"
    sudo rm -f /etc/opt/chrome/policies/managed/extensions.json \
        /etc/chromium/policies/managed/extensions.json
    sudo install -Dm644 "$DIR/chromium/external-links/package/external-extension.json" \
        /opt/google/chrome/extensions/ahonjbfnmpjgjgaabbppofphidfomgcj.json
    install -Dm755 "$DIR/rofi-chrome/host/main.py" \
        "$HOME/.local/share/rofi-chrome/host/main.py"
    install -Dm755 "$DIR/rofi-chrome/host/host.lua" \
        "$HOME/.local/share/rofi-chrome/host/host.lua"
    rm -f "$HOME/.local/share/rofi-chrome/host/rofi-chrome-host"
    install -Dm644 "$DIR/rofi-chrome/io.github.amosbird.rofi.chrome.json" \
        "$HOME/.config/google-chrome-main/NativeMessagingHosts/io.github.amosbird.rofi.chrome.json"
    install -Dm644 "$DIR/portal-app-chooser/amos.portal" \
        "$HOME/.local/share/xdg-desktop-portal/portals/amos.portal"
    install -Dm644 \
        "$DIR/portal-app-chooser/org.freedesktop.impl.portal.desktop.amos.service" \
        "$HOME/.local/share/dbus-1/services/org.freedesktop.impl.portal.desktop.amos.service"
    install -Dm644 \
        "$DIR/portal-app-chooser/org.freedesktop.FileManager1.service" \
        "$HOME/.local/share/dbus-1/services/org.freedesktop.FileManager1.service"
    systemctl --user restart xdg-desktop-portal.service
    update-desktop-database "$HOME/.local/share/applications"
    make -C "$DIR/tools/fcitx5-popup-pos" install
    sudo cp "$DIR"/xkb/symbols/{us,pc,inet} /usr/share/X11/xkb/symbols/
    sudo install -Dm644 "$DIR"/xorg/10-nvidia-prime.conf \
        /etc/X11/xorg.conf.d/10-nvidia-prime.conf
    sudo rm -f /etc/X11/xorg.conf.d/10-nvidia-prime.conf.bak
    sudo install -Dm644 "$DIR"/xorg/30-touchpad.conf \
        /etc/X11/xorg.conf.d/30-touchpad.conf
    sudo install -Dm644 "$DIR"/modprobe.d/psmouse.conf /etc/modprobe.d/psmouse.conf
    sudo install -Dm644 "$(select_nvidia_rtd3_conf "$DIR")" /etc/modprobe.d/nvidia-rtd3.conf
    sudo rm -f /etc/modprobe.d/nvidia-gsp.conf
    sudo install -Dm644 "$DIR"/udev/rules.d/51-android.rules \
        /etc/udev/rules.d/51-android.rules
    sudo install -Dm644 "$DIR"/udev/rules.d/51-bluetooth-pm.rules \
        /etc/udev/rules.d/51-bluetooth-pm.rules
    sudo install -Dm644 "$DIR"/udev/rules.d/80-nvidia-pm.rules \
        /etc/udev/rules.d/80-nvidia-pm.rules
    sudo install -Dm644 "$DIR"/udev/hwdb.d/90-custom-keyboard.hwdb \
        /etc/udev/hwdb.d/90-custom-keyboard.hwdb
    sudo install -Dm644 "$DIR"/libinput/local-overrides.quirks \
        /etc/libinput/local-overrides.quirks
    sudo systemd-hwdb update
    sudo install -Dm644 "$DIR"/tlp/tlp.conf /etc/tlp.conf
    sudo tlp start >/dev/null
    if [[ -n ${DISPLAY:-} ]]; then
        setxkbmap us
    fi
    if [[ -f /etc/conf.d/wireless-regdom ]] &&
        grep -q '^#WIRELESS_REGDOM="CN"' /etc/conf.d/wireless-regdom; then
        sudo sed -i 's/^#WIRELESS_REGDOM="CN"/WIRELESS_REGDOM="CN"/' /etc/conf.d/wireless-regdom
    fi
    sudo mkdir -p /etc/pacman.d/hooks
    sudo cp "$DIR"/xkb-restore.hook /etc/pacman.d/hooks/xkb-restore.hook
    sudo cp "$DIR"/dkms-sigint-fix.hook /etc/pacman.d/hooks/dkms-sigint-fix.hook
    sudo cp "$DIR"/wechat-next-unread.hook /etc/pacman.d/hooks/wechat-next-unread.hook
    sudo cp "$DIR"/wecom-next-unread.hook /etc/pacman.d/hooks/wecom-next-unread.hook
    # Keep the journal and the package cache from filling the disk. paccache.timer (pacman-contrib)
    # runs weekly and keeps the last three versions of each package.
    sudo install -Dm644 "$DIR"/systemd/journald.conf.d/size.conf \
        /etc/systemd/journald.conf.d/size.conf
    sudo systemctl restart systemd-journald
    paru -S --needed --noconfirm pacman-contrib
    sudo systemctl enable --now paccache.timer

    # Network stack: iwd + systemd-networkd (see network/README.md).
    # Install config now and enable link owners for the next boot without dropping this connection.
    ensure_rt_tables
    sudo mkdir -p /etc/iwd /etc/systemd/network /etc/systemd/networkd.conf.d \
        /etc/systemd/system/wpa_supplicant@.service.d
    sudo cp "$DIR"/network/iwd/main.conf /etc/iwd/main.conf
    # iwd must keep its packaged ExecStart. An earlier attempt added --developer plus an
    # ExecStartPost that re-enabled autoconnect; the ExecStartPost exited non-zero, systemd tore
    # iwd down, and the restart loop ended in start-limit-hit with no wireless at all.
    sudo rm -f /etc/systemd/system/iwd.service.d/xlsmart-directed-recovery.conf
    sudo rm -f /etc/dbus-1/system.d/iwd-station-debug-root.conf
    # Splitting the wired profile by adapter address was the wrong axis: it identifies the dongle,
    # not the network. 20-wired.network takes every Ethernet link again, and network-reconfigure
    # decides the default route by probing the offered gateway.
    sudo rm -f /etc/systemd/network/20-tencent-wired.network /etc/systemd/network/21-wired.network
    # The registered wired MAC is this adapter's NAC identity, which its EAP-TLS authorization
    # depends on, and is unrelated to deciding which network a link is on. Deleting it on 2026-09-20
    # was wrong: it had stopped applying because it matched a USB port the adapter moved off, and it
    # matches the permanent address now. udev applies .link files on the next device event, so this
    # deploys the policy without disturbing the current link.
    sudo cp "$DIR"/network/systemd-network/*.link /etc/systemd/network/
    sudo cp "$DIR"/network/systemd-network/*.network /etc/systemd/network/
    if sudo systemctl is-active --quiet systemd-networkd.service; then
        sudo networkctl reload
    fi
    sudo cp "$DIR"/network/systemd-networkd.conf.d/foreign-routing.conf \
        /etc/systemd/networkd.conf.d/foreign-routing.conf
    sudo cp "$DIR"/network/systemd/wpa_supplicant@.service.d/override.conf \
        /etc/systemd/system/wpa_supplicant@.service.d/override.conf
    sudo cp "$DIR"/network/systemd/network-{reconfigure.path,reconfigure.service} \
        /etc/systemd/system/
    # IgnoreCarrierLoss=3s keeps the lease across a short carrier gap, which also means networkd
    # sends no DHCP after a fast reassociation. A Cisco WLC then never relearns the address and
    # deauthenticates with reason 108 one IP-learn timeout later, so the lease is reasserted once per
    # association instead. See network/README.md.
    sudo cp "$DIR"/network/systemd/network-dhcp-refresh.{path,service} /etc/systemd/system/
    # Its state is uptime-based, so it moved to /run; a leftover stamp from an older boot here would
    # keep the reassociation cooldown permanently closed.
    sudo rm -rf /var/lib/network-dhcp-refresh
    # Retired: its premise was that tailscaled never rebinds after a roam, which the 2026-09-14
    # journal contradicts. See network/README.md for the evidence.
    for unit in path service timer; do
        sudo systemctl disable --now "network-exit-watchdog.$unit" 2>/dev/null || true
        sudo rm -f "/etc/systemd/system/network-exit-watchdog.$unit"
    done
    sudo rm -rf /var/lib/network-exit-watchdog
    sudo rm -f /etc/systemd/system/tailscaled.service.d/transport.conf
    sudo systemctl disable --now network-debug-pcap.service 2>/dev/null || true
    sudo rm -f /etc/systemd/system/network-debug-pcap.service
    sudo rm -rf /var/log/network-debug/ring
    # The vendor entry points are the versioned ELFs themselves, under the names iOA.bin launches
    # them by. A symlink keeps both lookups of SmartGateAgent working: `killall SmartGateAgent`
    # matches comm, the basename executed, and the GUI matches argv[0], the full launch path.
    # The vendor files are installed by hand from the vendor package, not by this script.
    if [[ -d /usr/lib/iOA/bin ]]; then
        sudo ln -sfn iOA.bin /usr/lib/iOA/bin/iOA
        sudo ln -sfn SmartGateAgent.bin /usr/lib/iOA/bin/SmartGateAgent
        sudo rm -rf /usr/lib/iOA/bin/.real /run/smartgateagent-wrapper.lock
    fi
    sudo cp "$DIR"/network/udev/90-wired-8021x.rules /etc/udev/rules.d/

    sudo rm -f /var/lib/network-reconfigure/derp-ips \
        /var/lib/network-reconfigure/ioa-endpoints

    sudo systemctl daemon-reload
    # Bound SmartDNS's persistent upstream DoT TCP sockets with TCP_USER_TIMEOUT=2.5s before
    # smartdns-deploy.sh restarts smartdns.service, so the restart immediately attaches the
    # freshly pinned BPF program (skipping loopback).
    paru -S --needed --noconfirm bpf libbpf clang
    clang -O2 -target bpf -Wall -Werror -c "$DIR/network/smartdns-sockops.bpf.c" \
        -o /tmp/smartdns-sockops.bpf.o
    sudo install -Dm644 /tmp/smartdns-sockops.bpf.o \
        /usr/local/lib/smartdns/smartdns-sockops.bpf.o
    rm -f /tmp/smartdns-sockops.bpf.o
    sudo install -Dm644 "$DIR/network/systemd/smartdns-sockops.service" \
        /etc/systemd/system/smartdns-sockops.service
    sudo install -Dm644 "$DIR/systemd/smartdns.service.d/user-timeout.conf" \
        /etc/systemd/system/smartdns.service.d/user-timeout.conf
    sudo systemctl daemon-reload
    sudo systemctl enable smartdns-sockops.service
    # restart, not start: a rebuilt object must replace the pinned one before smartdns restarts.
    sudo systemctl restart smartdns-sockops.service
    # SmartDNS includes must exist before validating and atomically installing the base config.
    sudo mkdir -p /etc/smartdns
    for china_conf in \
        accelerated-domains.china.smartdns.conf \
        apple.china.smartdns.conf \
        bogus-nxdomain.china.smartdns.conf; do
        [[ -e "/etc/smartdns/$china_conf" ]] ||
            echo '# Run scripts/updatesmartdns to populate' |
                sudo tee "/etc/smartdns/$china_conf" >/dev/null
    done
    [[ -e /etc/smartdns/office.conf ]] ||
        echo '# Not on the office LAN' | sudo tee /etc/smartdns/office.conf >/dev/null
    [[ -e /etc/smartdns/ioa-resolvers.conf ]] ||
        echo '# No intranet resolvers learned yet' |
            sudo tee /etc/smartdns/ioa-resolvers.conf >/dev/null
    [[ -e /etc/smartdns/dhcp-dns.conf ]] ||
        sudo cp "$DIR"/network/smartdns/dhcp-dns.conf /etc/smartdns/dhcp-dns.conf
    sudo "$DIR"/network/smartdns-deploy.sh "$DIR"/network/smartdns/smartdns.conf
    # Every host query goes to SmartDNS, and SmartGateAgent tries to replace resolv.conf with its own
    # tunnel resolver. Pinning the file immutable is what keeps it from succeeding.
    sudo "$DIR"/network/resolv-pin

    sudo mkdir -p /etc/systemd/system/getty@tty1.service.d
    sudo cp "$DIR"/systemd/getty-autologin.conf \
        /etc/systemd/system/getty@tty1.service.d/autologin.conf
    sudo systemctl enable getty@tty1.service

    systemctl --user enable --now gcr-ssh-agent.socket

    # Retired: unified Intel primary + NVIDIA Reverse PRIME + RTD3 (xorg/10-nvidia-prime.conf,
    # modprobe.d/nvidia-rtd3.conf, udev/rules.d/80-nvidia-pm.rules) replaces dual boot switching
    # and the battery driver-unloading timer. nvidia-persistenced pins the GPU in D0 and blocks
    # RTD3 D3cold, so keep it disabled.
    sudo systemctl disable --now gpu-switch.service gpu-power.timer gpu-power.service \
        nvidia-persistenced.service 2>/dev/null || true
    sudo rm -f /etc/systemd/system/gpu-switch.service \
        /etc/systemd/system/gpu-power.service \
        /etc/systemd/system/gpu-power.timer \
        /etc/udev/rules.d/99-gpu-power.rules
    sudo cp "$DIR"/systemd/power-log.service /etc/systemd/system/
    sudo udevadm control --reload-rules
    sudo systemctl daemon-reload
    sudo systemctl enable --now power-log.service
    paru -S --needed --noconfirm bzmenu-bin pavucontrol luajit
    sudo systemctl disable --now libinput-gestures.service 2>/dev/null || true
    sudo install -Dm644 "$DIR/systemd/touchegg.service.d/override.conf" \
        /etc/systemd/system/touchegg.service.d/override.conf
    sudo systemctl daemon-reload
    sudo systemctl enable --now touchegg.service
    install -Dm644 "$DIR/systemd/audio-mute-led.service" \
        "$HOME/.config/systemd/user/audio-mute-led.service"
    install -Dm644 "$DIR/systemd/display-watcher.service" \
        "$HOME/.config/systemd/user/display-watcher.service"
    install -Dm644 "$DIR/systemd/qs-tray.service" \
        "$HOME/.config/systemd/user/qs-tray.service"
    if command -v make >/dev/null 2>&1 && command -v pkg-config >/dev/null 2>&1; then
        make -C "$DIR/alttab" install clean || true
    fi
    install -Dm644 "$DIR/systemd/win11-alttab.service" \
        "$HOME/.config/systemd/user/win11-alttab.service"
    install -Dm644 "$DIR/systemd/copyq.service" \
        "$HOME/.config/systemd/user/copyq.service"
    install -Dm644 "$DIR/systemd/flameshot.service" \
        "$HOME/.config/systemd/user/flameshot.service"
    # The ngnclient daemon bounces a dead session via
    # `systemctl --user restart ioagui.service`; the unit must exist.
    install -Dm644 "$DIR/systemd/ioagui.service" \
        "$HOME/.config/systemd/user/ioagui.service"
    # A GUI whose session channel to the local agent is gone stays that way, so ioa-health watches
    # for it. The daemon brings the GUI back itself whenever it restarts; that half is a drop-in on
    # the system unit, while the watchdog is a unit of this session.
    sudo install -Dm644 "$DIR/systemd/ngnclient.service.d/gui-bounce.conf" \
        /etc/systemd/system/ngnclient.service.d/gui-bounce.conf
    # A connection killed by a suspend or a network change otherwise keeps iOA's TGT renewal stuck
    # for 10-15 minutes while the GUI shows logged in. The sock_ops program bounds iOA.bin's WAN
    # connections with TCP_USER_TIMEOUT=20s and short keepalive (10s/3s*3), skipping loopback and
    # SmartGateAgent; the loader pins it and the drop-in attaches it. It only applies to connections
    # opened after ngnclient next starts; never restart it to get there, because a restart forces a
    # TGT re-validation that can log the session out.
    clang -O2 -target bpf -Wall -Werror -c "$DIR/network/ioa-sockops.bpf.c" \
        -o /tmp/ioa-sockops.bpf.o
    sudo install -Dm644 /tmp/ioa-sockops.bpf.o /usr/local/lib/ioa/ioa-sockops.bpf.o
    rm -f /tmp/ioa-sockops.bpf.o
    sudo install -Dm644 "$DIR/network/systemd/ioa-sockops.service" \
        /etc/systemd/system/ioa-sockops.service
    sudo install -Dm644 "$DIR/systemd/ngnclient.service.d/user-timeout.conf" \
        /etc/systemd/system/ngnclient.service.d/user-timeout.conf
    sudo systemctl daemon-reload
    sudo systemctl enable ioa-sockops.service
    # restart, not start: a rebuilt object must replace the pinned one.
    sudo systemctl restart ioa-sockops.service
    # iOA runs in its own network namespace (network/ioa-netns.md). The namespace and the loopback
    # port sockets are enabled here but never started: moving a running daemon into the namespace
    # takes an ngnclient restart, which forces a QR re-login, so that is a deliberate cutover.
    sudo install -Dm755 "$DIR/network/ioa-netns" /usr/local/lib/ioa/ioa-netns
    sudo install -Dm644 "$DIR/network/systemd/ioa-netns.service" \
        /etc/systemd/system/ioa-netns.service
    sudo install -Dm644 "$DIR/network/systemd/ioa-port@.socket" /etc/systemd/system/ioa-port@.socket
    sudo install -Dm644 "$DIR/network/systemd/ioa-port@.service" /etc/systemd/system/ioa-port@.service
    sudo install -Dm644 "$DIR/systemd/ngnclient.service.d/netns.conf" \
        /etc/systemd/system/ngnclient.service.d/netns.conf
    sudo systemctl daemon-reload
    sudo systemctl enable ioa-netns.service
    sudo systemctl enable ioa-port@{12639,12649,12679,12759,12769,12101,56100,56101}.socket
    # Close idle external iOA.bin ticket-pool sockets (>=300s without app data) before the server
    # LB's 3600s lifetime cliff triggers unretried ApplyST FIN -> fake ticket 103000 (HTTP 401).
    # Stateless, touches only iOA non-loopback idle sockets, and never restarts ngnclient.
    sudo install -Dm755 "$DIR/network/ioa-reap-idle" /usr/local/lib/ioa/ioa-reap-idle
    sudo install -Dm644 "$DIR/network/systemd/ioa-reap-idle.service" \
        /etc/systemd/system/ioa-reap-idle.service
    sudo install -Dm644 "$DIR/network/systemd/ioa-reap-idle.timer" \
        /etc/systemd/system/ioa-reap-idle.timer
    sudo systemctl daemon-reload
    sudo systemctl enable --now ioa-reap-idle.timer
    install -Dm644 "$DIR/systemd/ioa-health.service" \
        "$HOME/.config/systemd/user/ioa-health.service"
    install -Dm644 "$DIR/systemd/ioa-health.timer" \
        "$HOME/.config/systemd/user/ioa-health.timer"
    # Seed the FreeClip session intent on first install so a fresh machine
    # brings the headset up in HFP out of the box (StateMetadata state file,
    # owned and rewritten by WirePlumber afterwards).
    mkdir -p "$HOME/.local/state/wireplumber"
    [[ -e "$HOME/.local/state/wireplumber/freeclip-session" ]] ||
        printf '[freeclip-session]\ndesired-mode=hfp\n' \
            > "$HOME/.local/state/wireplumber/freeclip-session"
    rm -f "$HOME/.config/systemd/user/bluetooth-audio-default.service" \
        "$HOME/.config/systemd/user/bluetooth-sco-watchdog.service" \
        "$HOME/.config/systemd/user/tray.service" \
        "$HOME/.config/systemd/user/bluetooth-indicator.service" \
        "$HOME/.config/systemd/user/network-indicator.service" \
        "$HOME/.config/systemd/user/gpu-indicator.service" \
        "$HOME/.config/systemd/user/battery-indicator.service" \
        "$HOME/.config/systemd/user/fcitx5-indicator.service" \
        "$HOME/.config/systemd/user/clock-indicator.service" \
        "$HOME/.stalonetrayrc"
    systemctl --user daemon-reload
    systemctl --user enable --now ioa-health.timer
    systemctl --user enable --now audio-mute-led.service
    systemctl --user enable --now \
        pipewire.service pipewire-pulse.service wireplumber.service
    wpctl settings -d bluetooth.autoswitch-to-headset-profile
    wpctl settings -d bluetooth.use-persistent-storage
    wpctl settings -d bluetooth.profile-preference
    wpctl settings -d device.restore-profile
    wpctl settings -d linking.follow-default-target
    wpctl settings -d node.stream.restore-target
    wpctl settings -d node.restore-default-targets
    systemctl --user restart wireplumber.service
    sudo systemctl enable --now bluetooth.service
    paru -S --needed --noconfirm nftables
    sudo systemctl enable systemd-networkd.service iwd.service
    sudo systemctl enable network-reconfigure.path network-dhcp-refresh.path
    sudo "$DIR"/network/host-hardening-deploy.sh "$DIR"/network
    # Optional local private overlay (not tracked in this repo)
    if [ -x "$HOME/git/remote-access-bridge/install.sh" ]; then
        "$HOME/git/remote-access-bridge/install.sh"
    fi
fi

echo 'Restored!'
