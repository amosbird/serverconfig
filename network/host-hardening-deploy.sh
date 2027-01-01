#!/usr/bin/env bash
# Atomically deploy inbound host firewall (table inet host_input) and sshd
# hardening drop-in, validating prerequisites upfront, reloading an already
# active firewall service on repeat runs, and rolling back rejected configs.

set -euo pipefail

deploy_host_hardening() {
    local source_dir=${1:?missing network source directory}
    local nft_src="$source_dir/host-firewall.nft"
    local unit_src="$source_dir/systemd/host-firewall.service"
    local sshd_src="$source_dir/sshd/10-hardening.conf"

    local nft_bin=${NFT_BIN:-/usr/bin/nft}
    local systemctl_bin=${SYSTEMCTL_BIN:-/usr/bin/systemctl}
    local sshd_bin=${SSHD_BIN:-/usr/bin/sshd}
    local ssh_keygen_bin=${SSH_KEYGEN_BIN:-/usr/bin/ssh-keygen}
    local sshd_config=${SSHD_CONFIG:-}
    local sshd_hostkey_dir=${SSHD_HOSTKEY_DIR:-/etc/ssh}

    local nft_dest=${NFT_DEST:-/etc/nftables.d/host-firewall.nft}
    local unit_dest=${UNIT_DEST:-/etc/systemd/system/host-firewall.service}
    local sshd_dest=${SSHD_DEST:-/etc/ssh/sshd_config.d/10-hardening.conf}

    # Validate all sources and required firewall prerequisites before mutating
    # any destination file. OpenSSH server is optional: hosts without sshd still
    # receive the inbound firewall.
    local src
    for src in "$nft_src" "$unit_src" "$sshd_src"; do
        if [[ ! -r "$src" ]]; then
            printf 'host hardening deployment failed: missing source %s\n' "$src" >&2
            return 1
        fi
    done

    if [[ ! -x "$nft_bin" ]]; then
        printf 'host hardening deployment failed: %s not found (install nftables)\n' \
            "$nft_bin" >&2
        return 1
    fi
    if [[ ! -x "$systemctl_bin" ]]; then
        printf 'host hardening deployment failed: %s not found\n' "$systemctl_bin" >&2
        return 1
    fi

    if ! "$nft_bin" -c -f "$nft_src"; then
        printf 'host hardening deployment failed: nft syntax check rejected %s\n' \
            "$nft_src" >&2
        return 1
    fi

    local workdir
    workdir=$(mktemp -d)
    trap 'rm -rf "$workdir"' RETURN

    local had_nft=false had_unit=false had_sshd=false
    if [[ -e "$nft_dest" ]]; then
        cp -a "$nft_dest" "$workdir/host-firewall.nft.bak"
        had_nft=true
    fi
    if [[ -e "$unit_dest" ]]; then
        cp -a "$unit_dest" "$workdir/host-firewall.service.bak"
        had_unit=true
    fi
    if [[ -e "$sshd_dest" ]]; then
        cp -a "$sshd_dest" "$workdir/10-hardening.conf.bak"
        had_sshd=true
    fi

    rollback_firewall() {
        if $had_nft; then
            cp -a "$workdir/host-firewall.nft.bak" "$nft_dest"
        else
            rm -f "$nft_dest"
        fi
        if $had_unit; then
            cp -a "$workdir/host-firewall.service.bak" "$unit_dest"
        else
            "$systemctl_bin" disable host-firewall.service >/dev/null 2>&1 || true
            rm -f "$unit_dest"
        fi
        "$systemctl_bin" daemon-reload >/dev/null 2>&1 || true
    }

    rollback_sshd() {
        if $had_sshd; then
            cp -a "$workdir/10-hardening.conf.bak" "$sshd_dest"
        else
            rm -f "$sshd_dest"
        fi
    }

    # 1. Install and apply host-firewall.service (reload when already active so
    #    RemainAfterExit=yes units actually reapply modified rules).
    install -Dm644 "$nft_src" "$nft_dest"
    install -Dm644 "$unit_src" "$unit_dest"
    "$systemctl_bin" daemon-reload

    local fw_ok=false
    if "$systemctl_bin" is-active --quiet host-firewall.service; then
        if "$systemctl_bin" enable host-firewall.service &&
           "$systemctl_bin" reload host-firewall.service; then
            fw_ok=true
        fi
    else
        if "$systemctl_bin" enable host-firewall.service &&
           "$systemctl_bin" start host-firewall.service; then
            fw_ok=true
        fi
    fi

    if ! $fw_ok; then
        printf 'host hardening deployment failed: could not apply host-firewall.service; rolling back\n' >&2
        rollback_firewall
        return 1
    fi

    # 2. If OpenSSH server is installed, install the sshd drop-in, validate the
    #    merged config with `sshd -t`, and roll back immediately if rejected.
    #    On a fresh host where sshdgenkeys.service has never generated host keys
    #    yet, pass an ephemeral key in $workdir so `sshd -t` still validates the
    #    config without failing on missing /etc/ssh/ssh_host_*_key files.
    if [[ ! -x "$sshd_bin" ]]; then
        printf 'host hardening deployment: %s not installed; skipping sshd drop-in\n' \
            "$sshd_bin" >&2
        return 0
    fi

    local sshd_active=false
    if "$systemctl_bin" is-active --quiet sshd.service; then
        sshd_active=true
    fi

    local -a sshd_test_args=(-t)
    if [[ -n "$sshd_config" ]]; then
        sshd_test_args+=(-f "$sshd_config")
    fi

    local has_hostkeys=false
    if compgen -G "$sshd_hostkey_dir/ssh_host_*_key" >/dev/null 2>&1; then
        has_hostkeys=true
    fi
    if ! $sshd_active && ! $has_hostkeys; then
        if [[ ! -x "$ssh_keygen_bin" ]]; then
            printf 'host hardening deployment failed: %s not found to validate sshd without host keys\n' \
                "$ssh_keygen_bin" >&2
            return 1
        fi
        "$ssh_keygen_bin" -q -t ed25519 -N "" -f "$workdir/test_host_key"
        sshd_test_args+=(-h "$workdir/test_host_key")
    fi

    install -Dm644 "$sshd_src" "$sshd_dest"
    if ! "$sshd_bin" "${sshd_test_args[@]}"; then
        printf 'host hardening deployment failed: sshd -t rejected %s; rolling back\n' \
            "$sshd_dest" >&2
        rollback_sshd
        return 1
    fi

    if $sshd_active; then
        if ! "$systemctl_bin" reload sshd.service; then
            printf 'host hardening deployment failed: sshd reload failed; rolling back\n' >&2
            rollback_sshd
            return 1
        fi
    fi
}

if [[ "${BASH_SOURCE[0]}" == "$0" ]]; then
    if [[ $# -ne 1 ]]; then
        printf 'usage: %s <network-source-dir>\n' "$0" >&2
        exit 2
    fi
    deploy_host_hardening "$1"
fi
