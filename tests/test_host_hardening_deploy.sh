#!/usr/bin/env bash
# Offline regression tests for network/host-hardening-deploy.sh and restore.sh wiring.

set -euo pipefail

REPO="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
DEPLOY="$REPO/network/host-hardening-deploy.sh"
RESTORE="$REPO/restore.sh"

mkdir -p "$REPO/.tmp"
TMPDIR_BASE="$(mktemp -d "$REPO/.tmp/test-host-hardening.XXXXXX")"
trap 'rm -rf "$TMPDIR_BASE"' EXIT

fail() {
    printf 'FAIL: %s\n' "$1" >&2
    exit 1
}

assert_eq() {
    local got=$1 want=$2 msg=$3
    [[ "$got" == "$want" ]] || fail "$msg (got=$got want=$want)"
}

assert_file_contains() {
    local file=$1 needle=$2 msg=$3
    grep -Fq -- "$needle" "$file" || fail "$msg (missing '$needle' in $file)"
}

assert_file_not_contains() {
    local file=$1 needle=$2 msg=$3
    if grep -Fq -- "$needle" "$file"; then
        fail "$msg (unexpected '$needle' in $file)"
    fi
}

make_sandbox() {
    local name=$1
    local sb="$TMPDIR_BASE/$name"
    mkdir -p "$sb/bin" "$sb/etc/nftables.d" "$sb/etc/systemd/system" "$sb/etc/ssh/sshd_config.d"
    : >"$sb/calls.log"

    cat >"$sb/bin/nft" <<'EOF'
#!/usr/bin/env bash
printf 'nft %s\n' "$*" >>"$CALLS_LOG"
[[ "${NFT_CHECK_FAIL:-0}" == 0 ]]
EOF

    cat >"$sb/bin/systemctl" <<'EOF'
#!/usr/bin/env bash
printf 'systemctl %s\n' "$*" >>"$CALLS_LOG"
case "$*" in
    "is-active --quiet host-firewall.service")
        [[ "${FW_ACTIVE:-0}" == 1 ]]
        exit $?
        ;;
    "is-active --quiet sshd.service")
        [[ "${SSHD_ACTIVE:-1}" == 1 ]]
        exit $?
        ;;
    "start host-firewall.service"|"reload host-firewall.service")
        [[ "${FW_APPLY_FAIL:-0}" == 0 ]]
        exit $?
        ;;
    "reload sshd.service")
        [[ "${SSHD_RELOAD_FAIL:-0}" == 0 ]]
        exit $?
        ;;
esac
exit 0
EOF

    cat >"$sb/bin/sshd" <<'EOF'
#!/usr/bin/env bash
printf 'sshd %s\n' "$*" >>"$CALLS_LOG"
[[ "${SSHD_TEST_FAIL:-0}" == 0 ]]
EOF

    cat >"$sb/bin/ssh-keygen" <<'EOF'
#!/usr/bin/env bash
printf 'ssh-keygen %s\n' "$*" >>"$CALLS_LOG"
out=''
while [[ $# -gt 0 ]]; do
    if [[ $1 == -f ]]; then
        out=$2
        shift 2
    else
        shift
    fi
done
[[ -n "$out" ]] && : >"$out"
exit 0
EOF

    mkdir -p "$sb/etc/ssh"
    : >"$sb/etc/ssh/ssh_host_ed25519_key"

    chmod +x "$sb/bin/nft" "$sb/bin/systemctl" "$sb/bin/sshd" "$sb/bin/ssh-keygen"
    printf '%s\n' "$sb"
}

run_deploy() {
    local sb=$1
    shift
    CALLS_LOG="$sb/calls.log" \
    NFT_BIN="$sb/bin/nft" \
    SYSTEMCTL_BIN="$sb/bin/systemctl" \
    SSHD_BIN="$sb/bin/sshd" \
    SSH_KEYGEN_BIN="$sb/bin/ssh-keygen" \
    SSHD_HOSTKEY_DIR="$sb/etc/ssh" \
    NFT_DEST="$sb/etc/nftables.d/host-firewall.nft" \
    UNIT_DEST="$sb/etc/systemd/system/host-firewall.service" \
    SSHD_DEST="$sb/etc/ssh/sshd_config.d/10-hardening.conf" \
    "$@" \
    bash "$DEPLOY" "$REPO/network"
}

# 1. Missing nft prerequisite fails upfront without mutating any config.
sb=$(make_sandbox missing-nft)
rm -f "$sb/bin/nft"
if run_deploy "$sb" 2>/dev/null; then
    fail "expected failure when nft binary is missing"
fi
[[ ! -e "$sb/etc/nftables.d/host-firewall.nft" ]] || fail "nft rules written despite missing nft"
[[ ! -e "$sb/etc/systemd/system/host-firewall.service" ]] || fail "unit written despite missing nft"
[[ ! -e "$sb/etc/ssh/sshd_config.d/10-hardening.conf" ]] || fail "sshd drop-in written despite missing nft"

# 2. Invalid nft syntax fails upfront without mutating any config.
sb=$(make_sandbox invalid-nft)
if run_deploy "$sb" env NFT_CHECK_FAIL=1 2>/dev/null; then
    fail "expected failure when nft -c -f fails"
fi
[[ ! -e "$sb/etc/nftables.d/host-firewall.nft" ]] || fail "nft rules written despite syntax failure"
[[ ! -e "$sb/etc/ssh/sshd_config.d/10-hardening.conf" ]] || fail "sshd drop-in written despite nft failure"

# 3. Fresh install (inactive firewall) enables and starts host-firewall.service, validates & reloads sshd.
sb=$(make_sandbox fresh-install)
run_deploy "$sb" env FW_ACTIVE=0 SSHD_ACTIVE=1
assert_file_contains "$sb/calls.log" "nft -c -f $REPO/network/host-firewall.nft" "nft check missing"
assert_file_contains "$sb/calls.log" "systemctl daemon-reload" "daemon-reload missing"
assert_file_contains "$sb/calls.log" "systemctl enable host-firewall.service" "firewall enable missing"
assert_file_contains "$sb/calls.log" "systemctl start host-firewall.service" "fresh install must start firewall"
assert_file_not_contains "$sb/calls.log" "systemctl reload host-firewall.service" "fresh install must not reload inactive firewall"
assert_file_contains "$sb/calls.log" "sshd -t" "sshd -t missing"
assert_file_contains "$sb/calls.log" "systemctl reload sshd.service" "active sshd must be reloaded"
cmp -s "$REPO/network/host-firewall.nft" "$sb/etc/nftables.d/host-firewall.nft" || fail "firewall nft mismatch"
cmp -s "$REPO/network/sshd/10-hardening.conf" "$sb/etc/ssh/sshd_config.d/10-hardening.conf" || fail "sshd drop-in mismatch"

# 4. Repeat restore on already-active host-firewall.service MUST reload (not start) to apply rule edits.
sb=$(make_sandbox repeat-active)
printf '# old rules\n' >"$sb/etc/nftables.d/host-firewall.nft"
run_deploy "$sb" env FW_ACTIVE=1 SSHD_ACTIVE=1
assert_file_contains "$sb/calls.log" "systemctl reload host-firewall.service" "repeat restore must reload active firewall"
assert_file_not_contains "$sb/calls.log" "systemctl start host-firewall.service" "repeat restore must not rely on start for active RemainAfterExit unit"
cmp -s "$REPO/network/host-firewall.nft" "$sb/etc/nftables.d/host-firewall.nft" || fail "updated nft rules not installed"

# 5. Rejected sshd -t on fresh install removes newly written drop-in and fails non-zero.
sb=$(make_sandbox sshd-reject-fresh)
if run_deploy "$sb" env FW_ACTIVE=0 SSHD_ACTIVE=1 SSHD_TEST_FAIL=1 2>/dev/null; then
    fail "expected non-zero exit when sshd -t fails on fresh install"
fi
[[ ! -e "$sb/etc/ssh/sshd_config.d/10-hardening.conf" ]] || fail "rejected sshd drop-in left behind on fresh install"
assert_file_not_contains "$sb/calls.log" "systemctl reload sshd.service" "sshd must not reload after sshd -t failure"

# 6. Rejected sshd -t on upgrade restores exact prior drop-in contents and fails non-zero.
sb=$(make_sandbox sshd-reject-upgrade)
printf 'PermitRootLogin prohibit-password\n' >"$sb/etc/ssh/sshd_config.d/10-hardening.conf"
chmod 640 "$sb/etc/ssh/sshd_config.d/10-hardening.conf"
if run_deploy "$sb" env FW_ACTIVE=1 SSHD_ACTIVE=1 SSHD_TEST_FAIL=1 2>/dev/null; then
    fail "expected non-zero exit when sshd -t fails on upgrade"
fi
assert_eq "$(cat "$sb/etc/ssh/sshd_config.d/10-hardening.conf")" "PermitRootLogin prohibit-password" "prior sshd drop-in content not restored"
assert_eq "$(stat -c '%a' "$sb/etc/ssh/sshd_config.d/10-hardening.conf")" "640" "prior sshd drop-in mode not restored"
assert_file_not_contains "$sb/calls.log" "systemctl reload sshd.service" "sshd must not reload after sshd -t failure"

# 7. Firewall apply failure rolls back nft rules and unit file.
sb=$(make_sandbox fw-apply-fail)
printf '# previous nft\n' >"$sb/etc/nftables.d/host-firewall.nft"
if run_deploy "$sb" env FW_ACTIVE=1 FW_APPLY_FAIL=1 2>/dev/null; then
    fail "expected non-zero exit when firewall reload fails"
fi
assert_eq "$(cat "$sb/etc/nftables.d/host-firewall.nft")" "# previous nft" "previous nft rules not restored after reload failure"
[[ ! -e "$sb/etc/systemd/system/host-firewall.service" ]] || fail "new unit not removed after reload failure"
[[ ! -e "$sb/etc/ssh/sshd_config.d/10-hardening.conf" ]] || fail "sshd drop-in installed despite firewall failure"

# 8. Host without OpenSSH server (/usr/bin/sshd absent): deploys firewall cleanly and skips sshd drop-in.
sb=$(make_sandbox no-sshd)
rm -f "$sb/bin/sshd"
run_deploy "$sb" env FW_ACTIVE=0
assert_file_contains "$sb/calls.log" "systemctl start host-firewall.service" "firewall must still start without sshd"
[[ ! -e "$sb/etc/ssh/sshd_config.d/10-hardening.conf" ]] || fail "sshd drop-in written when sshd is not installed"

# 9. Fresh Arch host where sshd has never started (no /etc/ssh/ssh_host_*_key):
#    validates using real /usr/bin/sshd + ephemeral key via -h, installs drop-in, does not reload inactive sshd.
if [[ -x /usr/bin/sshd && -x /usr/bin/ssh-keygen ]]; then
    sb=$(make_sandbox real-sshd-no-hostkeys)
    rm -f "$sb/etc/ssh/ssh_host_"*_key
    cat >"$sb/etc/ssh/sshd_config" <<EOF
Include $sb/etc/ssh/sshd_config.d/*.conf
EOF
    run_deploy "$sb" env \
        FW_ACTIVE=0 \
        SSHD_ACTIVE=0 \
        SSHD_BIN=/usr/bin/sshd \
        SSH_KEYGEN_BIN=/usr/bin/ssh-keygen \
        SSHD_CONFIG="$sb/etc/ssh/sshd_config"
    cmp -s "$REPO/network/sshd/10-hardening.conf" "$sb/etc/ssh/sshd_config.d/10-hardening.conf" \
        || fail "sshd drop-in not installed on fresh host without host keys"
    assert_file_not_contains "$sb/calls.log" "systemctl reload sshd.service" "inactive sshd must not be reloaded"
    [[ ! -e "$sb/etc/ssh/ssh_host_ed25519_key" ]] || fail "ephemeral host key leaked into hostkey dir"

    # 10. Real /usr/bin/sshd rejects incompatible AuthenticationMethods even without host keys and rolls back.
    sb=$(make_sandbox real-sshd-conflict-no-hostkeys)
    rm -f "$sb/etc/ssh/ssh_host_"*_key
    cat >"$sb/etc/ssh/sshd_config" <<EOF
Include $sb/etc/ssh/sshd_config.d/*.conf
AuthenticationMethods publickey,password
EOF
    if run_deploy "$sb" env \
        FW_ACTIVE=0 \
        SSHD_ACTIVE=0 \
        SSHD_BIN=/usr/bin/sshd \
        SSH_KEYGEN_BIN=/usr/bin/ssh-keygen \
        SSHD_CONFIG="$sb/etc/ssh/sshd_config" 2>/dev/null; then
        fail "expected real sshd -t -h to reject unsatisfiable AuthenticationMethods"
    fi
    [[ ! -e "$sb/etc/ssh/sshd_config.d/10-hardening.conf" ]] \
        || fail "conflicting sshd drop-in left behind after real sshd rejection"
fi

# 11. Static wiring check in restore.sh: installs nftables before deploying host hardening.
awk '
    /paru -S --needed --noconfirm nftables/ { pkg = NR }
    /network\/host-hardening-deploy\.sh/ { deploy = NR }
    END { exit !(pkg > 0 && deploy > 0 && pkg < deploy) }
' "$RESTORE" || fail "restore.sh must install nftables before calling host-hardening-deploy.sh"
assert_file_not_contains "$RESTORE" "enable --now host-firewall.service" "restore.sh must not use enable --now on RemainAfterExit firewall unit"

echo "OK host hardening deployment tests passed"
