#!/usr/bin/env bash
# Unified offline regression test gate (no X11, no live Qtile/Chrome, no root/network).

set -euo pipefail

REPO="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO"

QUICK=0
if [[ ${1:-} == --quick ]]; then
    QUICK=1
elif [[ $# -gt 0 ]]; then
    printf 'usage: %s [--quick]\n' "$0" >&2
    exit 2
fi

echo "==> Repo hygiene & restore.sh checks"
timeout -s TERM -k 5s 30s python3 -B -m unittest tests/test_repo_hygiene.py

echo "==> Offline Python unit tests (scripts/ + network/test-updateroutes.py)"
mapfile -t py_modules < <(
    python3 -B -c '
import pathlib
for p in sorted(pathlib.Path("scripts").glob("test_*.py")):
    if "unittest.TestCase" in p.read_text(errors="ignore"):
        print(p.stem)
'
)
PYTHONPATH=scripts timeout -s TERM -k 5s 120s python3 -B -m unittest "${py_modules[@]}"
timeout -s TERM -k 5s 30s python3 -B -m unittest network/test-updateroutes.py

echo "==> Offline Node.js browser tests"
REAL_CHROME_JS=(
    scripts/test_browser_capture_matrix.js
    scripts/test_browser_extension_engine.js
    scripts/test_browser_official_engine.js
)
is_real_chrome_js() {
    local target=$1 item
    for item in "${REAL_CHROME_JS[@]}"; do
        [[ $target == "$item" ]] && return 0
    done
    return 1
}
js_count=0
for test_js in scripts/test_*.js; do
    is_real_chrome_js "$test_js" && continue
    timeout -s TERM -k 5s 30s node "$test_js" >/dev/null
    js_count=$((js_count + 1))
done
printf 'OK (%d Node.js test files)\n' "$js_count"

echo "==> Shell integration tests (tests/test_*.sh)"
sh_count=0
for test_sh in tests/test_*.sh; do
    timeout -s TERM -k 5s 30s bash "$test_sh" >/dev/null
    sh_count=$((sh_count + 1))
done
printf 'OK (%d tests/ shell scripts)\n' "$sh_count"

echo "==> Offline non-root network tests"
OFFLINE_NET_TESTS=(
    network/test-debug-capture.sh
    network/test-install-ioa-62.sh
    network/test-ioa-entrypoints.sh
    network/test-ioa-health.sh
    network/test-ioa-reap-idle.sh
    network/test-network-probe-tcp.sh
    network/test-network-probe-uplink-ip.sh
    network/test-portal-login.sh
    network/test-portal-notify.sh
    network/test-smartdns-no-cache.sh
    network/test-static-policy.sh
)
if [[ $QUICK -eq 0 ]]; then
    OFFLINE_NET_TESTS+=(network/test-dhcp-refresh.sh)
fi
for net_test in "${OFFLINE_NET_TESTS[@]}"; do
    timeout -s TERM -k 5s 75s bash "$net_test" >/dev/null
done
printf 'OK (%d offline network test scripts)\n' "${#OFFLINE_NET_TESTS[@]}"

echo "ALL OFFLINE TESTS PASSED"
