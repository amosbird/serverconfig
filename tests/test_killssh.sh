#!/usr/bin/env bash

set -euo pipefail

ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
TEST_TMP="$ROOT/.tmp/test-killssh.$$"
mkdir -p "$TEST_TMP/home/scripts"

PIDS_TO_CLEAN=()
cleanup() {
    for pid in "${PIDS_TO_CLEAN[@]}"; do
        kill -9 "$pid" 2>/dev/null || true
    done
    rm -rf "$TEST_TMP"
}
trap cleanup EXIT

pid_alive() {
    local pid=$1 stat
    kill -0 "$pid" 2>/dev/null || return 1
    stat=$(ps -o stat= -p "$pid" 2>/dev/null | tr -d '[:space:]')
    [[ -n $stat && $stat != Z* ]]
}

FAKE_TSTART="$TEST_TMP/home/scripts/tstart.sh"
cat > "$FAKE_TSTART" <<'EOF'
#!/usr/bin/env bash
mode=$1
ready=$2
exited=$3
if [[ $mode == ignore-term ]]; then
    trap '' TERM
else
    trap 'sleep 0.15; : > "$exited"; exit 0' TERM
fi
: > "$ready"
while true; do
    sleep 0.05
done
EOF
chmod +x "$FAKE_TSTART"

wait_ready() {
    local ready=$1
    for _ in $(seq 1 100); do
        [[ -f $ready ]] && return 0
        sleep 0.02
    done
    echo "timed out waiting for fake tstart ($ready)" >&2
    exit 1
}

# 1. killssh must wait for a SIGTERM-delayed remote session to finish exiting.
ready1="$TEST_TMP/ready-term"
exited1="$TEST_TMP/exited-term"
"$FAKE_TSTART" delay-term "$ready1" "$exited1" >/dev/null 2>&1 &
target1=$!
PIDS_TO_CLEAN+=("$target1")
wait_ready "$ready1"

HOME="$TEST_TMP/home" KILLSSH_POST_KILL_WAIT=0 "$ROOT/scripts/killssh"
if [[ ! -f $exited1 ]] || pid_alive "$target1"; then
    echo "killssh returned before SIGTERM target $target1 finished exiting" >&2
    exit 1
fi
wait "$target1" 2>/dev/null || true

# 2. killssh must escalate to SIGKILL if a session ignores SIGTERM.
ready2="$TEST_TMP/ready-kill"
exited2="$TEST_TMP/exited-kill"
"$FAKE_TSTART" ignore-term "$ready2" "$exited2" >/dev/null 2>&1 &
target2=$!
PIDS_TO_CLEAN+=("$target2")
wait_ready "$ready2"

HOME="$TEST_TMP/home" KILLSSH_TERM_WAIT_STEPS=4 KILLSSH_KILL_WAIT_STEPS=20 \
    KILLSSH_POST_KILL_WAIT=0 "$ROOT/scripts/killssh"
if pid_alive "$target2"; then
    echo "killssh failed to escalate SIGKILL for stubborn target $target2" >&2
    exit 1
fi
wait "$target2" 2>/dev/null || true

# 3. killssh must never kill its own ancestor chain.
ancestor_marker="$TEST_TMP/ancestor-survived"
HOME="$TEST_TMP/home" KILLSSH_POST_KILL_WAIT=0 bash -c \
    '"$1" && touch "$2"' _ "$ROOT/scripts/killssh" "$ancestor_marker"
[ -f "$ancestor_marker" ]
