#!/usr/bin/env bash

set -euo pipefail

ROOT=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
TEST_TMP="$ROOT/.tmp/test-gremote2.$$"
# Keep the fake runtime short: pathname UNIX sockets must fit in sun_path.
RUNTIME_DIR="/tmp/gremote2-rt.$$"
trap 'rm -rf "$TEST_TMP" "$RUNTIME_DIR"' EXIT
mkdir -p "$TEST_TMP/bin"
mkdir -m 0700 "$RUNTIME_DIR"

cat > "$TEST_TMP/bin/ssh" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" >> "$SSH_LOG"
if [ "${1:-}" = -G ]; then
    target=${!#}
    port=22
    user=effective
    host=${target#*@}
    while [ "$#" -gt 0 ]; do
        if [ "$1" = -p ]; then
            port=$2
            shift 2
        else
            shift
        fi
    done
    if [[ $target == *@* ]]; then
        user=${target%@*}
    fi
    printf 'user %s\nhostname canonical-%s\nport %s\n' "$user" "$host" "$port"
elif [ "${1:-}" = -S ] && [ "${3:-}" = -O ] && [ "${4:-}" = exit ]; then
    printf '%s\n' "$2" >> "$SSH_EXIT_LOG"
    if [ -n "${PRIOR_TRIGGER_FILE:-}" ]; then
        : > "$PRIOR_TRIGGER_FILE"
    fi
else
    printf '%s\n' /home/remote /tmp/gpg.sock "${FAKE_REMOTE_RUNTIME:-/run/user/1000}"
fi
EOF

cat > "$TEST_TMP/bin/uuidgen" <<'EOF'
#!/usr/bin/env bash
count=0
if [ -f "$UUID_COUNT" ]; then
    read -r count < "$UUID_COUNT"
fi
count=$((count + 1))
printf '%s\n' "$count" > "$UUID_COUNT"
printf '00000000-0000-4000-8000-%012d\n' "$count"
EOF

cat > "$TEST_TMP/bin/gpgconf" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' /tmp/local-gpg.sock
EOF

cat > "$TEST_TMP/bin/kitty" <<'EOF'
#!/usr/bin/env bash
printf '%s\n' "$@" > "$KITTY_LOG"
browser_socket=
previous=
for argument in "$@"; do
    if [ "$previous" = -L ] && [[ $argument == */browser-peer.sock:* ]]; then
        browser_socket=${argument%%:*}
        break
    fi
    previous=$argument
done
[ -n "$browser_socket" ]
connection_dir=${browser_socket%/browser-peer.sock}
cp "$connection_dir/connection.json" "$CAPTURE_DIR/connection-$KITTY_RUN.json"
printf '%s\n' "$connection_dir" > "$CAPTURE_DIR/directory-$KITTY_RUN"
printf '%s %s\n' \
    "$(stat -c %a "$connection_dir")" \
    "$(stat -c %a "$connection_dir/connection.json")" \
    > "$CAPTURE_DIR/modes-$KITTY_RUN"
if [ -n "${SIBLING_TO_CHECK:-}" ]; then
    [ -d "$SIBLING_TO_CHECK" ]
fi
if [ -n "${ASSERT_PRIOR_DEAD_PID:-}" ]; then
    prior_stat=$(ps -o stat= -p "$ASSERT_PRIOR_DEAD_PID" 2>/dev/null | tr -d '[:space:]' || true)
    if kill -0 "$ASSERT_PRIOR_DEAD_PID" 2>/dev/null && [[ -n $prior_stat && $prior_stat != Z* ]]; then
        echo "gremote2 launched kitty while prior owner $ASSERT_PRIOR_DEAD_PID was still alive" >&2
        exit 1
    fi
fi
if [ -n "${ASSERT_PORT_FREE:-}" ]; then
    python3 - "$ASSERT_PORT_FREE" <<'PY'
import socket, sys
s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
try:
    s.bind(("127.0.0.1", int(sys.argv[1])))
finally:
    s.close()
PY
fi
EOF

chmod +x "$TEST_TMP/bin/ssh" "$TEST_TMP/bin/uuidgen" \
    "$TEST_TMP/bin/gpgconf" "$TEST_TMP/bin/kitty"
export PATH="$TEST_TMP/bin:$PATH"
export SSH_LOG="$TEST_TMP/ssh.log"
export SSH_EXIT_LOG="$TEST_TMP/ssh-exit.log"
export KITTY_LOG="$TEST_TMP/kitty.log"
export UUID_COUNT="$TEST_TMP/uuid-count"
export CAPTURE_DIR="$TEST_TMP/captures"
export XDG_RUNTIME_DIR="$RUNTIME_DIR"
export SSH_AUTH_SOCK=/tmp/local-agent.sock
mkdir -p "$CAPTURE_DIR"

run_remote() {
    KITTY_RUN=$1 "$ROOT/scripts/gremote2.sh" "$2"
}

run_remote one 'testuser@example.test:2222'
one_dir=$(< "$CAPTURE_DIR/directory-one")
one_metadata="$CAPTURE_DIR/connection-one.json"
[ ! -e "$one_dir" ]
[ "$(< "$CAPTURE_DIR/modes-one")" = '700 600' ]

python3 - "$one_metadata" "$XDG_RUNTIME_DIR" <<'PY'
import json
import pathlib
import sys

metadata_path, runtime = sys.argv[1:]
with open(metadata_path, encoding="utf-8") as source:
    data = json.load(source)
assert data["schema_version"] == 1
assert data["remote_key"].startswith("r_")
assert data["connection_id"].startswith("c_")
assert len(data["remote_key"]) == 10  # r_ + 8 hex
assert len(data["connection_id"]) == 10  # c_ + 8 hex
assert data["display_name"] == "canonical-example.test"
assert data["canonical_user"] == "testuser"
assert data["canonical_host"] == "canonical-example.test"
assert data["canonical_port"] == 2222
assert data["remote_browser_socket"] == "/run/user/1000/abush/browser-peer.sock"
assert pathlib.Path(data["browser_socket"]).is_relative_to(runtime)
assert pathlib.Path(data["ssh_control"]).is_relative_to(runtime)
assert pathlib.Path(data["browser_socket"]).parent.name == data["connection_id"]
assert pathlib.Path(data["browser_socket"]).parent.parent.name == data["remote_key"]
# Linux sun_path is 108 bytes including NUL; OpenSSH appends a ~17-char temp
# suffix when binding unix sockets, so keep paths well under the limit.
for key in ("browser_socket", "ssh_control"):
    assert len(data[key]) <= 90, (key, len(data[key]), data[key])
PY

browser_socket=$(python3 -c \
    'import json,sys; print(json.load(open(sys.argv[1]))["browser_socket"])' \
    "$one_metadata")
grep -Fxq -- '-o' "$KITTY_LOG"
grep -Fxq -- 'StreamLocalBindUnlink=no' "$KITTY_LOG"
grep -Fxq -- "$browser_socket:/run/user/1000/abush/browser-peer.sock" "$KITTY_LOG"
grep -Fxq -- '-p' "$SSH_LOG"
grep -Fxq -- '2222' "$SSH_LOG"
grep -Fxq -- 'testuser@example.test' "$SSH_LOG"
grep -Fq -- '--display testuser@example.test' "$KITTY_LOG"
grep -Fq -- '--ssh-port 2222' "$KITTY_LOG"
if grep -Fq -- 'testuser@example.test:2222' "$KITTY_LOG"; then
    echo 'gremote2 passed user@host:port as an OpenSSH destination' >&2
    exit 1
fi

remote_key_one=$(python3 -c \
    'import json,sys; print(json.load(open(sys.argv[1]))["remote_key"])' \
    "$one_metadata")
connection_one=$(python3 -c \
    'import json,sys; print(json.load(open(sys.argv[1]))["connection_id"])' \
    "$one_metadata")
remote_parent="$XDG_RUNTIME_DIR/abush/browser-remotes/$remote_key_one"
mkdir -m 0700 "$remote_parent/sibling"
SIBLING_TO_CHECK="$remote_parent/sibling" run_remote two 'testuser@example.test:2222'
[ -d "$remote_parent/sibling" ]
connection_two=$(python3 -c \
    'import json,sys; print(json.load(open(sys.argv[1]))["connection_id"])' \
    "$CAPTURE_DIR/connection-two.json")
remote_key_two=$(python3 -c \
    'import json,sys; print(json.load(open(sys.argv[1]))["remote_key"])' \
    "$CAPTURE_DIR/connection-two.json")
[ "$remote_key_one" = "$remote_key_two" ]
[ "$connection_one" != "$connection_two" ]

run_remote three 'other@example.test:2222'
remote_key_three=$(python3 -c \
    'import json,sys; print(json.load(open(sys.argv[1]))["remote_key"])' \
    "$CAPTURE_DIR/connection-three.json")
[ "$remote_key_one" != "$remote_key_three" ]

unsafe_runtime="$TEST_TMP/unsafe-runtime"
mkdir "$unsafe_runtime"
chmod 0755 "$unsafe_runtime"
if XDG_RUNTIME_DIR="$unsafe_runtime" KITTY_RUN=unsafe \
    "$ROOT/scripts/gremote2.sh" example.test >/dev/null 2>&1; then
    echo 'gremote2 accepted an insecure XDG_RUNTIME_DIR' >&2
    exit 1
fi

ln -s "$RUNTIME_DIR" "$TEST_TMP/runtime-link"
if XDG_RUNTIME_DIR="$TEST_TMP/runtime-link" KITTY_RUN=symlink \
    "$ROOT/scripts/gremote2.sh" example.test >/dev/null 2>&1; then
    echo 'gremote2 accepted a symlink XDG_RUNTIME_DIR' >&2
    exit 1
fi

if XDG_RUNTIME_DIR=relative/runtime KITTY_RUN=relative \
    "$ROOT/scripts/gremote2.sh" example.test >/dev/null 2>&1; then
    echo 'gremote2 accepted a relative XDG_RUNTIME_DIR' >&2
    exit 1
fi

if FAKE_REMOTE_RUNTIME='../unsafe' KITTY_RUN=remote-unsafe \
    "$ROOT/scripts/gremote2.sh" example.test >/dev/null 2>&1; then
    echo 'gremote2 accepted an unsafe remote runtime directory' >&2
    exit 1
fi

# A live previous local master for the same remote must receive `-O exit` and
# finish releasing its control socket, owner process, and local TCP forward
# port before the replacement kitty/ssh process is started.
prior_dir="$remote_parent/c_prior001"
mkdir -m 0700 "$prior_dir"
prior_ctrl="$prior_dir/s.ctl"
prior_meta="$prior_dir/connection.json"
prior_trigger="$TEST_TMP/prior-exit.trigger"
prior_ready="$TEST_TMP/prior-ready"
prior_port=$(python3 - <<'PY'
import socket
s = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
s.bind(("127.0.0.1", 0))
print(s.getsockname()[1])
s.close()
PY
)
python3 - "$prior_ctrl" "$prior_port" "$prior_trigger" "$prior_ready" "$prior_meta" "$remote_key_one" <<'PY' &
import json
import os
import socket
import sys
import time

ctrl_path, port_s, trigger_path, ready_path, meta_path, remote_key = sys.argv[1:]
port = int(port_s)
unix_srv = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
unix_srv.bind(ctrl_path)
unix_srv.listen(4)
tcp_srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
tcp_srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
tcp_srv.bind(("127.0.0.1", port))
tcp_srv.listen(4)
with open(meta_path, "w", encoding="utf-8") as out:
    json.dump(
        {
            "remote_key": remote_key,
            "connection_id": "c_prior001",
            "connection_nonce": "prior-nonce-1",
            "owner_pid": os.getpid(),
            "ssh_control": ctrl_path,
        },
        out,
    )
with open(ready_path, "w", encoding="utf-8") as out:
    out.write("ready\n")
deadline = time.monotonic() + 10.0
while time.monotonic() < deadline and not os.path.exists(trigger_path):
    time.sleep(0.02)
# Simulate asynchronous teardown after `-O exit` returns.
time.sleep(0.15)
unix_srv.close()
os.unlink(ctrl_path)
tcp_srv.close()
os.unlink(meta_path)
PY
prior_owner_pid=$!
for _ in $(seq 1 100); do
    [ -f "$prior_ready" ] && break
    sleep 0.02
done
[ -f "$prior_ready" ]

: > "$SSH_EXIT_LOG"
PRIOR_TRIGGER_FILE="$prior_trigger" \
GREMOTE_LOCAL_WAIT_PORTS="$prior_port" \
ASSERT_PRIOR_DEAD_PID="$prior_owner_pid" \
ASSERT_PORT_FREE="$prior_port" \
    run_remote prior-reap 'testuser@example.test:2222'
wait "$prior_owner_pid"
grep -Fxq -- "$prior_ctrl" "$SSH_EXIT_LOG"
rm -rf "$prior_dir"

# A stale unlinked/refused control socket with a dead owner must not trigger
# `-O exit` or stall startup.
stale_dir="$remote_parent/c_stale001"
mkdir -m 0700 "$stale_dir"
stale_ctrl="$stale_dir/s.ctl"
python3 - "$stale_ctrl" "$stale_dir/connection.json" "$remote_key_one" <<'PY'
import json
import socket
import sys

ctrl_path, meta_path, remote_key = sys.argv[1:]
sock = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
sock.bind(ctrl_path)
sock.close()
with open(meta_path, "w", encoding="utf-8") as out:
    json.dump(
        {
            "remote_key": remote_key,
            "connection_id": "c_stale001",
            "connection_nonce": "stale-nonce-1",
            "owner_pid": 99999999,
            "ssh_control": ctrl_path,
        },
        out,
    )
PY
: > "$SSH_EXIT_LOG"
GREMOTE_LOCAL_WAIT_PORTS="$prior_port" run_remote stale-fast 'testuser@example.test:2222'
[ ! -s "$SSH_EXIT_LOG" ]
rm -rf "$stale_dir"
