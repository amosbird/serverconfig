#!/usr/bin/env bash

uri="${1:-}"
if [[ -z "$uri" || "$uri" == *$'\n'* || "$uri" == *$'\r'* ]]; then
    notify-send -a "Remote Windows" "Invalid remote Windows URI"
    exit 1
fi

if ! pgrep -x 'xfreerdp3?' >/dev/null; then
    notify-send -a "Remote Windows" "There is no remote Windows"
    exit 1
fi

if ! pgrep -x rdp2tcp >/dev/null; then
    notify-send -a "Remote Windows" "Remote Windows rdp2tcp is not running"
    exit 1
fi

uri="${uri//\"/%22}"
port="${WIN_HANDLER_PORT:-9333}"
printf 'cmd /v:off /c start "" "%s"\n' "$uri" > "/dev/udp/127.0.0.1/${port}"
qtile cmd-obj -o group w -f toscreen
