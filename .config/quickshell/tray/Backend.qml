import QtQuick
import Quickshell
import Quickshell.Io

Scope {
    id: root

    property var fcitx5: ({
        running: false, state: 0, im: "", name: "", short_name: "off",
        ascii: false, group: "", layout: "", schema: "", schemas: [], items: [],
        label: "—", sublabel: "off", color: "#737580",
        tooltip: ["Input method  loading…"]
    })

    property var network: ({
        kind: "offline", iface: "", ssid: "", rssi: null, bars: null,
        freq: 0, security: "", ip: "", ip_plain: "", gateway: "", speed: "",
        tailscale: "", portal_url: "", label: "…", color: "#4d525c",
        tooltip: ["Network  loading…"]
    })

    property var bluetooth: ({
        powered: false, muted: false, profile: "", label: "OFF", color: "#4d525c",
        tooltip: ["Bluetooth  loading…"], devices: []
    })

    property var gpu: ({
        layout: "unknown", rstat: "", ctrl: "", healthy: true, fault_reason: "",
        dgpu_active: false, label: "--", color: "#4d525c",
        switch_label: "Toggle GPU layout (restarts X)",
        tooltip: ["GPU Layout  loading…"]
    })

    property var battery: ({
        present: false, percentage: null, state: 0, charging: false,
        label: "--", color: "#4d525c",
        tooltip: ["Battery  loading…"]
    })

    property string toastText: ""

    function showToast(msg) {
        toastText = msg
        toastTimer.restart()
    }

    Timer {
        id: toastTimer
        interval: 1600
        onTriggered: root.toastText = ""
    }

    function send(payload) {
        if (!proc.running)
            return
        proc.write(JSON.stringify(payload) + "\n")
    }

    function copyText(text, notice) {
        send({ action: "copy", text: text })
        showToast(notice || ("Copied: " + text))
    }

    function refreshAll() {
        send({ action: "refresh_all" })
    }

    Process {
        id: proc
        running: true
        stdinEnabled: true
        command: ["python3", "-B", Quickshell.env("HOME") + "/scripts/tray-backend"]

        stdout: SplitParser {
            onRead: line => {
                if (!line || line[0] !== "{")
                    return
                try {
                    const msg = JSON.parse(line)
                    if (msg.type === "fcitx5") root.fcitx5 = msg.data
                    else if (msg.type === "network") root.network = msg.data
                    else if (msg.type === "bluetooth") root.bluetooth = msg.data
                    else if (msg.type === "gpu") root.gpu = msg.data
                    else if (msg.type === "battery") root.battery = msg.data
                } catch (e) {
                    console.warn("tray-backend parse error:", e)
                }
            }
        }

        stderr: SplitParser {
            onRead: line => console.warn("tray-backend:", line)
        }

        onExited: (code, status) => {
            console.warn("tray-backend exited:", code, status)
            restartTimer.start()
        }
    }

    Timer {
        id: restartTimer
        interval: 2000
        onTriggered: proc.running = true
    }
}
