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
        battery_text: "", battery_detail: null, min_earbud_battery: null,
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

    property var sysmon: ({
        cpu_pct: 0, cpu_level: "normal", cpu_temp: null, cpu_cores: [],
        cpu_history: [], load_text: "0.00 0.00 0.00", uptime_text: "",
        psi_cpu: 0.0,
        mem_pct: 0, mem_cache_pct: 0, mem_level: "normal",
        mem_used_text: "--", mem_total_text: "--", mem_avail_text: "--",
        mem_cache_text: "--", swap_present: false, swap_pct: 0,
        swap_used_text: "0M", swap_total_text: "0M", psi_mem: 0.0,
        disk_pct: 0, disk_level: "normal", disk_mount: "/",
        disk_used_text: "--", disk_total_text: "--", disk_avail_text: "--",
        disk_read_text: "0 KB/s", disk_write_text: "0 KB/s",
        disk_io_active: false, psi_io: 0.0,
        mounts: [], top_cpu: [], top_mem: [],
        tooltip: ["System telemetry  loading…"]
    })

    property var phoneMedia: ({
        connected: false, status: "disconnected", serial: "", error_text: "",
        call_state: "idle", playback: "idle", playing: false,
        title: "", artist: "", app: "", package: "",
        display_text: "未连接", level: "normal",
        tooltip: ["USB 手机未连接", "插入数据线后自动显示播放控制与来电状态"]
    })

    signal phoneMediaPulse(string button)
    signal phoneMediaAlert(string reason, string detail)

    property var dock: ({
        screens: []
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
                    else if (msg.type === "sysmon") root.sysmon = msg.data
                    else if (msg.type === "phone_media") root.phoneMedia = msg.data
                    else if (msg.type === "phone_media_pulse") {
                        if (msg.data && msg.data.button)
                            root.phoneMediaPulse(msg.data.button)
                    }
                    else if (msg.type === "phone_media_alert") {
                        if (msg.data)
                            root.phoneMediaAlert(msg.data.reason || "error", msg.data.detail || "")
                    }
                    else if (msg.type === "dock") root.dock = msg.data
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
