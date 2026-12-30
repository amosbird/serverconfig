import QtQuick
import QtQuick.Layouts
import Quickshell
import "ChineseCalendar.js" as CnCal

Rectangle {
    id: drawer

    required property var backend
    required property date nowDate
    // "" | "fcitx5" | "network" | "bluetooth" | "gpu" | "battery" | "sysmon" | "clock" | "sni"
    property string mode: ""
    property var sniItem: null
    property var sniMenuStack: []
    property string sniTitle: ""

    signal closeRequested()
    signal hideShellRequested()

    property int calYear: nowDate.getFullYear()
    property int calMonth: nowDate.getMonth() // 0..11
    property var selectedCalDay: null

    onModeChanged: {
        if (mode === "clock") {
            calYear = nowDate.getFullYear()
            calMonth = nowDate.getMonth()
            selectedCalDay = null
        }
    }

    function cnDayInfoForDate(d) {
        return CnCal.getDayInfo(d.getFullYear(), d.getMonth() + 1, d.getDate())
    }

    function openSniMenu(item) {
        sniItem = item
        sniTitle = item ? (item.title || item.id || "Menu") : ""
        sniMenuStack = (item && item.menu) ? [item.menu] : []
        mode = "sni"
    }

    readonly property var currentSniHandle: sniMenuStack.length > 0 ? sniMenuStack[sniMenuStack.length - 1] : null

    QsMenuOpener {
        id: sniOpener
        menu: drawer.currentSniHandle
    }

    visible: mode !== ""
    implicitWidth: {
        if (mode === "clock") return 556
        if (mode === "sysmon") return 372
        if (mode === "sni") return 260
        if (mode === "bluetooth") return 300
        return 280
    }
    implicitHeight: visible ? contentCol.implicitHeight + 20 : 0
    radius: 10
    color: "#1e2330"
    border.color: "#3a445e"
    border.width: 1

    function levelColor(level) {
        if (level === "danger") return "#f87171"
        if (level === "warn") return "#fbbf24"
        return "#60a5fa"
    }

    function levelTextColor(level) {
        if (level === "danger") return "#fca5a5"
        if (level === "warn") return "#fcd34d"
        return "#eef3ff"
    }

    function pad2(n) { return n < 10 ? ("0" + n) : ("" + n) }

    function weekDayZh(d) {
        const names = ["日", "一", "二", "三", "四", "五", "六"]
        return "周" + names[d.getDay()]
    }

    function formatIsoOffset(d) {
        const offMin = -d.getTimezoneOffset()
        const sign = offMin >= 0 ? "+" : "-"
        const absMin = Math.abs(offMin)
        return sign + pad2(Math.floor(absMin / 60)) + ":" + pad2(absMin % 60)
    }

    function isoWeekNumber(d) {
        const tmp = new Date(Date.UTC(d.getFullYear(), d.getMonth(), d.getDate()))
        const dayNum = tmp.getUTCDay() || 7
        tmp.setUTCDate(tmp.getUTCDate() + 4 - dayNum)
        const yearStart = new Date(Date.UTC(tmp.getUTCFullYear(), 0, 1))
        return Math.ceil((((tmp - yearStart) / 86400000) + 1) / 7)
    }

    function dayOfYear(d) {
        const start = new Date(d.getFullYear(), 0, 0)
        return Math.floor((d - start) / 86400000)
    }

    function calendarCells(year, month) {
        const first = new Date(year, month, 1)
        const startOffset = (first.getDay() + 6) % 7 // Monday = 0
        const daysInMonth = new Date(year, month + 1, 0).getDate()
        const prevDays = new Date(year, month, 0).getDate()
        const today = drawer.nowDate
        const cells = []
        for (let i = 0; i < 42; i++) {
            let y = year, m = month, day = 0, current = true
            if (i < startOffset) {
                current = false
                day = prevDays - startOffset + i + 1
                m = month - 1
                if (m < 0) { m = 11; y -= 1 }
            } else if (i >= startOffset + daysInMonth) {
                current = false
                day = i - startOffset - daysInMonth + 1
                m = month + 1
                if (m > 11) { m = 0; y += 1 }
            } else {
                day = i - startOffset + 1
            }
            const isToday = (y === today.getFullYear() && m === today.getMonth() && day === today.getDate())
            const cn = CnCal.getDayInfo(y, m + 1, day)
            cells.push({
                year: y,
                month: m + 1,
                day: day,
                current: current,
                isToday: isToday,
                iso: cn.iso,
                subLabel: cn.subLabel,
                subKind: cn.subKind,
                badge: cn.badge,
                badgeKind: cn.badgeKind,
                scheduleName: cn.scheduleName,
                festivalFull: cn.festivalFull,
                solarTerm: cn.solarTerm,
                lunarFull: cn.lunarFull,
                lunarShort: cn.lunarShort,
                isWeekend: cn.isWeekend
            })
        }
        return cells
    }

    component DrawerButton: Rectangle {
        id: btn
        property string text: ""
        property string subtext: ""
        property bool active: false
        property bool danger: false
        property bool disabled: false
        property string leading: ""
        property string trailing: ""
        signal clicked()

        Layout.fillWidth: true
        implicitHeight: 28
        radius: 6
        color: {
            if (disabled) return "transparent"
            if (active) return "#27466e"
            if (ma.containsMouse) return danger ? "#522328" : "#2a3040"
            return "transparent"
        }
        border.color: active ? "#4e8ee8" : "transparent"
        border.width: active ? 1 : 0

        RowLayout {
            anchors.fill: parent
            anchors.leftMargin: 10
            anchors.rightMargin: 10
            spacing: 8

            Text {
                visible: btn.leading !== ""
                text: btn.leading
                color: btn.active ? "#7cc0ff" : "#9aa3b8"
                font.family: "Noto Sans CJK SC"
                font.pixelSize: 11
                font.bold: true
            }

            Text {
                text: btn.text
                color: btn.disabled ? "#6b7285" : (btn.danger ? "#ff9898" : "#eef2f9")
                font.family: "Noto Sans CJK SC"
                font.pixelSize: 12
                font.bold: btn.active
                elide: Text.ElideRight
                Layout.fillWidth: true
            }

            Text {
                visible: btn.subtext !== ""
                text: btn.subtext
                color: "#8e97ad"
                font.family: "Noto Sans CJK SC"
                font.pixelSize: 11
            }

            Text {
                visible: btn.trailing !== ""
                text: btn.trailing
                color: "#8e97ad"
                font.pixelSize: 11
            }
        }

        MouseArea {
            id: ma
            anchors.fill: parent
            hoverEnabled: true
            enabled: !btn.disabled
            cursorShape: btn.disabled ? Qt.ArrowCursor : Qt.PointingHandCursor
            onClicked: btn.clicked()
        }
    }

    component SectionSep: Rectangle {
        Layout.fillWidth: true
        implicitHeight: 1
        color: "#2b3142"
        Layout.topMargin: 3
        Layout.bottomMargin: 3
    }

    ColumnLayout {
        id: contentCol
        anchors.left: parent.left
        anchors.right: parent.right
        anchors.top: parent.top
        anchors.margins: 10
        spacing: 4

        // ---------- FCITX5 ----------
        ColumnLayout {
            visible: drawer.mode === "fcitx5"
            Layout.fillWidth: true
            spacing: 3

            Repeater {
                model: drawer.backend.fcitx5.tooltip || []
                Text {
                    required property string modelData
                    text: modelData
                    color: "#a7b1c6"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 11
                    Layout.leftMargin: 6
                }
            }

            SectionSep { visible: (drawer.backend.fcitx5.items || []).length > 0 }

            Repeater {
                model: drawer.backend.fcitx5.items || []
                DrawerButton {
                    required property var modelData
                    text: modelData.label || modelData.name
                    subtext: modelData.name
                    active: modelData.name === drawer.backend.fcitx5.im
                    leading: active ? "●" : "○"
                    onClicked: drawer.backend.send({ action: "fcitx5.set_im", im: modelData.name })
                }
            }

            SectionSep { visible: (drawer.backend.fcitx5.schemas || []).length > 1 }

            Text {
                visible: (drawer.backend.fcitx5.schemas || []).length > 1
                text: "Rime schema"
                color: "#7f89a0"
                font.pixelSize: 10
                font.bold: true
                Layout.leftMargin: 6
            }

            Repeater {
                model: (drawer.backend.fcitx5.schemas || []).length > 1 ? drawer.backend.fcitx5.schemas : []
                DrawerButton {
                    required property string modelData
                    text: modelData
                    active: modelData === drawer.backend.fcitx5.schema
                    leading: active ? "●" : "○"
                    onClicked: drawer.backend.send({ action: "fcitx5.set_schema", schema: modelData })
                }
            }

            SectionSep {}

            RowLayout {
                Layout.fillWidth: true
                spacing: 6
                DrawerButton {
                    text: "Toggle Active"
                    onClicked: drawer.backend.send({ action: "fcitx5.toggle" })
                }
                DrawerButton {
                    text: "Configure…"
                    onClicked: {
                        drawer.backend.send({ action: "fcitx5.configure" })
                        drawer.hideShellRequested()
                    }
                }
                DrawerButton {
                    text: "Restart fcitx5"
                    onClicked: drawer.backend.send({ action: "fcitx5.restart" })
                }
            }
        }

        // ---------- NETWORK ----------
        ColumnLayout {
            visible: drawer.mode === "network"
            Layout.fillWidth: true
            spacing: 3

            Repeater {
                model: drawer.backend.network.tooltip || []
                Text {
                    required property string modelData
                    text: modelData
                    color: "#a7b1c6"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 11
                    Layout.leftMargin: 6
                }
            }

            SectionSep {}

            DrawerButton {
                visible: !!drawer.backend.network.portal_url
                text: "Open captive portal login"
                active: true
                onClicked: {
                    drawer.backend.send({ action: "network.portal" })
                    drawer.hideShellRequested()
                }
            }

            DrawerButton {
                visible: !!drawer.backend.network.ip_plain
                text: "Copy IP"
                subtext: drawer.backend.network.ip_plain || ""
                onClicked: drawer.backend.copyText(drawer.backend.network.ip_plain)
            }

            DrawerButton {
                visible: !!drawer.backend.network.tailscale
                text: "Copy Tailscale IP"
                subtext: drawer.backend.network.tailscale || ""
                onClicked: drawer.backend.copyText(drawer.backend.network.tailscale)
            }

            RowLayout {
                Layout.fillWidth: true
                spacing: 6
                DrawerButton {
                    text: "Wi-Fi networks…"
                    onClicked: {
                        drawer.backend.send({ action: "network.iwmenu" })
                        drawer.hideShellRequested()
                    }
                }
                DrawerButton {
                    text: "Refresh"
                    onClicked: drawer.backend.send({ action: "network.refresh" })
                }
            }
        }

        // ---------- BLUETOOTH ----------
        ColumnLayout {
            visible: drawer.mode === "bluetooth"
            Layout.fillWidth: true
            spacing: 4

            Text {
                visible: (drawer.backend.bluetooth.devices || []).length === 0
                text: drawer.backend.bluetooth.powered ? "No connected devices" : "Bluetooth is off"
                color: "#8e97ad"
                font.family: "Noto Sans CJK SC"
                font.pixelSize: 12
                Layout.leftMargin: 6
            }

            Repeater {
                model: drawer.backend.bluetooth.devices || []
                ColumnLayout {
                    required property var modelData
                    Layout.fillWidth: true
                    spacing: 3

                    RowLayout {
                        Layout.fillWidth: true
                        Layout.leftMargin: 6
                        Layout.rightMargin: 6
                        Text {
                            text: modelData.name
                            color: "#eef2f9"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 12
                            font.bold: true
                            Layout.fillWidth: true
                        }
                        Text {
                            readonly property var bd: modelData.battery_detail
                            readonly property bool hasLR: !!(bd && ((bd.left !== null && bd.left !== undefined) || (bd.right !== null && bd.right !== undefined)))
                            visible: !hasLR && modelData.battery !== null && modelData.battery !== undefined
                            text: (modelData.battery !== null && modelData.battery !== undefined) ? (modelData.battery + "%") : ""
                            color: "#7ad6b0"
                            font.pixelSize: 11
                            font.bold: true
                        }
                    }

                    RowLayout {
                        readonly property var bd: modelData.battery_detail
                        readonly property bool hasLR: !!(bd && ((bd.left !== null && bd.left !== undefined) || (bd.right !== null && bd.right !== undefined)))
                        visible: hasLR
                        Layout.fillWidth: true
                        Layout.leftMargin: 6
                        Layout.rightMargin: 6
                        spacing: 10

                        Text {
                            readonly property var bd: parent.bd
                            readonly property bool ok: !!(bd && bd.left !== null && bd.left !== undefined)
                            text: {
                                if (!bd) return ""
                                const chg = bd.left_charging ? "⚡" : ""
                                const ic = bd.left_in_case ? " (盒)" : ""
                                return ok ? ("L " + bd.left + "%" + chg + ic) : ("L --" + ic)
                            }
                            color: !ok ? "#fca5a5" : (!bd.left_charging && !bd.left_in_case && bd.left < 15 ? "#fca5a5" : (!bd.left_charging && !bd.left_in_case && bd.left < 25 ? "#fcd34d" : "#7ad6b0"))
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 11
                            font.bold: true
                        }
                        Text {
                            readonly property var bd: parent.bd
                            readonly property bool ok: !!(bd && bd.right !== null && bd.right !== undefined)
                            text: {
                                if (!bd) return ""
                                const chg = bd.right_charging ? "⚡" : ""
                                const ic = bd.right_in_case ? " (盒)" : ""
                                return ok ? ("R " + bd.right + "%" + chg + ic) : ("R --" + ic)
                            }
                            color: !ok ? "#fca5a5" : (!bd.right_charging && !bd.right_in_case && bd.right < 15 ? "#fca5a5" : (!bd.right_charging && !bd.right_in_case && bd.right < 25 ? "#fcd34d" : "#7ad6b0"))
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 11
                            font.bold: true
                        }
                        Text {
                            readonly property var bd: parent.bd
                            visible: !!(bd && bd.case !== null && bd.case !== undefined)
                            text: {
                                if (!bd || bd.case === null || bd.case === undefined) return ""
                                return "盒 " + bd.case + "%" + (bd.case_charging ? "⚡" : "")
                            }
                            color: (bd && !bd.case_charging && bd.case < 15) ? "#fca5a5" : "#98a4bc"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 11
                        }
                        Item { Layout.fillWidth: true }
                    }

                    Repeater {
                        model: modelData.profiles || []
                        DrawerButton {
                            required property var modelData
                            property var dev: parent.modelData
                            text: modelData.label
                            subtext: modelData.purpose || ""
                            active: !!modelData.active
                            leading: active ? "●" : "○"
                            onClicked: drawer.backend.send({
                                action: "bluetooth.set_profile",
                                address: dev.address,
                                card: dev.card,
                                profile: modelData.name
                            })
                        }
                    }

                    ColumnLayout {
                        readonly property var fc: modelData.freeclip_controls
                        visible: !!fc
                        Layout.fillWidth: true
                        Layout.topMargin: 2
                        spacing: 3

                        DrawerButton {
                            readonly property var fc: parent.fc
                            readonly property var isoNames: (fc && fc.isolated_names) ? fc.isolated_names : []
                            text: "会议自动避让手机"
                            subtext: isoNames.length > 0
                                ? ("已暂断 " + isoNames.join(", ") + " · 结束自动回连")
                                : (fc && fc.hfp_isolate_peers ? "通话期间自动暂断副设备，结束自动回连" : "已关闭（双设备全程并发）")
                            active: !!(fc && fc.hfp_isolate_peers)
                            leading: active ? "✓" : "○"
                            onClicked: drawer.backend.send({ action: "bluetooth.toggle_hfp_isolate" })
                        }

                        DrawerButton {
                            readonly property var fc: parent.fc
                            visible: !!(fc && fc.auto_pause !== null && fc.auto_pause !== undefined)
                            text: "佩戴检测（摘下暂停）"
                            subtext: (fc && fc.auto_pause) ? "已开启 · 易误判单耳摘下" : "已关闭 · 取出后持续出声"
                            active: !!(fc && fc.auto_pause)
                            leading: active ? "✓" : "○"
                            onClicked: drawer.backend.send({ action: "bluetooth.toggle_auto_pause" })
                        }

                        Repeater {
                            model: (parent.fc && parent.fc.peers) ? parent.fc.peers : []
                            DrawerButton {
                                required property var modelData
                                text: modelData.name
                                subtext: modelData.paused_for_hfp
                                    ? "会议避让中 · 点击立即回连"
                                    : (modelData.connected ? (modelData.playing ? "已连接 · 播放中（点击断开）" : "已连接（点击断开）") : "未连接（点击回连）")
                                active: !!modelData.connected
                                leading: modelData.paused_for_hfp ? "⏸" : (modelData.connected ? "●" : "○")
                                onClicked: drawer.backend.send({
                                    action: modelData.connected ? "bluetooth.peer_disconnect" : "bluetooth.peer_connect",
                                    mac: modelData.mac
                                })
                            }
                        }
                    }
                }
            }

            SectionSep {}

            RowLayout {
                Layout.fillWidth: true
                spacing: 6
                DrawerButton {
                    text: "Bluetooth settings…"
                    onClicked: {
                        drawer.backend.send({ action: "bluetooth.settings" })
                        drawer.hideShellRequested()
                    }
                }
                DrawerButton {
                    text: "Refresh"
                    onClicked: drawer.backend.send({ action: "bluetooth.refresh" })
                }
            }
        }

        // ---------- GPU ----------
        ColumnLayout {
            visible: drawer.mode === "gpu"
            Layout.fillWidth: true
            spacing: 3

            Repeater {
                model: drawer.backend.gpu.tooltip || []
                Text {
                    required property string modelData
                    text: modelData
                    color: "#a7b1c6"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 11
                    Layout.leftMargin: 6
                }
            }

            SectionSep {}

            DrawerButton {
                text: drawer.backend.gpu.switch_label || "Toggle GPU layout"
                danger: true
                onClicked: {
                    drawer.backend.send({ action: "gpu.toggle" })
                    drawer.hideShellRequested()
                }
            }

            DrawerButton {
                text: "Refresh"
                onClicked: drawer.backend.send({ action: "gpu.refresh" })
            }
        }

        // ---------- BATTERY ----------
        ColumnLayout {
            visible: drawer.mode === "battery"
            Layout.fillWidth: true
            spacing: 3

            Repeater {
                model: drawer.backend.battery.tooltip || []
                Text {
                    required property string modelData
                    text: modelData
                    color: "#a7b1c6"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 11
                    Layout.leftMargin: 6
                }
            }

            SectionSep {}

            DrawerButton {
                text: "Refresh"
                onClicked: drawer.backend.send({ action: "battery.refresh" })
            }
        }

        // ---------- SYSTEM MONITOR (CPU / MEMORY / DISK / PSI / TOP PROCESSES) ----------
        Loader {
            id: sysmonLoader
            property bool everOpened: false
            active: everOpened || drawer.mode === "sysmon"
            visible: drawer.mode === "sysmon"
            onActiveChanged: if (active) everOpened = true
            Layout.fillWidth: true
            sourceComponent: ColumnLayout {
                id: sysmonSec
                width: parent ? parent.width : 0
                spacing: 8
                readonly property var sm: drawer.backend.sysmon || ({})

            // 1. CPU section
            ColumnLayout {
                Layout.fillWidth: true
                spacing: 5

                RowLayout {
                    Layout.fillWidth: true
                    spacing: 6

                    Text {
                        text: "CPU"
                        color: "#dce4f7"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 12
                        font.weight: Font.DemiBold
                    }
                    Text {
                        text: (sysmonSec.sm.cpu_pct != null ? sysmonSec.sm.cpu_pct : 0) + "%"
                        color: drawer.levelTextColor(sysmonSec.sm.cpu_level)
                        font.family: "monospace"
                        font.pixelSize: 12
                        font.bold: true
                    }
                    Rectangle {
                        visible: sysmonSec.sm.cpu_temp != null
                        implicitHeight: 17
                        implicitWidth: Math.ceil(tempLbl.implicitWidth) + 10
                        radius: 4
                        color: "#283045"
                        Text {
                            id: tempLbl
                            anchors.centerIn: parent
                            text: (sysmonSec.sm.cpu_temp != null ? sysmonSec.sm.cpu_temp : "") + "°C"
                            color: (sysmonSec.sm.cpu_temp >= 85) ? "#fcd34d" : "#b8c4de"
                            font.family: "monospace"
                            font.pixelSize: 10
                        }
                    }
                    Item { Layout.fillWidth: true }
                    Text {
                        text: "load " + (sysmonSec.sm.load_text || "")
                        color: "#8f9bb8"
                        font.family: "monospace"
                        font.pixelSize: 10
                    }
                }

                // 60s area sparkline card
                Rectangle {
                    Layout.fillWidth: true
                    implicitHeight: 48
                    radius: 7
                    color: "#151924"
                    border.width: 1
                    border.color: "#2c344a"

                    SysmonSparkline {
                        anchors.fill: parent
                        anchors.margins: 4
                        samples: sysmonSec.sm.cpu_history || []
                        maxPoints: 30
                        showGrid: true
                        strokeWidth: 1.7
                        lineColor: drawer.levelColor(sysmonSec.sm.cpu_level)
                    }
                }

                // Per-core live micro-bars (fixed height so popup height never shifts)
                RowLayout {
                    Layout.fillWidth: true
                    Layout.preferredHeight: 14
                    Layout.minimumHeight: 14
                    Layout.maximumHeight: 14
                    spacing: 3

                    Repeater {
                        model: sysmonSec.sm.cpu_cores || []
                        delegate: Rectangle {
                            required property var modelData
                            readonly property int pct: Math.max(0, Math.min(100, Number(modelData) || 0))
                            Layout.fillWidth: true
                            implicitHeight: 14
                            radius: 2.5
                            color: "#151924"
                            border.width: 1
                            border.color: "#272f42"

                            Rectangle {
                                anchors.left: parent.left
                                anchors.right: parent.right
                                anchors.bottom: parent.bottom
                                anchors.margins: 1
                                height: Math.max(pct > 0 ? 2 : 0, Math.round((parent.height - 2) * pct / 100.0))
                                radius: 1.5
                                color: pct >= 90 ? "#f87171" : (pct >= 70 ? "#fbbf24" : "#60a5fa")
                            }
                        }
                    }
                }

                RowLayout {
                    Layout.fillWidth: true
                    Text {
                        text: "PSI CPU  " + (sysmonSec.sm.psi_cpu != null ? sysmonSec.sm.psi_cpu.toFixed(1) : "0.0") + "%"
                        color: "#8692ae"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 10
                    }
                    Item { Layout.fillWidth: true }
                    Text {
                        visible: (sysmonSec.sm.uptime_text || "") !== ""
                        text: "运行  " + (sysmonSec.sm.uptime_text || "")
                        color: "#8692ae"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 10
                    }
                }
            }

            SectionSep {}

            // 2. Memory section
            ColumnLayout {
                Layout.fillWidth: true
                spacing: 5

                RowLayout {
                    Layout.fillWidth: true
                    spacing: 6

                    Text {
                        text: "内存"
                        color: "#dce4f7"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 12
                        font.weight: Font.DemiBold
                    }
                    Text {
                        text: (sysmonSec.sm.mem_used_text || "--") + " / " + (sysmonSec.sm.mem_total_text || "--")
                            + " (" + (sysmonSec.sm.mem_pct != null ? sysmonSec.sm.mem_pct : 0) + "%)"
                        color: drawer.levelTextColor(sysmonSec.sm.mem_level)
                        font.family: "monospace"
                        font.pixelSize: 11
                        font.weight: Font.Medium
                    }
                    Item { Layout.fillWidth: true }
                    Text {
                        text: "可用 " + (sysmonSec.sm.mem_avail_text || "--")
                        color: "#9aa6c2"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 10
                    }
                }

                // Stacked bar: active used + cache + free
                Rectangle {
                    id: memTrack
                    Layout.fillWidth: true
                    implicitHeight: 7
                    radius: 3.5
                    color: "#151924"
                    clip: true

                    readonly property real usedW: Math.round(width * Math.max(0, Math.min(100, sysmonSec.sm.mem_pct || 0)) / 100.0)
                    readonly property real cacheW: Math.round(width * Math.max(0, Math.min(100, sysmonSec.sm.mem_cache_pct || 0)) / 100.0)

                    Rectangle {
                        anchors.left: parent.left
                        anchors.top: parent.top
                        anchors.bottom: parent.bottom
                        width: memTrack.usedW
                        radius: 3.5
                        color: drawer.levelColor(sysmonSec.sm.mem_level)
                    }
                    Rectangle {
                        x: memTrack.usedW
                        anchors.top: parent.top
                        anchors.bottom: parent.bottom
                        width: Math.max(0, Math.min(memTrack.width - memTrack.usedW, memTrack.cacheW))
                        color: "#3f7480"
                    }
                }

                RowLayout {
                    Layout.fillWidth: true
                    Text {
                        text: "缓存 " + (sysmonSec.sm.mem_cache_text || "--")
                            + (sysmonSec.sm.swap_present
                                ? ("  ·  Swap " + sysmonSec.sm.swap_used_text + "/" + sysmonSec.sm.swap_total_text)
                                : "  ·  无 Swap")
                        color: "#8692ae"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 10
                    }
                    Item { Layout.fillWidth: true }
                    Text {
                        text: "PSI " + (sysmonSec.sm.psi_mem != null ? sysmonSec.sm.psi_mem.toFixed(1) : "0.0") + "%"
                        color: (sysmonSec.sm.psi_mem >= 5.0) ? "#fcd34d" : "#8692ae"
                        font.family: "monospace"
                        font.pixelSize: 10
                    }
                }
            }

            SectionSep {}

            // 3. Disk & I/O section
            ColumnLayout {
                Layout.fillWidth: true
                spacing: 5

                RowLayout {
                    Layout.fillWidth: true
                    spacing: 6

                    Text {
                        text: "磁盘"
                        color: "#dce4f7"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 12
                        font.weight: Font.DemiBold
                    }
                    Item { Layout.fillWidth: true }
                    Text {
                        text: "读 " + (sysmonSec.sm.disk_read_text || "0 KB/s")
                            + "  ·  写 " + (sysmonSec.sm.disk_write_text || "0 KB/s")
                        color: "#9aa6c2"
                        font.family: "monospace"
                        font.pixelSize: 10
                    }
                }

                Repeater {
                    model: sysmonSec.sm.mounts || []
                    delegate: ColumnLayout {
                        required property var modelData
                        Layout.fillWidth: true
                        spacing: 3

                        RowLayout {
                            Layout.fillWidth: true
                            spacing: 6
                            Text {
                                text: modelData.mount || "/"
                                color: "#e6edfc"
                                font.family: "monospace"
                                font.pixelSize: 11
                                font.bold: true
                            }
                            Text {
                                text: (modelData.fstype || "") + (modelData.device ? (" · " + modelData.device) : "")
                                color: "#7f8ba8"
                                font.family: "monospace"
                                font.pixelSize: 10
                                elide: Text.ElideRight
                            }
                            Item { Layout.fillWidth: true }
                            Text {
                                text: (modelData.used_text || "") + "/" + (modelData.total_text || "")
                                    + " · 剩 " + (modelData.avail_text || "") + " (" + (modelData.pct || 0) + "%)"
                                color: drawer.levelTextColor(modelData.level)
                                font.family: "monospace"
                                font.pixelSize: 10
                            }
                        }

                        Rectangle {
                            Layout.fillWidth: true
                            implicitHeight: 5
                            radius: 2.5
                            color: "#151924"
                            clip: true

                            Rectangle {
                                anchors.left: parent.left
                                anchors.top: parent.top
                                anchors.bottom: parent.bottom
                                width: Math.round(parent.width * Math.max(0, Math.min(100, modelData.pct || 0)) / 100.0)
                                radius: 2.5
                                color: drawer.levelColor(modelData.level)
                            }
                        }
                    }
                }
            }

            // 4. Top Processes (strict fixed height so popup opens at final size in one shot)
            SectionSep {}

            RowLayout {
                Layout.fillWidth: true
                Layout.preferredHeight: 112
                Layout.minimumHeight: 112
                Layout.maximumHeight: 112
                clip: true
                spacing: 10

                // Top CPU
                ColumnLayout {
                    Layout.fillWidth: true
                    Layout.preferredWidth: 1
                    Layout.alignment: Qt.AlignTop
                    spacing: 3

                    Text {
                        text: "CPU 进程"
                        color: "#8f9bb8"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 10
                        font.weight: Font.DemiBold
                    }
                    Text {
                        visible: (sysmonSec.sm.top_cpu || []).length === 0
                        text: "采样中…"
                        color: "#697592"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 10
                    }
                    Repeater {
                        model: sysmonSec.sm.top_cpu || []
                        delegate: Rectangle {
                            required property var modelData
                            Layout.fillWidth: true
                            implicitHeight: 20
                            radius: 4
                            color: cpuProcMa.containsMouse ? "#283045" : "transparent"

                            RowLayout {
                                anchors.fill: parent
                                anchors.leftMargin: 4
                                anchors.rightMargin: 4
                                spacing: 4
                                Text {
                                    Layout.fillWidth: true
                                    text: modelData.name || ""
                                    color: "#cfd8ec"
                                    font.family: "monospace"
                                    font.pixelSize: 10
                                    elide: Text.ElideRight
                                }
                                Text {
                                    text: modelData.value || ""
                                    color: "#93c5fd"
                                    font.family: "monospace"
                                    font.pixelSize: 10
                                }
                            }
                            MouseArea {
                                id: cpuProcMa
                                anchors.fill: parent
                                hoverEnabled: true
                                cursorShape: Qt.PointingHandCursor
                                onClicked: drawer.backend.copyText("" + modelData.pid, "已复制 PID " + modelData.pid + " (" + modelData.name + ")")
                            }
                        }
                    }
                }

                // Top Memory
                ColumnLayout {
                    Layout.fillWidth: true
                    Layout.preferredWidth: 1
                    Layout.alignment: Qt.AlignTop
                    spacing: 3

                    Text {
                        text: "内存进程"
                        color: "#8f9bb8"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 10
                        font.weight: Font.DemiBold
                    }
                    Repeater {
                        model: sysmonSec.sm.top_mem || []
                        delegate: Rectangle {
                            required property var modelData
                            Layout.fillWidth: true
                            implicitHeight: 20
                            radius: 4
                            color: memProcMa.containsMouse ? "#283045" : "transparent"

                            RowLayout {
                                anchors.fill: parent
                                anchors.leftMargin: 4
                                anchors.rightMargin: 4
                                spacing: 4
                                Text {
                                    Layout.fillWidth: true
                                    text: modelData.name || ""
                                    color: "#cfd8ec"
                                    font.family: "monospace"
                                    font.pixelSize: 10
                                    elide: Text.ElideRight
                                }
                                Text {
                                    text: modelData.value || ""
                                    color: "#93c5fd"
                                    font.family: "monospace"
                                    font.pixelSize: 10
                                }
                            }
                            MouseArea {
                                id: memProcMa
                                anchors.fill: parent
                                hoverEnabled: true
                                cursorShape: Qt.PointingHandCursor
                                onClicked: drawer.backend.copyText("" + modelData.pid, "已复制 PID " + modelData.pid + " (" + modelData.name + ")")
                            }
                        }
                    }
                }
            }

            SectionSep {}

            RowLayout {
                Layout.fillWidth: true
                spacing: 6

                DrawerButton {
                    text: "打开 htop"
                    onClicked: {
                        drawer.backend.send({ action: "sysmon.open_monitor" })
                        drawer.closeRequested()
                    }
                }
                DrawerButton {
                    text: "磁盘分析"
                    onClicked: {
                        drawer.backend.send({ action: "sysmon.open_disk_analyzer" })
                        drawer.closeRequested()
                    }
                }
                DrawerButton {
                    Layout.fillWidth: false
                    Layout.preferredWidth: 56
                    text: "刷新"
                    onClicked: drawer.backend.send({ action: "sysmon.refresh" })
                }
            }
            }
        }

        // ---------- CLOCK + CALENDAR ----------
        Loader {
            id: clockLoader
            property bool everOpened: false
            active: everOpened || drawer.mode === "clock"
            visible: drawer.mode === "clock"
            onActiveChanged: if (active) everOpened = true
            Layout.fillWidth: true
            sourceComponent: RowLayout {
                width: parent ? parent.width : 0
                spacing: 14

            // Left: Windows 11 Chinese Calendar (Gregorian + Lunar + Solar Terms + Statutory 休/班)
            ColumnLayout {
                Layout.preferredWidth: 304
                spacing: 6

                RowLayout {
                    Layout.fillWidth: true
                    spacing: 4

                    DrawerButton {
                        Layout.fillWidth: false
                        Layout.preferredWidth: 28
                        text: "‹"
                        onClicked: {
                            if (drawer.calMonth === 0) { drawer.calMonth = 11; drawer.calYear -= 1 }
                            else drawer.calMonth -= 1
                        }
                    }

                    Text {
                        text: drawer.calYear + "年" + (drawer.calMonth + 1) + "月"
                        color: "#eef2f9"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 13
                        font.bold: true
                        horizontalAlignment: Text.AlignHCenter
                        Layout.fillWidth: true
                    }

                    DrawerButton {
                        Layout.fillWidth: false
                        Layout.preferredWidth: 38
                        text: "今"
                        onClicked: {
                            drawer.calYear = drawer.nowDate.getFullYear()
                            drawer.calMonth = drawer.nowDate.getMonth()
                            drawer.selectedCalDay = null
                        }
                    }

                    DrawerButton {
                        Layout.fillWidth: false
                        Layout.preferredWidth: 28
                        text: "›"
                        onClicked: {
                            if (drawer.calMonth === 11) { drawer.calMonth = 0; drawer.calYear += 1 }
                            else drawer.calMonth += 1
                        }
                    }
                }

                GridLayout {
                    columns: 7
                    rowSpacing: 3
                    columnSpacing: 3
                    Layout.fillWidth: true

                    Repeater {
                        model: ["一", "二", "三", "四", "五", "六", "日"]
                        Text {
                            required property string modelData
                            required property int index
                            text: modelData
                            color: (index >= 5) ? "#9fb3d9" : "#7f89a0"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 10
                            font.weight: (index >= 5) ? Font.Medium : Font.Normal
                            horizontalAlignment: Text.AlignHCenter
                            Layout.fillWidth: true
                        }
                    }

                    Repeater {
                        model: drawer.calendarCells(drawer.calYear, drawer.calMonth)
                        Rectangle {
                            id: dayCell
                            required property var modelData
                            readonly property bool isSelected: drawer.selectedCalDay !== null
                                && drawer.selectedCalDay.iso === modelData.iso
                            readonly property bool isOff: modelData.badgeKind === "off"
                            readonly property bool isWork: modelData.badgeKind === "work"

                            Layout.fillWidth: true
                            implicitHeight: 36
                            radius: 6
                            color: {
                                if (modelData.isToday) return "#2f7de1"
                                if (isSelected) return "#33415f"
                                if (dayMa.containsMouse) return "#2a3347"
                                if (isOff && modelData.current) return "#1f34d399"
                                if (isWork && modelData.current) return "#1ef59e0b"
                                return "transparent"
                            }
                            border.width: (isSelected && !modelData.isToday) ? 1 : 0
                            border.color: "#5b7fc2"

                            // Top-right 休 / 班 badge (Windows 11 China calendar style)
                            Rectangle {
                                visible: modelData.badge !== ""
                                anchors.top: parent.top
                                anchors.right: parent.right
                                anchors.topMargin: 2
                                anchors.rightMargin: 2
                                width: 12
                                height: 12
                                radius: 3
                                opacity: modelData.current ? 1.0 : 0.45
                                color: dayCell.isOff
                                    ? (modelData.isToday ? "#ffffff" : "#22a06b")
                                    : (modelData.isToday ? "#fde68a" : "#b45309")

                                Text {
                                    anchors.centerIn: parent
                                    text: modelData.badge
                                    color: dayCell.isOff
                                        ? (modelData.isToday ? "#1d4ed8" : "#ecfdf5")
                                        : (modelData.isToday ? "#78350f" : "#fef3c7")
                                    font.family: "Noto Sans CJK SC"
                                    font.pixelSize: 8
                                    font.bold: true
                                }
                            }

                            Column {
                                anchors.centerIn: parent
                                spacing: 0
                                width: parent.width - 2

                                Text {
                                    width: parent.width
                                    horizontalAlignment: Text.AlignHCenter
                                    text: modelData.day
                                    color: {
                                        if (modelData.isToday) return "#ffffff"
                                        if (!modelData.current) return "#525b70"
                                        if (dayCell.isOff) return "#86efac"
                                        if (modelData.isWeekend && !dayCell.isWork) return "#b8c9ea"
                                        return "#e3e9f6"
                                    }
                                    font.pixelSize: 12
                                    font.weight: modelData.isToday ? Font.Bold : Font.Medium
                                }

                                Text {
                                    width: parent.width
                                    horizontalAlignment: Text.AlignHCenter
                                    text: modelData.subLabel || ""
                                    elide: Text.ElideRight
                                    color: {
                                        if (modelData.isToday) return "#e6f0ff"
                                        if (!modelData.current) return "#475063"
                                        if (modelData.subKind === "major") return "#f87171"
                                        if (modelData.subKind === "festival") return "#fbbf24"
                                        if (modelData.subKind === "term") return "#60a5fa"
                                        return "#7f8ba6"
                                    }
                                    font.family: "Noto Sans CJK SC"
                                    font.pixelSize: 9
                                    font.weight: (modelData.subKind === "major" || modelData.subKind === "festival")
                                        ? Font.Medium : Font.Normal
                                }
                            }

                            MouseArea {
                                id: dayMa
                                anchors.fill: parent
                                hoverEnabled: true
                                cursorShape: Qt.PointingHandCursor
                                onClicked: {
                                    drawer.selectedCalDay = modelData
                                    drawer.backend.copyText(modelData.iso, "已复制 " + modelData.iso)
                                }
                            }
                        }
                    }
                }
            }

            // Right: details (with Lunar + Festival + 休/班 info) + 5 copy actions
            ColumnLayout {
                Layout.fillWidth: true
                Layout.alignment: Qt.AlignTop
                spacing: 3

                readonly property string isoDate: drawer.nowDate.getFullYear() + "-" + drawer.pad2(drawer.nowDate.getMonth() + 1) + "-" + drawer.pad2(drawer.nowDate.getDate())
                readonly property string hms: drawer.pad2(drawer.nowDate.getHours()) + ":" + drawer.pad2(drawer.nowDate.getMinutes()) + ":" + drawer.pad2(drawer.nowDate.getSeconds())
                readonly property string isoFull: isoDate + "T" + hms + drawer.formatIsoOffset(drawer.nowDate)
                readonly property string unixStr: "" + Math.floor(drawer.nowDate.getTime() / 1000)
                readonly property var activeInfo: drawer.selectedCalDay !== null
                    ? drawer.selectedCalDay
                    : drawer.cnDayInfoForDate(drawer.nowDate)
                readonly property string activeTags: {
                    const parts = []
                    if (activeInfo.festivalFull) parts.push(activeInfo.festivalFull)
                    if (activeInfo.solarTerm && activeInfo.solarTerm !== activeInfo.festivalFull && (activeInfo.solarTerm + "节") !== activeInfo.festivalFull) {
                        parts.push("节气·" + activeInfo.solarTerm)
                    }
                    if (activeInfo.badge === "休") {
                        parts.push("休" + (activeInfo.scheduleName ? (" · " + activeInfo.scheduleName) : ""))
                    } else if (activeInfo.badge === "班") {
                        parts.push("班" + (activeInfo.scheduleName ? (" · " + activeInfo.scheduleName) : ""))
                    }
                    return parts.join("  |  ")
                }

                Text {
                    text: parent.isoDate + "  " + drawer.weekDayZh(drawer.nowDate)
                    color: "#eef2f9"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 12
                    font.bold: true
                    Layout.leftMargin: 6
                }
                Text {
                    text: parent.hms + "  UTC" + drawer.formatIsoOffset(drawer.nowDate)
                    color: "#a7b1c6"
                    font.pixelSize: 11
                    Layout.leftMargin: 6
                }
                Text {
                    text: (drawer.selectedCalDay ? (drawer.selectedCalDay.iso + "  ") : "") + (parent.activeInfo.lunarFull || "")
                    color: "#c5d1eb"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 11
                    elide: Text.ElideRight
                    Layout.fillWidth: true
                    Layout.leftMargin: 6
                }
                Text {
                    visible: parent.activeTags !== ""
                    text: parent.activeTags
                    color: parent.activeInfo.badgeKind === "off"
                        ? "#6ee7b7"
                        : (parent.activeInfo.badgeKind === "work" ? "#fcd34d" : "#fca5a5")
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 10
                    font.weight: Font.Medium
                    elide: Text.ElideRight
                    Layout.fillWidth: true
                    Layout.leftMargin: 6
                }
                Text {
                    text: "ISO week " + drawer.isoWeekNumber(drawer.nowDate) + "  ·  day " + drawer.dayOfYear(drawer.nowDate)
                    color: "#8e97ad"
                    font.pixelSize: 11
                    Layout.leftMargin: 6
                }

                SectionSep {}

                DrawerButton {
                    text: "Copy date"
                    subtext: parent.isoDate
                    onClicked: drawer.backend.copyText(parent.isoDate)
                }
                DrawerButton {
                    text: "Copy time"
                    subtext: parent.hms
                    onClicked: drawer.backend.copyText(parent.hms)
                }
                DrawerButton {
                    text: "Copy date and time"
                    subtext: parent.isoDate + " " + parent.hms
                    onClicked: drawer.backend.copyText(parent.isoDate + " " + parent.hms)
                }
                DrawerButton {
                    text: "Copy ISO 8601"
                    subtext: parent.isoFull
                    onClicked: drawer.backend.copyText(parent.isoFull)
                }
                DrawerButton {
                    text: "Copy Unix time"
                    subtext: parent.unixStr
                    onClicked: drawer.backend.copyText(parent.unixStr)
                }
            }
            }
        }

        // ---------- THIRD-PARTY SNI DBUSMENU ----------
        ColumnLayout {
            visible: drawer.mode === "sni"
            Layout.fillWidth: true
            spacing: 2

            RowLayout {
                Layout.fillWidth: true
                spacing: 6

                DrawerButton {
                    visible: drawer.sniMenuStack.length > 1
                    Layout.fillWidth: false
                    Layout.preferredWidth: 56
                    text: "← Back"
                    onClicked: {
                        const copy = drawer.sniMenuStack.slice(0, drawer.sniMenuStack.length - 1)
                        drawer.sniMenuStack = copy
                    }
                }

                Text {
                    text: drawer.sniTitle
                    color: "#a7b1c6"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 11
                    font.bold: true
                    Layout.leftMargin: 6
                    Layout.fillWidth: true
                }
            }

            SectionSep {}

            Repeater {
                model: sniOpener.children
                Item {
                    required property QsMenuEntry modelData
                    Layout.fillWidth: true
                    implicitHeight: modelData.isSeparator ? 7 : 28

                    Rectangle {
                        visible: modelData.isSeparator
                        anchors.verticalCenter: parent.verticalCenter
                        anchors.left: parent.left
                        anchors.right: parent.right
                        height: 1
                        color: "#2b3142"
                    }

                    DrawerButton {
                        visible: !modelData.isSeparator
                        anchors.fill: parent
                        text: modelData.text || ""
                        disabled: !modelData.enabled
                        active: modelData.checkState === Qt.Checked
                        leading: {
                            if (modelData.buttonType === QsMenuButtonType.RadioButton)
                                return modelData.checkState === Qt.Checked ? "●" : "○"
                            if (modelData.buttonType === QsMenuButtonType.CheckBox)
                                return modelData.checkState === Qt.Checked ? "☑" : "☐"
                            return ""
                        }
                        trailing: modelData.hasChildren ? "›" : ""
                        onClicked: {
                            if (modelData.hasChildren) {
                                const next = drawer.sniMenuStack.slice()
                                next.push(modelData)
                                drawer.sniMenuStack = next
                            } else {
                                modelData.triggered()
                                drawer.closeRequested()
                                drawer.hideShellRequested()
                            }
                        }
                    }
                }
            }
        }
    }
}
