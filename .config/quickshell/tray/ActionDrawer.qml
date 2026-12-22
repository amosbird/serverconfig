import QtQuick
import QtQuick.Layouts
import Quickshell

Rectangle {
    id: drawer

    required property var backend
    required property date nowDate
    // "" | "fcitx5" | "network" | "bluetooth" | "gpu" | "battery" | "clock" | "sni"
    property string mode: ""
    property var sniItem: null
    property var sniMenuStack: []
    property string sniTitle: ""

    signal closeRequested()
    signal hideShellRequested()

    property int calYear: nowDate.getFullYear()
    property int calMonth: nowDate.getMonth() // 0..11

    onModeChanged: {
        if (mode === "clock") {
            calYear = nowDate.getFullYear()
            calMonth = nowDate.getMonth()
        }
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
        if (mode === "clock") return 460
        if (mode === "sni") return 260
        if (mode === "bluetooth") return 300
        return 280
    }
    implicitHeight: visible ? contentCol.implicitHeight + 20 : 0
    radius: 10
    color: "#181b24"
    border.color: "#31384c"
    border.width: 1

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
            cells.push({
                day: day,
                current: current,
                isToday: isToday,
                iso: y + "-" + pad2(m + 1) + "-" + pad2(day)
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
                            visible: modelData.battery !== null && modelData.battery !== undefined
                            text: (modelData.battery !== null && modelData.battery !== undefined) ? (modelData.battery + "%") : ""
                            color: "#7ad6b0"
                            font.pixelSize: 11
                            font.bold: true
                        }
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

        // ---------- CLOCK + CALENDAR ----------
        RowLayout {
            visible: drawer.mode === "clock"
            Layout.fillWidth: true
            spacing: 14

            // Left: month calendar
            ColumnLayout {
                Layout.preferredWidth: 210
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
                    rowSpacing: 2
                    columnSpacing: 2
                    Layout.fillWidth: true

                    Repeater {
                        model: ["一", "二", "三", "四", "五", "六", "日"]
                        Text {
                            required property string modelData
                            text: modelData
                            color: "#7f89a0"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 10
                            horizontalAlignment: Text.AlignHCenter
                            Layout.fillWidth: true
                        }
                    }

                    Repeater {
                        model: drawer.calendarCells(drawer.calYear, drawer.calMonth)
                        Rectangle {
                            required property var modelData
                            Layout.fillWidth: true
                            implicitHeight: 22
                            radius: 5
                            color: {
                                if (modelData.isToday) return "#2f7de1"
                                if (dayMa.containsMouse) return "#2a3142"
                                return "transparent"
                            }

                            Text {
                                anchors.centerIn: parent
                                text: modelData.day
                                color: modelData.isToday ? "#ffffff" : (modelData.current ? "#dde3f0" : "#555d72")
                                font.pixelSize: 11
                                font.bold: modelData.isToday
                            }

                            MouseArea {
                                id: dayMa
                                anchors.fill: parent
                                hoverEnabled: true
                                cursorShape: Qt.PointingHandCursor
                                onClicked: drawer.backend.copyText(modelData.iso, "Copied " + modelData.iso)
                            }
                        }
                    }
                }
            }

            // Right: details + 5 copy actions
            ColumnLayout {
                Layout.fillWidth: true
                Layout.alignment: Qt.AlignTop
                spacing: 3

                readonly property string isoDate: drawer.nowDate.getFullYear() + "-" + drawer.pad2(drawer.nowDate.getMonth() + 1) + "-" + drawer.pad2(drawer.nowDate.getDate())
                readonly property string hms: drawer.pad2(drawer.nowDate.getHours()) + ":" + drawer.pad2(drawer.nowDate.getMinutes()) + ":" + drawer.pad2(drawer.nowDate.getSeconds())
                readonly property string isoFull: isoDate + "T" + hms + drawer.formatIsoOffset(drawer.nowDate)
                readonly property string unixStr: "" + Math.floor(drawer.nowDate.getTime() / 1000)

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
