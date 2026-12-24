import QtQuick
import QtQuick.Layouts

RowLayout {
    id: rowRoot

    required property var backend
    required property var clock
    required property var thirdPartyItems
    property string activeDrawerMode: ""
    property var activeSniItem: null
    property int tileSize: 48
    property int clockWidth: 104
    property int tileRadius: 9
    property bool hideOnSniLeftClick: true

    signal enterTip(var item, var lines)
    signal leaveTip(var item)
    signal toggleDrawer(string mode, var item)
    signal openSniDrawer(var sniItem, var item)
    signal hideShellRequested()

    readonly property bool compact: tileSize <= 38
    readonly property int glyphHeight: compact ? 19 : 26
    readonly property int labelBottomMargin: compact ? 2 : 4

    spacing: compact ? 4 : 6

    function pad2(n) { return n < 10 ? ("0" + n) : ("" + n) }

    function dateLabelZh(d) {
        if (!d) return ""
        const names = ["日", "一", "二", "三", "四", "五", "六"]
        return (d.getMonth() + 1) + "月" + d.getDate() + "日 周" + names[d.getDay()]
    }

    function dayProgress(d) {
        if (!d) return 0
        const secs = d.getHours() * 3600 + d.getMinutes() * 60 + d.getSeconds()
        return Math.max(0, Math.min(1, secs / 86400.0))
    }

    function clockTooltip(d) {
        if (!d) return []
        const names = ["日", "一", "二", "三", "四", "五", "六"]
        const isoDate = d.getFullYear() + "-" + pad2(d.getMonth() + 1) + "-" + pad2(d.getDate())
        const hms = pad2(d.getHours()) + ":" + pad2(d.getMinutes()) + ":" + pad2(d.getSeconds())
        return [
            isoDate + " 周" + names[d.getDay()] + "  ·  " + hms,
            "点击打开日历与时间戳复制"
        ]
    }

    // Native SNI third-party tray icons
    Repeater {
        model: rowRoot.thirdPartyItems
        delegate: Rectangle {
            id: sniTile
            required property var modelData
            readonly property var item: modelData
            readonly property bool isActiveMenu: rowRoot.activeDrawerMode === "sni" && rowRoot.activeSniItem === item

            implicitWidth: rowRoot.tileSize
            implicitHeight: rowRoot.tileSize
            radius: rowRoot.tileRadius
            color: isActiveMenu ? "#2a3b57" : (sniMa.containsMouse ? "#282e3f" : "#212532")
            border.color: isActiveMenu ? "#5c9dff" : (sniMa.containsMouse ? "#4c5672" : "#2c3244")
            border.width: 1

            Image {
                anchors.centerIn: parent
                width: rowRoot.compact ? 22 : 30
                height: rowRoot.compact ? 22 : 30
                source: item.icon || ""
                sourceSize.width: 64
                sourceSize.height: 64
                fillMode: Image.PreserveAspectFit
                smooth: true
                mipmap: true
            }

            MouseArea {
                id: sniMa
                anchors.fill: parent
                hoverEnabled: true
                acceptedButtons: Qt.LeftButton | Qt.RightButton | Qt.MiddleButton
                cursorShape: Qt.PointingHandCursor

                onEntered: {
                    const lines = []
                    const title = item.tooltipTitle || item.title || item.id || ""
                    if (title) lines.push(title)
                    if (item.tooltipDescription && item.tooltipDescription !== title)
                        lines.push(item.tooltipDescription)
                    rowRoot.enterTip(sniTile, lines)
                }
                onExited: rowRoot.leaveTip(sniTile)

                onClicked: mouse => {
                    if (mouse.button === Qt.MiddleButton) {
                        item.secondaryActivate()
                    } else if (mouse.button === Qt.RightButton || item.onlyMenu) {
                        if (item.hasMenu && item.menu) {
                            rowRoot.openSniDrawer(item, sniTile)
                        } else {
                            item.activate()
                        }
                    } else {
                        item.activate()
                        if (rowRoot.hideOnSniLeftClick) {
                            rowRoot.hideShellRequested()
                        }
                    }
                }

                onWheel: wheel => {
                    const horiz = Math.abs(wheel.angleDelta.x) > Math.abs(wheel.angleDelta.y)
                    const delta = horiz ? wheel.angleDelta.x : wheel.angleDelta.y
                    item.scroll(delta, horiz)
                }
            }
        }
    }

    // Subtle divider when third-party SNI icons are present
    Rectangle {
        visible: rowRoot.thirdPartyItems.length > 0
        implicitWidth: 1
        implicitHeight: rowRoot.compact ? 24 : 32
        color: "#32384c"
        Layout.leftMargin: 2
        Layout.rightMargin: 2
    }

    // 1. FCITX5 CARD
    Rectangle {
        id: fcitxTile
        implicitWidth: rowRoot.tileSize
        implicitHeight: rowRoot.tileSize
        radius: rowRoot.tileRadius
        color: rowRoot.backend.fcitx5.color || "#737580"
        border.color: rowRoot.activeDrawerMode === "fcitx5" ? "#ffffff" : (fcMa.containsMouse ? "#d0ffffff" : "#22ffffff")
        border.width: 1

        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            y: rowRoot.compact ? 2 : 4
            text: rowRoot.backend.fcitx5.label || "—"
            color: "#f5ffffff"
            font.family: "Noto Sans CJK SC"
            font.pixelSize: rowRoot.compact ? 16 : 22
            font.bold: true
        }
        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            anchors.bottom: parent.bottom
            anchors.bottomMargin: rowRoot.labelBottomMargin
            width: parent.width - 4
            horizontalAlignment: Text.AlignHCenter
            elide: Text.ElideRight
            text: rowRoot.backend.fcitx5.sublabel || "off"
            color: "#d0ffffff"
            font.family: "Noto Sans CJK SC"
            font.pixelSize: rowRoot.compact ? 8 : 10
            font.weight: Font.Medium
        }

        MouseArea {
            id: fcMa
            anchors.fill: parent
            hoverEnabled: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            cursorShape: Qt.PointingHandCursor
            onEntered: rowRoot.enterTip(fcitxTile, rowRoot.backend.fcitx5.tooltip || [])
            onExited: rowRoot.leaveTip(fcitxTile)
            onClicked: mouse => {
                if (mouse.button === Qt.RightButton) {
                    rowRoot.toggleDrawer("fcitx5", fcitxTile)
                } else {
                    rowRoot.backend.send({ action: "fcitx5.toggle" })
                }
            }
        }
    }

    // 2. NETWORK CARD
    Rectangle {
        id: netTile
        implicitWidth: rowRoot.tileSize
        implicitHeight: rowRoot.tileSize
        radius: rowRoot.tileRadius
        color: rowRoot.backend.network.color || "#4d525c"
        border.color: rowRoot.activeDrawerMode === "network" ? "#ffffff" : (netMa.containsMouse ? "#d0ffffff" : "#22ffffff")
        border.width: 1

        GlyphCanvas {
            anchors.top: parent.top
            anchors.topMargin: rowRoot.compact ? 1 : 2
            anchors.horizontalCenter: parent.horizontalCenter
            width: rowRoot.tileSize
            height: rowRoot.glyphHeight
            kind: "network"
            state: rowRoot.backend.network
        }
        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            anchors.bottom: parent.bottom
            anchors.bottomMargin: rowRoot.labelBottomMargin
            width: parent.width - 4
            horizontalAlignment: Text.AlignHCenter
            elide: Text.ElideRight
            text: rowRoot.backend.network.label || "OFF"
            color: "#f2ffffff"
            font.family: "Noto Sans CJK SC"
            font.pixelSize: {
                const len = (rowRoot.backend.network.label || "").length
                if (rowRoot.compact) return len > 5 ? 7 : 8
                return len > 6 ? 8 : 10
            }
            font.bold: true
        }

        MouseArea {
            id: netMa
            anchors.fill: parent
            hoverEnabled: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            cursorShape: Qt.PointingHandCursor
            onEntered: rowRoot.enterTip(netTile, rowRoot.backend.network.tooltip || [])
            onExited: rowRoot.leaveTip(netTile)
            onClicked: mouse => {
                if (mouse.button === Qt.LeftButton && rowRoot.backend.network.portal_url) {
                    rowRoot.backend.send({ action: "network.portal" })
                    if (rowRoot.hideOnSniLeftClick) {
                        rowRoot.hideShellRequested()
                    }
                } else {
                    rowRoot.toggleDrawer("network", netTile)
                }
            }
        }
    }

    // 3. BLUETOOTH CARD
    Rectangle {
        id: btTile
        implicitWidth: rowRoot.tileSize
        implicitHeight: rowRoot.tileSize
        radius: rowRoot.tileRadius
        color: rowRoot.backend.bluetooth.color || "#4d525c"
        border.color: rowRoot.activeDrawerMode === "bluetooth" ? "#ffffff" : (btMa.containsMouse ? "#d0ffffff" : "#22ffffff")
        border.width: 1

        GlyphCanvas {
            anchors.top: parent.top
            anchors.topMargin: rowRoot.compact ? 1 : 2
            anchors.horizontalCenter: parent.horizontalCenter
            width: rowRoot.tileSize
            height: rowRoot.glyphHeight
            kind: "bluetooth"
            state: rowRoot.backend.bluetooth
        }
        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            anchors.bottom: parent.bottom
            anchors.bottomMargin: rowRoot.labelBottomMargin
            text: rowRoot.backend.bluetooth.label || "OFF"
            color: "#ffffff"
            font.family: "Sans"
            font.pixelSize: {
                const len = (rowRoot.backend.bluetooth.label || "").length
                if (rowRoot.compact) return len > 3 ? 8 : 10
                return len > 3 ? 11 : 13
            }
            font.bold: true
        }

        MouseArea {
            id: btMa
            anchors.fill: parent
            hoverEnabled: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            cursorShape: Qt.PointingHandCursor
            onEntered: rowRoot.enterTip(btTile, rowRoot.backend.bluetooth.tooltip || [])
            onExited: rowRoot.leaveTip(btTile)
            onClicked: rowRoot.toggleDrawer("bluetooth", btTile)
        }
    }

    // 4. GPU CARD
    Rectangle {
        id: gpuTile
        implicitWidth: rowRoot.tileSize
        implicitHeight: rowRoot.tileSize
        radius: rowRoot.tileRadius
        color: rowRoot.backend.gpu.color || "#4d525c"
        border.color: rowRoot.activeDrawerMode === "gpu" ? "#ffffff" : (gpuMa.containsMouse ? "#d0ffffff" : "#22ffffff")
        border.width: 1

        GlyphCanvas {
            anchors.top: parent.top
            anchors.topMargin: rowRoot.compact ? 1 : 2
            anchors.horizontalCenter: parent.horizontalCenter
            width: rowRoot.tileSize
            height: rowRoot.glyphHeight
            kind: "gpu"
            state: rowRoot.backend.gpu
        }
        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            anchors.bottom: parent.bottom
            anchors.bottomMargin: rowRoot.labelBottomMargin
            text: rowRoot.backend.gpu.label || "--"
            color: "#ffffff"
            font.family: "Sans"
            font.pixelSize: {
                const len = (rowRoot.backend.gpu.label || "").length
                if (rowRoot.compact) return len < 3 ? 10 : 9
                return len < 3 ? 14 : 12
            }
            font.bold: true
        }

        MouseArea {
            id: gpuMa
            anchors.fill: parent
            hoverEnabled: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            cursorShape: Qt.PointingHandCursor
            onEntered: rowRoot.enterTip(gpuTile, rowRoot.backend.gpu.tooltip || [])
            onExited: rowRoot.leaveTip(gpuTile)
            onClicked: rowRoot.toggleDrawer("gpu", gpuTile)
        }
    }

    // 5. BATTERY CARD
    Rectangle {
        id: batTile
        implicitWidth: rowRoot.tileSize
        implicitHeight: rowRoot.tileSize
        radius: rowRoot.tileRadius
        color: rowRoot.backend.battery.color || "#4d525c"
        border.color: rowRoot.activeDrawerMode === "battery" ? "#ffffff" : (batMa.containsMouse ? "#d0ffffff" : "#22ffffff")
        border.width: 1

        GlyphCanvas {
            anchors.top: parent.top
            anchors.topMargin: rowRoot.compact ? 1 : 2
            anchors.horizontalCenter: parent.horizontalCenter
            width: rowRoot.tileSize
            height: rowRoot.glyphHeight
            kind: "battery"
            state: rowRoot.backend.battery
        }
        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            anchors.bottom: parent.bottom
            anchors.bottomMargin: rowRoot.labelBottomMargin
            text: rowRoot.backend.battery.label || "--"
            color: "#ffffff"
            font.family: "Sans"
            font.pixelSize: {
                const len = (rowRoot.backend.battery.label || "").length
                if (rowRoot.compact) return len < 3 ? 10 : 9
                return len < 3 ? 14 : 12
            }
            font.bold: true
        }

        MouseArea {
            id: batMa
            anchors.fill: parent
            hoverEnabled: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            cursorShape: Qt.PointingHandCursor
            onEntered: rowRoot.enterTip(batTile, rowRoot.backend.battery.tooltip || [])
            onExited: rowRoot.leaveTip(batTile)
            onClicked: rowRoot.toggleDrawer("battery", batTile)
        }
    }

    // 6. CLOCK CARD (single seamless wide card — always last)
    Rectangle {
        id: clockTile
        implicitWidth: rowRoot.clockWidth
        implicitHeight: rowRoot.tileSize
        radius: rowRoot.tileRadius
        border.color: rowRoot.activeDrawerMode === "clock" ? "#7cc4ff" : (clkMa.containsMouse ? "#a8ffffff" : "#2d3448")
        border.width: 1
        gradient: Gradient {
            GradientStop { position: 0.0; color: "#303645" }
            GradientStop { position: 1.0; color: "#191c26" }
        }

        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            y: rowRoot.compact ? 1 : 3
            text: rowRoot.pad2(rowRoot.clock.hours) + ":" + rowRoot.pad2(rowRoot.clock.minutes)
            color: "#f7ffffff"
            font.family: "Noto Sans CJK SC"
            font.pixelSize: rowRoot.compact ? 15 : 21
            font.bold: true
        }
        Text {
            anchors.horizontalCenter: parent.horizontalCenter
            y: rowRoot.compact ? 18 : 26
            text: rowRoot.dateLabelZh(rowRoot.clock.date)
            color: "#c4ffffff"
            font.family: "Noto Sans CJK SC"
            font.pixelSize: rowRoot.compact ? 9 : 11
            font.weight: Font.Medium
        }
        Rectangle {
            anchors.horizontalCenter: parent.horizontalCenter
            anchors.bottom: parent.bottom
            anchors.bottomMargin: rowRoot.compact ? 3 : 4
            width: rowRoot.compact ? Math.max(48, rowRoot.clockWidth - 18) : 80
            height: rowRoot.compact ? 2.5 : 3
            radius: 1.5
            color: "#29ffffff"

            Rectangle {
                anchors.left: parent.left
                anchors.top: parent.top
                anchors.bottom: parent.bottom
                width: Math.max(2, parent.width * rowRoot.dayProgress(rowRoot.clock.date))
                radius: parent.radius
                color: "#5cb5f0"
            }
        }

        MouseArea {
            id: clkMa
            anchors.fill: parent
            hoverEnabled: true
            acceptedButtons: Qt.LeftButton | Qt.RightButton
            cursorShape: Qt.PointingHandCursor
            onEntered: rowRoot.enterTip(clockTile, rowRoot.clockTooltip(rowRoot.clock.date))
            onExited: rowRoot.leaveTip(clockTile)
            onClicked: rowRoot.toggleDrawer("clock", clockTile)
        }
    }
}
