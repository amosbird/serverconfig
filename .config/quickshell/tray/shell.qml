import QtQuick
import QtQuick.Layouts
import QtQuick.Window
import Quickshell
import Quickshell.Io
import Quickshell.Services.SystemTray

ShellRoot {
    id: shellRoot

    property bool trayOpen: false
    property bool focusArmed: false

    // Hover tooltip state (rendered in an independent PopupWindow — never resizes the bar)
    property var hoveredItem: null
    property var hoveredLines: []
    property bool tooltipShown: false

    onHoveredItemChanged: {
        if (tipWin.visible && hoveredItem) {
            tipWin.anchor.updateAnchor()
        }
    }

    // Click popover / menu state (also rendered in an independent PopupWindow)
    property string drawerMode: ""
    property var drawerAnchorItem: null

    onDrawerAnchorItemChanged: {
        if (popoverWin.visible && drawerAnchorItem) {
            popoverWin.anchor.updateAnchor()
        }
    }

    Timer {
        id: focusArmTimer
        interval: 300
        onTriggered: shellRoot.focusArmed = true
    }

    Timer {
        id: tooltipShowTimer
        interval: 420
        onTriggered: {
            if (shellRoot.trayOpen && shellRoot.drawerMode === "" && shellRoot.hoveredItem && shellRoot.hoveredLines.length > 0) {
                shellRoot.tooltipShown = true
            }
        }
    }

    Timer {
        id: tooltipHideTimer
        interval: 90
        onTriggered: {
            shellRoot.tooltipShown = false
            shellRoot.hoveredItem = null
            shellRoot.hoveredLines = []
        }
    }

    Timer {
        id: focusCheckTimer
        interval: 120
        onTriggered: {
            if (!shellRoot.trayOpen || !shellRoot.focusArmed)
                return
            if (!keyScope.Window.active && !popoverScope.Window.active) {
                shellRoot.hideTray()
            }
        }
    }

    Backend {
        id: backend
    }

    SystemClock {
        id: clock
        precision: drawerMode === "clock" ? SystemClock.Seconds : SystemClock.Minutes
    }

    function pad2(n) { return n < 10 ? ("0" + n) : ("" + n) }

    function dateLabelZh(d) {
        const names = ["日", "一", "二", "三", "四", "五", "六"]
        return (d.getMonth() + 1) + "月" + d.getDate() + "日 周" + names[d.getDay()]
    }

    function dayProgress(d) {
        const secs = d.getHours() * 3600 + d.getMinutes() * 60 + d.getSeconds()
        return Math.max(0, Math.min(1, secs / 86400.0))
    }

    function clockTooltip(d) {
        const names = ["日", "一", "二", "三", "四", "五", "六"]
        const isoDate = d.getFullYear() + "-" + pad2(d.getMonth() + 1) + "-" + pad2(d.getDate())
        const hms = pad2(d.getHours()) + ":" + pad2(d.getMinutes()) + ":" + pad2(d.getSeconds())
        return [
            isoDate + " 周" + names[d.getDay()] + "  ·  " + hms,
            "点击打开日历与时间戳复制"
        ]
    }

    function enterTip(anchorItem, lines) {
        if (!lines || lines.length === 0 || drawerMode !== "")
            return
        tooltipHideTimer.stop()
        hoveredItem = anchorItem
        hoveredLines = lines
        if (!tooltipShown) {
            tooltipShowTimer.restart()
        }
    }

    function leaveTip(anchorItem) {
        if (hoveredItem !== anchorItem)
            return
        tooltipShowTimer.stop()
        tooltipHideTimer.restart()
    }

    function clearTip() {
        tooltipShowTimer.stop()
        tooltipHideTimer.stop()
        tooltipShown = false
        hoveredItem = null
        hoveredLines = []
    }

    function closeDrawer() {
        drawerMode = ""
        drawerAnchorItem = null
    }

    function toggleDrawer(name, anchorItem) {
        clearTip()
        if (drawerMode === name) {
            closeDrawer()
        } else {
            drawerAnchorItem = anchorItem
            drawerMode = name
        }
    }

    function openSniDrawer(sniItem, anchorItem) {
        clearTip()
        if (drawerMode === "sni" && drawer.sniItem === sniItem) {
            closeDrawer()
        } else {
            drawerAnchorItem = anchorItem
            drawer.openSniMenu(sniItem)
            drawerMode = "sni"
        }
    }

    function showTray() {
        closeDrawer()
        clearTip()
        focusArmed = false
        backend.refreshAll()
        trayOpen = true
        focusArmTimer.restart()
    }

    function hideTray() {
        focusArmTimer.stop()
        focusCheckTimer.stop()
        focusArmed = false
        closeDrawer()
        clearTip()
        trayOpen = false
    }

    function toggleTray() {
        if (trayOpen) hideTray()
        else showTray()
    }

    IpcHandler {
        target: "tray"

        function toggle(): void {
            shellRoot.toggleTray()
        }

        function show(): void {
            shellRoot.showTray()
        }

        function hide(): void {
            shellRoot.hideTray()
        }

        function status(): string {
            return shellRoot.trayOpen ? "visible" : "hidden"
        }
    }

    // Filter out Fcitx (rendered by our dedicated fcitx5 card on the right).
    readonly property var thirdPartyItems: {
        const out = []
        const vals = SystemTray.items.values
        for (let i = 0; i < vals.length; i++) {
            const it = vals[i]
            if (!it) continue
            const idLower = (it.id || "").toLowerCase()
            if (idLower === "fcitx" || idLower === "fcitx5")
                continue
            out.push(it)
        }
        return out
    }

    // ---------- MAIN DOCK BAR (strictly fixed single-row height — NEVER jitters) ----------
    FloatingWindow {
        id: win
        title: "quickshell-tray"
        visible: shellRoot.trayOpen
        color: "transparent"

        readonly property int barW: Math.max(120, Math.ceil(iconRow.implicitWidth) + 20)
        readonly property int barH: 68

        implicitWidth: barW
        implicitHeight: barH
        minimumSize: Qt.size(barW, barH)
        maximumSize: Qt.size(barW, barH)

        FocusScope {
            id: keyScope
            anchors.fill: parent
            focus: true

            property bool winActive: Window.active
            onWinActiveChanged: {
                if (!winActive && shellRoot.trayOpen && shellRoot.focusArmed) {
                    focusCheckTimer.restart()
                }
            }

            Keys.onEscapePressed: {
                if (shellRoot.drawerMode !== "") {
                    shellRoot.closeDrawer()
                } else {
                    shellRoot.hideTray()
                }
            }

            Rectangle {
                id: dockFrame
                anchors.fill: parent
                radius: 12
                color: "#181b24"
                border.color: "#31384c"
                border.width: 1

                RowLayout {
                    id: iconRow
                    anchors.centerIn: parent
                    spacing: 6

                    // Left: native SNI third-party tray icons
                    Repeater {
                        model: shellRoot.thirdPartyItems
                        delegate: Rectangle {
                            id: sniTile
                            required property var modelData
                            readonly property var item: modelData
                            readonly property bool isActiveMenu: shellRoot.drawerMode === "sni" && drawer.sniItem === item

                            implicitWidth: 48
                            implicitHeight: 48
                            radius: 9
                            color: isActiveMenu ? "#2a3b57" : (sniMa.containsMouse ? "#282e3f" : "#212532")
                            border.color: isActiveMenu ? "#5c9dff" : (sniMa.containsMouse ? "#4c5672" : "#2c3244")
                            border.width: 1

                            Image {
                                anchors.centerIn: parent
                                width: 30
                                height: 30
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
                                    shellRoot.enterTip(sniTile, lines)
                                }
                                onExited: shellRoot.leaveTip(sniTile)

                                onClicked: mouse => {
                                    if (mouse.button === Qt.MiddleButton) {
                                        item.secondaryActivate()
                                    } else if (mouse.button === Qt.RightButton || item.onlyMenu) {
                                        if (item.hasMenu && item.menu) {
                                            shellRoot.openSniDrawer(item, sniTile)
                                        } else {
                                            item.activate()
                                        }
                                    } else {
                                        item.activate()
                                        shellRoot.hideTray()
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
                        visible: shellRoot.thirdPartyItems.length > 0
                        implicitWidth: 1
                        implicitHeight: 32
                        color: "#32384c"
                        Layout.leftMargin: 2
                        Layout.rightMargin: 2
                    }

                    // 1. FCITX5 CARD
                    Rectangle {
                        id: fcitxTile
                        implicitWidth: 48
                        implicitHeight: 48
                        radius: 9
                        color: backend.fcitx5.color || "#737580"
                        border.color: shellRoot.drawerMode === "fcitx5" ? "#ffffff" : (fcMa.containsMouse ? "#d0ffffff" : "#22ffffff")
                        border.width: 1

                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            y: 4
                            text: backend.fcitx5.label || "—"
                            color: "#f5ffffff"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 22
                            font.bold: true
                        }
                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 4
                            width: parent.width - 6
                            horizontalAlignment: Text.AlignHCenter
                            elide: Text.ElideRight
                            text: backend.fcitx5.sublabel || "off"
                            color: "#d0ffffff"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 10
                            font.weight: Font.Medium
                        }

                        MouseArea {
                            id: fcMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: shellRoot.enterTip(fcitxTile, backend.fcitx5.tooltip || [])
                            onExited: shellRoot.leaveTip(fcitxTile)
                            onClicked: mouse => {
                                if (mouse.button === Qt.RightButton) {
                                    shellRoot.toggleDrawer("fcitx5", fcitxTile)
                                } else {
                                    backend.send({ action: "fcitx5.toggle" })
                                }
                            }
                        }
                    }

                    // 2. NETWORK CARD
                    Rectangle {
                        id: netTile
                        implicitWidth: 48
                        implicitHeight: 48
                        radius: 9
                        color: backend.network.color || "#4d525c"
                        border.color: shellRoot.drawerMode === "network" ? "#ffffff" : (netMa.containsMouse ? "#d0ffffff" : "#22ffffff")
                        border.width: 1

                        GlyphCanvas {
                            anchors.top: parent.top
                            anchors.topMargin: 2
                            anchors.horizontalCenter: parent.horizontalCenter
                            width: 48
                            height: 26
                            kind: "network"
                            state: backend.network
                        }
                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 4
                            width: parent.width - 6
                            horizontalAlignment: Text.AlignHCenter
                            elide: Text.ElideRight
                            text: backend.network.label || "OFF"
                            color: "#f2ffffff"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: (backend.network.label || "").length > 6 ? 8 : 10
                            font.bold: true
                        }

                        MouseArea {
                            id: netMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: shellRoot.enterTip(netTile, backend.network.tooltip || [])
                            onExited: shellRoot.leaveTip(netTile)
                            onClicked: mouse => {
                                if (mouse.button === Qt.LeftButton && backend.network.portal_url) {
                                    backend.send({ action: "network.portal" })
                                    shellRoot.hideTray()
                                } else {
                                    shellRoot.toggleDrawer("network", netTile)
                                }
                            }
                        }
                    }

                    // 3. BLUETOOTH CARD
                    Rectangle {
                        id: btTile
                        implicitWidth: 48
                        implicitHeight: 48
                        radius: 9
                        color: backend.bluetooth.color || "#4d525c"
                        border.color: shellRoot.drawerMode === "bluetooth" ? "#ffffff" : (btMa.containsMouse ? "#d0ffffff" : "#22ffffff")
                        border.width: 1

                        GlyphCanvas {
                            anchors.top: parent.top
                            anchors.topMargin: 2
                            anchors.horizontalCenter: parent.horizontalCenter
                            width: 48
                            height: 26
                            kind: "bluetooth"
                            state: backend.bluetooth
                        }
                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 4
                            text: backend.bluetooth.label || "OFF"
                            color: "#ffffff"
                            font.family: "Sans"
                            font.pixelSize: (backend.bluetooth.label || "").length > 3 ? 11 : 13
                            font.bold: true
                        }

                        MouseArea {
                            id: btMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: shellRoot.enterTip(btTile, backend.bluetooth.tooltip || [])
                            onExited: shellRoot.leaveTip(btTile)
                            onClicked: shellRoot.toggleDrawer("bluetooth", btTile)
                        }
                    }

                    // 4. GPU CARD
                    Rectangle {
                        id: gpuTile
                        implicitWidth: 48
                        implicitHeight: 48
                        radius: 9
                        color: backend.gpu.color || "#4d525c"
                        border.color: shellRoot.drawerMode === "gpu" ? "#ffffff" : (gpuMa.containsMouse ? "#d0ffffff" : "#22ffffff")
                        border.width: 1

                        GlyphCanvas {
                            anchors.top: parent.top
                            anchors.topMargin: 2
                            anchors.horizontalCenter: parent.horizontalCenter
                            width: 48
                            height: 26
                            kind: "gpu"
                            state: backend.gpu
                        }
                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 4
                            text: backend.gpu.label || "--"
                            color: "#ffffff"
                            font.family: "Sans"
                            font.pixelSize: (backend.gpu.label || "").length < 3 ? 14 : 12
                            font.bold: true
                        }

                        MouseArea {
                            id: gpuMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: shellRoot.enterTip(gpuTile, backend.gpu.tooltip || [])
                            onExited: shellRoot.leaveTip(gpuTile)
                            onClicked: shellRoot.toggleDrawer("gpu", gpuTile)
                        }
                    }

                    // 5. BATTERY CARD
                    Rectangle {
                        id: batTile
                        implicitWidth: 48
                        implicitHeight: 48
                        radius: 9
                        color: backend.battery.color || "#4d525c"
                        border.color: shellRoot.drawerMode === "battery" ? "#ffffff" : (batMa.containsMouse ? "#d0ffffff" : "#22ffffff")
                        border.width: 1

                        GlyphCanvas {
                            anchors.top: parent.top
                            anchors.topMargin: 2
                            anchors.horizontalCenter: parent.horizontalCenter
                            width: 48
                            height: 26
                            kind: "battery"
                            state: backend.battery
                        }
                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 4
                            text: backend.battery.label || "--"
                            color: "#ffffff"
                            font.family: "Sans"
                            font.pixelSize: (backend.battery.label || "").length < 3 ? 14 : 12
                            font.bold: true
                        }

                        MouseArea {
                            id: batMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: shellRoot.enterTip(batTile, backend.battery.tooltip || [])
                            onExited: shellRoot.leaveTip(batTile)
                            onClicked: shellRoot.toggleDrawer("battery", batTile)
                        }
                    }

                    // 6. CLOCK CARD (single seamless wide card)
                    Rectangle {
                        id: clockTile
                        implicitWidth: 104
                        implicitHeight: 48
                        radius: 9
                        border.color: shellRoot.drawerMode === "clock" ? "#7cc4ff" : (clkMa.containsMouse ? "#a8ffffff" : "#2d3448")
                        border.width: 1
                        gradient: Gradient {
                            GradientStop { position: 0.0; color: "#303645" }
                            GradientStop { position: 1.0; color: "#191c26" }
                        }

                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            y: 3
                            text: shellRoot.pad2(clock.hours) + ":" + shellRoot.pad2(clock.minutes)
                            color: "#f7ffffff"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 21
                            font.bold: true
                        }
                        Text {
                            anchors.horizontalCenter: parent.horizontalCenter
                            y: 26
                            text: shellRoot.dateLabelZh(clock.date)
                            color: "#c4ffffff"
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 11
                            font.weight: Font.Medium
                        }
                        Rectangle {
                            anchors.horizontalCenter: parent.horizontalCenter
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 4
                            width: 80
                            height: 3
                            radius: 2
                            color: "#29ffffff"

                            Rectangle {
                                anchors.left: parent.left
                                anchors.top: parent.top
                                anchors.bottom: parent.bottom
                                width: Math.max(2, parent.width * shellRoot.dayProgress(clock.date))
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
                            onEntered: shellRoot.enterTip(clockTile, shellRoot.clockTooltip(clock.date))
                            onExited: shellRoot.leaveTip(clockTile)
                            onClicked: shellRoot.toggleDrawer("clock", clockTile)
                        }
                    }
                }
            }
        }
    }

    // ---------- FLOATING HOVER TOOLTIP (independent PopupWindow, delayed, zero bar jitter) ----------
    PopupWindow {
        id: tipWin
        visible: shellRoot.trayOpen && shellRoot.tooltipShown && shellRoot.drawerMode === "" && shellRoot.hoveredItem !== null && shellRoot.hoveredLines.length > 0
        color: "transparent"
        grabFocus: false

        anchor.item: shellRoot.hoveredItem ? shellRoot.hoveredItem : dockFrame
        anchor.edges: Edges.Bottom
        anchor.gravity: Edges.Bottom
        anchor.margins.top: 8
        anchor.adjustment: PopupAdjustment.Slide

        implicitWidth: Math.ceil(tipCol.implicitWidth) + 20
        implicitHeight: Math.ceil(tipCol.implicitHeight) + 14

        Rectangle {
            anchors.fill: parent
            radius: 8
            color: "#151822"
            border.color: "#333a4f"
            border.width: 1

            ColumnLayout {
                id: tipCol
                anchors.centerIn: parent
                spacing: 2

                Repeater {
                    model: shellRoot.hoveredLines
                    Text {
                        required property string modelData
                        required property int index
                        text: modelData
                        color: index === 0 ? "#eef2f9" : "#9aa4ba"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 11
                        font.bold: index === 0
                    }
                }
            }
        }
    }

    // ---------- FLOATING CLICK POPOVER / CALENDAR / DBUSMENU (independent PopupWindow) ----------
    PopupWindow {
        id: popoverWin
        visible: shellRoot.trayOpen && shellRoot.drawerMode !== "" && shellRoot.drawerAnchorItem !== null
        color: "transparent"
        grabFocus: true

        anchor.item: shellRoot.drawerAnchorItem ? shellRoot.drawerAnchorItem : dockFrame
        anchor.edges: Edges.Bottom
        anchor.gravity: Edges.Bottom
        anchor.margins.top: 8
        anchor.adjustment: PopupAdjustment.Slide

        implicitWidth: Math.ceil(drawer.implicitWidth)
        implicitHeight: Math.ceil(drawer.implicitHeight)

        onClosed: shellRoot.closeDrawer()

        FocusScope {
            id: popoverScope
            anchors.fill: parent
            focus: true
            Keys.onEscapePressed: shellRoot.closeDrawer()

            property bool winActive: Window.active
            onWinActiveChanged: {
                if (!winActive && shellRoot.trayOpen && shellRoot.focusArmed) {
                    focusCheckTimer.restart()
                }
            }

            ActionDrawer {
                id: drawer
                anchors.fill: parent
                backend: backend
                nowDate: clock.date
                mode: shellRoot.drawerMode
                onCloseRequested: shellRoot.closeDrawer()
                onHideShellRequested: shellRoot.hideTray()
            }
        }
    }

    // ---------- BRIEF FLOATING TOAST (e.g. "Copied: ...") ----------
    PopupWindow {
        id: toastWin
        visible: shellRoot.trayOpen && backend.toastText !== ""
        color: "transparent"
        grabFocus: false

        anchor.item: dockFrame
        anchor.edges: Edges.Top
        anchor.gravity: Edges.Top
        anchor.margins.bottom: 8

        implicitWidth: Math.ceil(toastLabel.implicitWidth) + 22
        implicitHeight: Math.ceil(toastLabel.implicitHeight) + 12

        Rectangle {
            anchors.fill: parent
            radius: 7
            color: "#1a3b2e"
            border.color: "#2f8f66"
            border.width: 1

            Text {
                id: toastLabel
                anchors.centerIn: parent
                text: backend.toastText
                color: "#9ef5cc"
                font.family: "Noto Sans CJK SC"
                font.pixelSize: 11
                font.bold: true
            }
        }
    }
}
