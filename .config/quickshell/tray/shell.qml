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

    WindowDock {
        id: windowDock
        backend: backend
        clock: clock
        thirdPartyItems: shellRoot.thirdPartyItems
        trayOpen: shellRoot.trayOpen
    }

    SystemClock {
        id: clock
        precision: (drawerMode === "clock" || windowDock.clockDrawerOpen)
            ? SystemClock.Seconds
            : SystemClock.Minutes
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

                TrayIconsRow {
                    id: iconRow
                    anchors.centerIn: parent
                    backend: backend
                    clock: clock
                    thirdPartyItems: shellRoot.thirdPartyItems
                    activeDrawerMode: shellRoot.drawerMode
                    activeSniItem: drawer.sniItem
                    tileSize: 48
                    clockWidth: 104
                    tileRadius: 9
                    hideOnSniLeftClick: true
                    onEnterTip: (item, lines) => shellRoot.enterTip(item, lines)
                    onLeaveTip: item => shellRoot.leaveTip(item)
                    onToggleDrawer: (mode, item) => shellRoot.toggleDrawer(mode, item)
                    onOpenSniDrawer: (sniItem, item) => shellRoot.openSniDrawer(sniItem, item)
                    onHideShellRequested: shellRoot.hideTray()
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
