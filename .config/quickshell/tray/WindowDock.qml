import QtQml
import QtQuick
import QtQuick.Layouts
import QtQuick.Window
import Quickshell

Scope {
    id: dockRoot
    required property var backend
    required property var clock
    required property var thirdPartyItems
    property bool clockDrawerOpen: false

    // Single warm persistent FloatingWindow state shared across screens (small card-sized surface,
    // zero 4K fullscreen compositing, zero GLX cold-start, atomic pre-map geometry so it opens at
    // final size & position in one shot, native X11 focus / Esc / single-click-outside dismissal).
    property string drawerMode: ""
    property bool popupMapped: false
    property bool popupFrameReady: false
    property bool warmingUp: false
    property bool drawerFocusArmed: false
    property bool tipSuppressed: false
    property var activeOverflowItems: []
    property var activeScreenObj: null
    property var activeAnchorItem: null
    readonly property int barHeight: 40
    readonly property int chipHeight: 30
    property int activeBarHeight: barHeight

    signal trayMetadataChanged()

    function activateSniItem(item) {
        if (!item) return
        item.activate()
        dockRoot.backend.send({ action: "dock.activate_sni", id: item.id || "" })
    }

    Timer {
        id: trayMetadataDebounce
        interval: 16
        onTriggered: dockRoot.trayMetadataChanged()
    }

    Instantiator {
        model: dockRoot.thirdPartyItems
        delegate: Connections {
            required property var modelData
            target: modelData
            ignoreUnknownSignals: true
            function onTitleChanged() {
                trayMetadataDebounce.restart()
            }
            function onTooltipTitleChanged() {
                trayMetadataDebounce.restart()
            }
        }
    }

    Timer {
        id: tipCooldownTimer
        interval: 550
        onTriggered: dockRoot.tipSuppressed = false
    }

    function computePopupSize() {
        if (drawerMode === "overflow") {
            const count = activeOverflowItems ? activeOverflowItems.length : 0
            const cols = Math.min(4, Math.max(1, count))
            const rows = Math.max(1, Math.ceil(count / cols))
            const gridW = cols * 58 + (cols - 1) * 6
            const gridH = rows * 52 + (rows - 1) * 6
            const contentW = Math.max(ovCol.implicitWidth, gridW)
            const contentH = Math.max(ovCol.implicitHeight, 16 + 8 + gridH)
            return {
                w: Math.max(168, Math.ceil(contentW) + 22),
                h: Math.max(72, Math.ceil(contentH) + 20)
            }
        }
        return {
            w: Math.max(240, Math.ceil(dockDrawer.implicitWidth)),
            h: Math.max(60, Math.ceil(dockDrawer.implicitHeight))
        }
    }

    function placePopupAtomic(pw, ph) {
        dockPopupWin.winW = pw
        dockPopupWin.winH = ph
        const w = dockPopupScope.Window.window
        const scr = activeScreenObj
        if (!w || !scr) return
        let cx = scr.x + scr.width - pw / 2 - 10
        if (activeAnchorItem && activeAnchorItem.parent) {
            const pt = activeAnchorItem.mapToItem(null, activeAnchorItem.width / 2, 0)
            cx = scr.x + pt.x
        }
        const minX = scr.x + 8
        const maxX = Math.max(minX, scr.x + scr.width - pw - 8)
        const tx = Math.round(Math.max(minX, Math.min(maxX, cx - pw / 2)))
        const ty = Math.round(Math.max(scr.y + 8, scr.y + scr.height - activeBarHeight - ph - 6))
        if (w.setGeometry) {
            w.setGeometry(tx, ty, pw, ph)
        } else {
            w.x = tx
            w.y = ty
        }
    }

    function popupWindow() {
        return dockPopupScope.Window.window || null
    }

    function setPopupOpacity(alpha) {
        const w = popupWindow()
        if (w) {
            w.opacity = alpha
        }
    }

    function finishWarmup() {
        warmupCutoffTimer.stop()
        if (!warmingUp) return
        warmingUp = false
        setPopupOpacity(0.0)
        if (drawerMode === "") {
            popupMapped = false
        }
    }

    Timer {
        id: warmupStartTimer
        interval: 350
        running: true
        repeat: false
        onTriggered: {
            if (dockRoot.drawerMode !== "" || dockRoot.popupMapped) return
            dockRoot.warmingUp = true
            dockPopupWin.winW = 2
            dockPopupWin.winH = 2
            dockRoot.setPopupOpacity(0.0)
            // FloatingWindow creates its backing QQuickWindow + QSGRenderThread only on first
            // visible=true; map a 2x2 fully transparent frame to pre-warm GLX/RHI/font atlas.
            dockRoot.popupMapped = true
            const w = dockRoot.popupWindow()
            if (w) {
                w.opacity = 0.0
                if (w.setGeometry) w.setGeometry(0, 0, 2, 2)
            }
            warmupCutoffTimer.restart()
        }
    }

    Timer {
        id: warmupCutoffTimer
        interval: 1500
        repeat: false
        onTriggered: dockRoot.finishWarmup()
    }

    Timer {
        id: popupRevealFallback
        interval: 260
        repeat: false
        onTriggered: {
            if (dockRoot.popupMapped && !dockRoot.warmingUp && dockRoot.drawerMode !== "") {
                dockRoot.popupFrameReady = true
                dockRoot.setPopupOpacity(1.0)
            }
        }
    }

    function commitAndShowPopup() {
        if (drawerMode === "") return
        const sz = computePopupSize()
        placePopupAtomic(sz.w, sz.h)
        if (!popupMapped) {
            // Keep X11 _NET_WM_WINDOW_OPACITY at 0 while mapping so picom never composites
            // an uninitialized GLX/VRAM backing pixmap before QSG swaps the real first frame.
            popupFrameReady = false
            setPopupOpacity(0.0)
            popupRevealFallback.restart()
            popupMapped = true
            // Re-assert geometry once mapped so Qt6 X11 never drops pre-create (x, y) on first show.
            Qt.callLater(() => {
                if (dockRoot.popupMapped && !dockRoot.warmingUp && dockRoot.drawerMode !== "") {
                    const s2 = dockRoot.computePopupSize()
                    dockRoot.placePopupAtomic(s2.w, s2.h)
                }
            })
        } else if (!popupFrameReady) {
            popupRevealFallback.restart()
        }
    }

    function closeDrawer() {
        const wasOpen = (drawerMode !== "" || popupMapped)
        const wasSysmon = (drawerMode === "sysmon")
        warmupStartTimer.stop()
        warmupCutoffTimer.stop()
        popupRevealFallback.stop()
        drawerArmTimer.stop()
        drawerFocusCheckTimer.stop()
        warmingUp = false
        popupFrameReady = false
        setPopupOpacity(0.0)
        popupMapped = false
        drawerFocusArmed = false
        drawerMode = ""
        activeAnchorItem = null
        activeScreenObj = null
        clockDrawerOpen = false
        if (wasOpen) {
            tipSuppressed = true
            tipCooldownTimer.restart()
        }
        if (wasSysmon) {
            backend.send({ action: "sysmon.detail", open: false })
        }
    }

    function toggleDrawer(name, screenObj, anchorItem, barH, overflowItems) {
        if (drawerMode === name && activeScreenObj === screenObj) {
            closeDrawer()
        } else {
            const wasSysmon = (drawerMode === "sysmon")
            warmupStartTimer.stop()
            warmupCutoffTimer.stop()
            if (warmingUp) {
                warmingUp = false
                popupFrameReady = false
                setPopupOpacity(0.0)
            }
            drawerFocusArmed = false
            tipSuppressed = true
            tipCooldownTimer.stop()
            activeScreenObj = screenObj
            activeAnchorItem = anchorItem
            activeBarHeight = barH || dockRoot.barHeight
            if (name === "overflow") {
                activeOverflowItems = overflowItems || []
            }
            drawerMode = name
            clockDrawerOpen = (name === "clock")
            drawerArmTimer.restart()
            if (name === "sysmon") {
                backend.send({ action: "sysmon.detail", open: true })
            } else if (wasSysmon) {
                backend.send({ action: "sysmon.detail", open: false })
            }
            Qt.callLater(commitAndShowPopup)
        }
    }

    function openSniDrawer(sniItem, screenObj, anchorItem, barH) {
        if (drawerMode === "sni" && dockDrawer.sniItem === sniItem
                && (!screenObj || activeScreenObj === screenObj)) {
            closeDrawer()
        } else {
            const wasSysmon = (drawerMode === "sysmon")
            warmupStartTimer.stop()
            warmupCutoffTimer.stop()
            if (warmingUp) {
                warmingUp = false
                popupFrameReady = false
                setPopupOpacity(0.0)
            }
            drawerFocusArmed = false
            tipSuppressed = true
            tipCooldownTimer.stop()
            if (screenObj) activeScreenObj = screenObj
            if (anchorItem) activeAnchorItem = anchorItem
            if (barH) activeBarHeight = barH
            dockDrawer.openSniMenu(sniItem)
            drawerMode = "sni"
            clockDrawerOpen = false
            drawerArmTimer.restart()
            if (wasSysmon) {
                backend.send({ action: "sysmon.detail", open: false })
            }
            Qt.callLater(commitAndShowPopup)
        }
    }

    Timer {
        id: drawerArmTimer
        interval: 220
        onTriggered: dockRoot.drawerFocusArmed = true
    }

    Timer {
        id: drawerFocusCheckTimer
        interval: 90
        onTriggered: {
            if (dockRoot.popupMapped && dockRoot.drawerFocusArmed && !dockPopupScope.Window.active) {
                dockRoot.closeDrawer()
            }
        }
    }

    // Single warm FloatingWindow for all bottom-bar popups (atomic pre-map placement above clicked chip)
    FloatingWindow {
        id: dockPopupWin
        title: "quickshell-dock-popup"
        visible: dockRoot.popupMapped
        color: "transparent"

        property int winW: 320
        property int winH: 200

        implicitWidth: winW
        implicitHeight: winH
        minimumSize: Qt.size(winW, winH)
        maximumSize: Qt.size(winW, winH)

        onWindowConnected: {
            const w = dockRoot.popupWindow()
            if (!w) return
            if (dockRoot.warmingUp) {
                w.opacity = 0.0
                if (w.setGeometry) w.setGeometry(0, 0, 2, 2)
            } else if (!dockRoot.popupFrameReady) {
                w.opacity = 0.0
                if (dockRoot.drawerMode !== "") {
                    const sz = dockRoot.computePopupSize()
                    dockRoot.placePopupAtomic(sz.w, sz.h)
                }
            }
        }

        Connections {
            target: dockPopupScope.Window.window
            ignoreUnknownSignals: true
            function onFrameSwapped() {
                if (dockRoot.warmingUp) {
                    Qt.callLater(dockRoot.finishWarmup)
                } else if (dockRoot.popupMapped && !dockRoot.popupFrameReady && dockRoot.drawerMode !== "") {
                    dockRoot.popupFrameReady = true
                    popupRevealFallback.stop()
                    Qt.callLater(() => {
                        if (dockRoot.popupMapped && !dockRoot.warmingUp && dockRoot.drawerMode !== "") {
                            dockRoot.setPopupOpacity(1.0)
                        }
                    })
                }
            }
        }

        // Only adjust if content size genuinely changes while already mapped (e.g. SNI submenu / BT list)
        Connections {
            target: dockDrawer
            function onImplicitWidthChanged() {
                if (!dockRoot.popupMapped || dockRoot.drawerMode === "" || dockRoot.drawerMode === "overflow") return
                const sz = dockRoot.computePopupSize()
                if (Math.abs(sz.w - dockPopupWin.winW) >= 2 || Math.abs(sz.h - dockPopupWin.winH) >= 2) {
                    dockRoot.placePopupAtomic(sz.w, sz.h)
                }
            }
            function onImplicitHeightChanged() {
                if (!dockRoot.popupMapped || dockRoot.drawerMode === "" || dockRoot.drawerMode === "overflow") return
                const sz = dockRoot.computePopupSize()
                if (Math.abs(sz.w - dockPopupWin.winW) >= 2 || Math.abs(sz.h - dockPopupWin.winH) >= 2) {
                    dockRoot.placePopupAtomic(sz.w, sz.h)
                }
            }
        }

        Connections {
            target: ovCol
            function onImplicitWidthChanged() {
                if (!dockRoot.popupMapped || dockRoot.drawerMode !== "overflow") return
                const sz = dockRoot.computePopupSize()
                if (Math.abs(sz.w - dockPopupWin.winW) >= 2 || Math.abs(sz.h - dockPopupWin.winH) >= 2) {
                    dockRoot.placePopupAtomic(sz.w, sz.h)
                }
            }
            function onImplicitHeightChanged() {
                if (!dockRoot.popupMapped || dockRoot.drawerMode !== "overflow") return
                const sz = dockRoot.computePopupSize()
                if (Math.abs(sz.w - dockPopupWin.winW) >= 2 || Math.abs(sz.h - dockPopupWin.winH) >= 2) {
                    dockRoot.placePopupAtomic(sz.w, sz.h)
                }
            }
        }

        FocusScope {
            id: dockPopupScope
            anchors.fill: parent
            focus: true

            property bool winActive: Window.active
            onWinActiveChanged: {
                if (winActive && dockRoot.drawerMode !== "") {
                    dockRoot.drawerFocusArmed = true
                    dockPopupScope.forceActiveFocus()
                } else if (!winActive && dockRoot.drawerMode !== "" && dockRoot.drawerFocusArmed) {
                    drawerFocusCheckTimer.restart()
                }
            }

            Keys.onEscapePressed: dockRoot.closeDrawer()
            Shortcut {
                sequences: ["Escape"]
                context: Qt.WindowShortcut
                onActivated: dockRoot.closeDrawer()
            }

            // Pre-warm QSG rounded-rect shader & CJK glyph atlas during the invisible 2x2 warmup frame
            Rectangle {
                visible: dockRoot.warmingUp
                anchors.fill: parent
                radius: 1
                color: "#1e2330"
                Text {
                    text: "全局系统托盘"
                    color: "#9ba8c4"
                    font.family: "Noto Sans CJK SC"
                    font.pixelSize: 11
                }
            }

            ActionDrawer {
                id: dockDrawer
                anchors.fill: parent
                backend: dockRoot.backend
                nowDate: dockRoot.clock.date
                mode: dockRoot.drawerMode === "overflow" ? "" : dockRoot.drawerMode
                onCloseRequested: dockRoot.closeDrawer()
                onHideShellRequested: dockRoot.closeDrawer()
            }

            Rectangle {
                id: overflowCard
                visible: dockRoot.drawerMode === "overflow"
                anchors.fill: parent
                radius: 10
                color: "#1e2330"
                border.color: "#3a445e"
                border.width: 1

                ColumnLayout {
                    id: ovCol
                    anchors.centerIn: parent
                    spacing: 8

                    Text {
                        text: "全局系统托盘 (" + dockRoot.activeOverflowItems.length + ")"
                        color: "#9ba8c4"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 11
                    }

                    GridLayout {
                        columns: Math.min(4, Math.max(1, dockRoot.activeOverflowItems.length))
                        columnSpacing: 6
                        rowSpacing: 6

                        Repeater {
                            model: dockRoot.activeOverflowItems
                            delegate: Rectangle {
                                id: ovTile
                                required property var modelData
                                readonly property var item: modelData

                                Layout.preferredWidth: 58
                                Layout.preferredHeight: 52
                                radius: 8
                                color: ovTileMa.containsMouse ? "#323c54" : "#272f42"
                                border.width: 1
                                border.color: ovTileMa.containsMouse ? "#5c76ab" : "#3a445e"

                                ColumnLayout {
                                    anchors.centerIn: parent
                                    width: parent.width - 8
                                    spacing: 4

                                    Image {
                                        Layout.alignment: Qt.AlignHCenter
                                        Layout.preferredWidth: 22
                                        Layout.preferredHeight: 22
                                        source: item.icon || ""
                                        sourceSize.width: 44
                                        sourceSize.height: 44
                                        fillMode: Image.PreserveAspectFit
                                        asynchronous: true
                                        cache: true
                                        smooth: true
                                        mipmap: true
                                    }

                                    Text {
                                        Layout.fillWidth: true
                                        horizontalAlignment: Text.AlignHCenter
                                        text: item.tooltipTitle || item.title || item.id || ""
                                        color: "#cdd6ea"
                                        font.family: "Noto Sans CJK SC"
                                        font.pixelSize: 10
                                        elide: Text.ElideRight
                                    }
                                }

                                MouseArea {
                                    id: ovTileMa
                                    anchors.fill: parent
                                    hoverEnabled: true
                                    acceptedButtons: Qt.LeftButton | Qt.RightButton | Qt.MiddleButton
                                    cursorShape: Qt.PointingHandCursor
                                    onClicked: mouse => {
                                        if (mouse.button === Qt.MiddleButton) {
                                            item.secondaryActivate()
                                            dockRoot.closeDrawer()
                                        } else if (mouse.button === Qt.RightButton || item.onlyMenu) {
                                            if (item.hasMenu && item.menu) {
                                                dockRoot.openSniDrawer(item)
                                            } else {
                                                dockRoot.activateSniItem(item)
                                                dockRoot.closeDrawer()
                                            }
                                        } else {
                                            dockRoot.activateSniItem(item)
                                            dockRoot.closeDrawer()
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    Variants {
        model: Quickshell.screens

        PanelWindow {
            id: panelWin
            required property var modelData

            screen: modelData
            anchors {
                left: true
                right: true
                bottom: true
            }
            margins {
                left: 0
                right: 0
                bottom: 0
            }
            exclusionMode: ExclusionMode.Ignore
            aboveWindows: true
            focusable: false
            color: "transparent"

            readonly property var screenState: {
                const list = (dockRoot.backend && dockRoot.backend.dock && dockRoot.backend.dock.screens)
                    ? dockRoot.backend.dock.screens : []
                if (list.length === 0)
                    return null
                if (list.length === 1 && Quickshell.screens.length === 1)
                    return list[0]
                const dpr = modelData.devicePixelRatio || 1
                const rx = Math.round(modelData.x)
                const ry = Math.round(modelData.y)
                const sx = Math.round(modelData.x * dpr)
                const sy = Math.round(modelData.y * dpr)
                const pw = Math.round(modelData.width * dpr)
                const ph = Math.round(modelData.height * dpr)
                const posMatches = s =>
                    (Math.abs(s.x - rx) <= 4 && Math.abs(s.y - ry) <= 4)
                    || (Math.abs(s.x - sx) <= 4 && Math.abs(s.y - sy) <= 4)
                const sizeMatches = s =>
                    s.width > 0 && s.height > 0
                    && Math.abs(s.width - pw) <= 4 && Math.abs(s.height - ph) <= 4
                for (let i = 0; i < list.length; i++) {
                    if (posMatches(list[i]) && sizeMatches(list[i]))
                        return list[i]
                }
                for (let i = 0; i < list.length; i++) {
                    if (posMatches(list[i]))
                        return list[i]
                }
                let uniqueSizeMatch = null
                let sizeMatchCount = 0
                for (let i = 0; i < list.length; i++) {
                    if (sizeMatches(list[i])) {
                        uniqueSizeMatch = list[i]
                        sizeMatchCount++
                    }
                }
                if (sizeMatchCount === 1)
                    return uniqueSizeMatch
                const scrIdx = Quickshell.screens.indexOf(modelData)
                return (scrIdx >= 0 && scrIdx < list.length) ? list[scrIdx] : null
            }

            readonly property var dockWindows: (screenState && screenState.windows) ? screenState.windows : []
            readonly property bool dockShown: !!(screenState && screenState.visible)
            readonly property string groupName: screenState ? (screenState.group || "") : ""
            readonly property string displayWsName: screenState ? (screenState.group_name || screenState.group_label || "") : ""
            readonly property string wsIconKind: screenState ? (screenState.group_icon_kind || "home") : "home"
            readonly property string wsIconPath: screenState ? (screenState.group_icon_path || "") : ""
            readonly property string wsColor: screenState ? (screenState.group_color || "#94a3b8") : "#94a3b8"
            readonly property color wsAccent: wsColor
            readonly property string wsMode: screenState ? (screenState.mode || "tiling") : "tiling"
            readonly property bool isDesktopMode: wsMode === "desktop"
            readonly property bool showCenterWindows: isDesktopMode || dockWindows.length >= 2

            // Stable sorted app signature so focus/title updates never rebuild SNI tray delegates.
            readonly property string dockAppsKey: {
                const seen = {}
                const apps = []
                for (let i = 0; i < dockWindows.length; i++) {
                    const app = (dockWindows[i].app || "").toLowerCase()
                    if (app.length >= 3 && !seen[app]) {
                        seen[app] = true
                        apps.push(app)
                    }
                }
                apps.sort()
                return apps.join("|")
            }

            // Separate dynamic SNI icons without churning Repeater models on every focus change:
            // - Always pin WeCom & WeChat directly on the bar across every workspace so
            //   unread message tray-icon flashing is always visible at a glance.
            // - Also surface any SNI icon belonging to an app currently open on this workspace.
            // - Remaining background tray icons (iOA, Telegram, CopyQ, Flameshot, ...) tuck into ^.
            property var workspaceTrayItems: []
            property var overflowTrayItems: []

            function sameItemArray(a, b) {
                if (!a || !b || a.length !== b.length)
                    return false
                for (let i = 0; i < a.length; i++) {
                    if (a[i] !== b[i])
                        return false
                }
                return true
            }

            function syncTrayItems() {
                const items = dockRoot.thirdPartyItems || []
                const apps = dockAppsKey.length > 0 ? dockAppsKey.split("|") : []
                const pinnedWecom = []
                const pinnedWechat = []
                const pinnedFeishu = []
                const wsDirect = []
                const overflow = []
                for (let i = 0; i < items.length; i++) {
                    const it = items[i]
                    if (!it) continue
                    const hay = ((it.id || "") + " " + (it.title || "") + " " + (it.tooltipTitle || "")).toLowerCase()
                    const isWecom = hay.indexOf("wecom") !== -1
                        || hay.indexOf("wxwork") !== -1
                        || hay.indexOf("wemeet") !== -1
                        || hay.indexOf("txmeet") !== -1
                        || hay.indexOf("wwmpapp") !== -1
                        || hay.indexOf("企业微信") !== -1
                    const isWechat = !isWecom && (hay.indexOf("wechat") !== -1 || hay.indexOf("微信") !== -1)
                    const isFeishu = !isWecom && !isWechat && (
                        hay.indexOf("feishu") !== -1
                        || hay.indexOf("lark") !== -1
                        || hay.indexOf("飞书") !== -1
                    )

                    if (isWecom) {
                        pinnedWecom.push(it)
                        continue
                    }
                    if (isWechat) {
                        pinnedWechat.push(it)
                        continue
                    }
                    if (isFeishu) {
                        pinnedFeishu.push(it)
                        continue
                    }

                    let matched = false
                    for (let j = 0; j < apps.length; j++) {
                        if (hay.indexOf(apps[j]) !== -1) {
                            matched = true
                            break
                        }
                    }
                    if (matched) wsDirect.push(it)
                    else overflow.push(it)
                }
                const nextDirect = pinnedWecom.concat(pinnedWechat, pinnedFeishu, wsDirect)
                if (!sameItemArray(workspaceTrayItems, nextDirect))
                    workspaceTrayItems = nextDirect
                if (!sameItemArray(overflowTrayItems, overflow)) {
                    overflowTrayItems = overflow
                    if (dockRoot.drawerMode === "overflow" && dockRoot.activeScreenObj === modelData) {
                        dockRoot.activeOverflowItems = overflow
                        if (overflow.length === 0) {
                            dockRoot.closeDrawer()
                        } else if (dockRoot.popupMapped) {
                            Qt.callLater(dockRoot.commitAndShowPopup)
                        }
                    }
                }
            }

            onDockAppsKeyChanged: syncTrayItems()

            // V1 quiet monochrome + alert classification helpers
            readonly property string netAlertLevel: {
                const n = dockRoot.backend.network
                if (!n) return "normal"
                if (n.portal_url && n.portal_url !== "") return "warn"
                if (n.kind === "offline") return "danger"
                return "normal"
            }

            readonly property string btAlertLevel: {
                const b = dockRoot.backend.bluetooth
                if (!b || !b.powered) return "normal"
                const d = b.battery_detail
                if (d) {
                    const leftMissing = (d.left === null || d.left === undefined) && !d.left_in_case
                    const rightMissing = (d.right === null || d.right === undefined) && !d.right_in_case
                    if (leftMissing !== rightMissing) return "danger"
                }
                if (b.min_earbud_battery !== null && b.min_earbud_battery !== undefined) {
                    if (b.min_earbud_battery < 15) return "danger"
                }
                if (b.muted || (b.profile || "").toLowerCase() === "hfp") return "warn"
                if (b.min_earbud_battery !== null && b.min_earbud_battery !== undefined && b.min_earbud_battery < 25)
                    return "warn"
                return "normal"
            }

            function btBudColor(val, charging, inCase, fallbackColor) {
                if ((val === null || val === undefined) && !inCase) return "#fca5a5"
                if (val !== null && val !== undefined && !charging && !inCase) {
                    if (val < 15) return "#fca5a5"
                    if (val < 25) return "#fcd34d"
                }
                return fallbackColor
            }

            readonly property string gpuAlertLevel: {
                const g = dockRoot.backend.gpu
                if (!g) return "normal"
                if (g.healthy === false) return "danger"
                if (g.dgpu_active) return "good"
                return "normal"
            }

            readonly property string gpuCompactLabel: {
                const g = dockRoot.backend.gpu
                if (!g) return "--"
                if (g.healthy === false) return "ERR"
                if (g.layout === "nvidia") return "NV D0"
                if (g.dgpu_active) return "dGPU"
                if (g.layout === "intel") return "iGPU"
                return g.label || "--"
            }

            readonly property string batAlertLevel: {
                const b = dockRoot.backend.battery
                if (!b || !b.present || b.percentage == null) return "normal"
                if (b.charging) return "normal"
                if (b.percentage < 15) return "danger"
                if (b.percentage < 30) return "warn"
                return "normal"
            }

            readonly property string batCompactLabel: {
                const b = dockRoot.backend.battery
                if (!b || !b.present || b.percentage == null) return "--"
                return (b.charging ? "⚡" : "") + b.percentage + "%"
            }

            visible: dockShown
            implicitHeight: dockRoot.barHeight

            // Unified hover tooltip state
            property var tipAnchor: null
            property var tipLines: []
            property int tipWid: 0
            property bool tipVisible: false

            // Mirror shared drawer mode from dockRoot for chip highlight bindings (active screen only)
            readonly property string drawerMode: (dockRoot.activeScreenObj === modelData) ? dockRoot.drawerMode : ""

            Component.onDestruction: {
                if (dockRoot.activeScreenObj === modelData) {
                    dockRoot.closeDrawer()
                }
            }

            onGroupNameChanged: {
                if (dockRoot.drawerMode !== "" && dockRoot.activeScreenObj === modelData) {
                    dockRoot.closeDrawer()
                }
            }

            ListModel {
                id: dockModel
            }

            function pad2(n) { return n < 10 ? ("0" + n) : ("" + n) }

            function shortDateZh(d) {
                if (!d) return ""
                const names = ["日", "一", "二", "三", "四", "五", "六"]
                return (d.getMonth() + 1) + "/" + d.getDate() + " 周" + names[d.getDay()]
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

            function chipBg(level, hovered, active) {
                if (active) return "#364059"
                if (level === "danger") return hovered ? "#47f87171" : "#33f87171"
                if (level === "warn") return hovered ? "#42f59e0b" : "#2ef59e0b"
                if (level === "good") return hovered ? "#3a34d399" : "#2634d399"
                return hovered ? "#1affffff" : "transparent"
            }

            function chipFg(level, hovered, active) {
                if (level === "danger") return "#fca5a5"
                if (level === "warn") return "#fcd34d"
                if (level === "good") return "#6ee7b7"
                return (hovered || active) ? "#f8faff" : "#c6d0e6"
            }

            function sameStringArray(a, b) {
                if (!a || !b || a.length !== b.length)
                    return false
                for (let i = 0; i < a.length; i++) {
                    if (a[i] !== b[i])
                        return false
                }
                return true
            }

            function dismissTooltip() {
                tipShowTimer.stop()
                tipHideTimer.stop()
                tipVisible = false
                tipAnchor = null
                if (tipLines.length > 0)
                    tipLines = []
                tipWid = 0
            }

            function showTipFor(anchorItem, lines, wid) {
                if (!lines || lines.length === 0 || drawerMode !== "" || dockRoot.popupMapped || dockRoot.tipSuppressed)
                    return
                tipHideTimer.stop()
                const sameAnchor = (tipAnchor === anchorItem)
                tipAnchor = anchorItem
                if (!sameStringArray(tipLines, lines))
                    tipLines = lines
                tipWid = wid || 0
                if (!tipVisible && (!sameAnchor || !tipShowTimer.running)) {
                    tipShowTimer.restart()
                }
            }

            function leaveTipFor(anchorItem) {
                if (tipAnchor !== anchorItem)
                    return
                tipShowTimer.stop()
                tipHideTimer.restart()
            }

            function windowTipLines(w) {
                if (!w) return []
                const title = w.title || w.app || ""
                return title ? [title] : []
            }

            function closeDrawer() {
                dockRoot.closeDrawer()
            }

            function toggleDrawer(name, anchorItem) {
                dismissTooltip()
                dockRoot.toggleDrawer(
                    name,
                    modelData,
                    anchorItem,
                    panelWin.implicitHeight,
                    name === "overflow" ? panelWin.overflowTrayItems : []
                )
            }

            function openSniDrawer(sniItem, anchorItem) {
                dismissTooltip()
                dockRoot.openSniDrawer(sniItem, modelData, anchorItem, panelWin.implicitHeight)
            }

            function syncDockModel(list) {
                const items = list || []
                const wanted = {}
                for (let i = 0; i < items.length; i++) {
                    wanted[items[i].wid] = true
                }
                // 1. Remove only closed/departed windows without touching surviving delegates.
                for (let i = dockModel.count - 1; i >= 0; i--) {
                    if (!wanted[dockModel.get(i).wid]) {
                        if (tipWid === dockModel.get(i).wid) dismissTooltip()
                        dockModel.remove(i, 1)
                    }
                }
                // 2. Reorder or insert in place, updating only changed properties.
                for (let i = 0; i < items.length; i++) {
                    const src = items[i]
                    let found = -1
                    for (let j = i; j < dockModel.count; j++) {
                        if (dockModel.get(j).wid === src.wid) {
                            found = j
                            break
                        }
                    }
                    if (found === -1) {
                        dockModel.insert(i, {
                            wid: src.wid,
                            title: src.title || "",
                            app: src.app || "",
                            icon: src.icon || "",
                            focused: !!src.focused,
                            minimized: !!src.minimized,
                            maximized: !!src.maximized,
                            urgent: !!src.urgent
                        })
                    } else {
                        if (found !== i) {
                            dockModel.move(found, i, 1)
                        }
                        const dst = dockModel.get(i)
                        if (dst.title !== (src.title || "")) dockModel.setProperty(i, "title", src.title || "")
                        if (dst.app !== (src.app || "")) dockModel.setProperty(i, "app", src.app || "")
                        if (dst.icon !== (src.icon || "")) dockModel.setProperty(i, "icon", src.icon || "")
                        if (dst.focused !== !!src.focused) dockModel.setProperty(i, "focused", !!src.focused)
                        if (dst.minimized !== !!src.minimized) dockModel.setProperty(i, "minimized", !!src.minimized)
                        if (dst.maximized !== !!src.maximized) dockModel.setProperty(i, "maximized", !!src.maximized)
                        if (dst.urgent !== !!src.urgent) dockModel.setProperty(i, "urgent", !!src.urgent)
                    }
                }
                if (tipWid > 0) {
                    let tipFound = false
                    for (let i = 0; i < items.length; i++) {
                        if (items[i].wid === tipWid) {
                            const nextLines = windowTipLines(items[i])
                            if (!sameStringArray(tipLines, nextLines))
                                tipLines = nextLines
                            tipFound = true
                            break
                        }
                    }
                    if (!tipFound) dismissTooltip()
                }
            }

            onDockWindowsChanged: syncDockModel(dockWindows)
            Component.onCompleted: {
                syncDockModel(dockWindows)
                syncTrayItems()
            }

            onDockShownChanged: {
                if (!dockShown) {
                    dismissTooltip()
                    if (dockRoot.activeScreenObj === modelData) {
                        closeDrawer()
                    }
                }
            }

            Connections {
                target: dockRoot
                function onThirdPartyItemsChanged() {
                    panelWin.syncTrayItems()
                }
                function onTrayMetadataChanged() {
                    panelWin.syncTrayItems()
                }
                function onDrawerModeChanged() {
                    if (dockRoot.drawerMode !== "") {
                        panelWin.dismissTooltip()
                    }
                }
            }

            onTipAnchorChanged: {
                if (tipPopup.visible && tipAnchor && tipAnchor.parent) {
                    tipPopup.anchor.updateAnchor()
                }
            }

            Timer {
                id: tipShowTimer
                interval: 650
                onTriggered: {
                    if (panelWin.dockShown && panelWin.drawerMode === "" && !dockRoot.popupMapped && !dockRoot.tipSuppressed && panelWin.tipAnchor && panelWin.tipAnchor.parent && panelWin.tipLines.length > 0) {
                        panelWin.tipVisible = true
                    }
                }
            }

            Timer {
                id: tipHideTimer
                interval: 80
                onTriggered: panelWin.dismissTooltip()
            }

            // V1 Quiet Linear 40px bottom status bar (lifted slate-graphite surface)
            Rectangle {
                id: taskbar
                anchors.fill: parent
                gradient: Gradient {
                    GradientStop { position: 0.0; color: "#f22a3142" }
                    GradientStop { position: 0.48; color: "#f5232938" }
                    GradientStop { position: 1.0; color: "#f81d2230" }
                }

                // Clicking empty bar space dismisses any open popup
                MouseArea {
                    anchors.fill: parent
                    z: 0
                    enabled: panelWin.drawerMode !== ""
                    onClicked: panelWin.closeDrawer()
                }

                // Soft left-edge ambient glow keyed to the current workspace accent
                Rectangle {
                    anchors.left: parent.left
                    anchors.top: parent.top
                    anchors.bottom: parent.bottom
                    width: 240
                    gradient: Gradient {
                        orientation: Gradient.Horizontal
                        GradientStop {
                            position: 0.0
                            color: Qt.rgba(panelWin.wsAccent.r, panelWin.wsAccent.g, panelWin.wsAccent.b, 0.14)
                        }
                        GradientStop {
                            position: 0.55
                            color: Qt.rgba(panelWin.wsAccent.r, panelWin.wsAccent.g, panelWin.wsAccent.b, 0.04)
                        }
                        GradientStop { position: 1.0; color: "transparent" }
                    }
                }

                // Crisp top rim + subtle inner highlight bevel
                Rectangle {
                    anchors.left: parent.left
                    anchors.right: parent.right
                    anchors.top: parent.top
                    height: 1
                    color: "#424d68"
                }

                Rectangle {
                    anchors.left: parent.left
                    anchors.right: parent.right
                    anchors.top: parent.top
                    anchors.topMargin: 1
                    height: 1
                    color: "#14ffffff"
                }

                // LEFT ZONE: current workspace icon + semantic name (no workspace key/number)
                RowLayout {
                    id: leftZone
                    anchors.left: parent.left
                    anchors.leftMargin: 12
                    anchors.verticalCenter: parent.verticalCenter
                    anchors.verticalCenterOffset: 1
                    spacing: 8

                    Rectangle {
                        height: dockRoot.chipHeight
                        implicitWidth: wsChipRow.implicitWidth + 18
                        radius: 7
                        color: Qt.rgba(panelWin.wsAccent.r, panelWin.wsAccent.g, panelWin.wsAccent.b, 0.16)
                        border.width: 1
                        border.color: Qt.rgba(panelWin.wsAccent.r, panelWin.wsAccent.g, panelWin.wsAccent.b, 0.34)

                        RowLayout {
                            id: wsChipRow
                            anchors.centerIn: parent
                            spacing: 6

                            Image {
                                visible: panelWin.wsIconPath !== ""
                                source: panelWin.wsIconPath !== "" ? ("file://" + panelWin.wsIconPath) : ""
                                Layout.preferredWidth: 16
                                Layout.preferredHeight: 16
                                sourceSize.width: 32
                                sourceSize.height: 32
                                fillMode: Image.PreserveAspectFit
                                smooth: true
                                mipmap: true
                            }

                            StatusGlyph {
                                visible: panelWin.wsIconPath === ""
                                Layout.preferredWidth: 16
                                Layout.preferredHeight: 16
                                kind: panelWin.wsIconKind
                                strokeColor: panelWin.wsColor
                            }

                            Text {
                                text: panelWin.displayWsName
                                color: "#f5f8ff"
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 13
                                font.weight: Font.DemiBold
                            }
                        }
                    }

                    Text {
                        visible: panelWin.showCenterWindows && panelWin.dockWindows.length > 0
                        text: panelWin.dockWindows.length + " 窗口"
                        color: "#8d99b5"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 12
                    }
                }

                // CENTER ZONE: adaptive V1 window pills (desktop mode always; tiling mode only when >=2 windows)
                Item {
                    id: centerContainer
                    anchors.left: leftZone.right
                    anchors.right: rightZone.left
                    anchors.leftMargin: 12
                    anchors.rightMargin: 12
                    anchors.top: parent.top
                    anchors.bottom: parent.bottom
                    clip: true

                    Flickable {
                        id: tileFlick
                        visible: panelWin.showCenterWindows && dockModel.count > 0
                        anchors.verticalCenter: parent.verticalCenter
                        anchors.verticalCenterOffset: 1
                        anchors.horizontalCenter: parent.horizontalCenter
                        width: Math.min(parent.width, tileRow.implicitWidth)
                        height: dockRoot.chipHeight + 2
                        contentWidth: tileRow.implicitWidth
                        contentHeight: height
                        interactive: contentWidth > width
                        boundsBehavior: Flickable.StopAtBounds

                        RowLayout {
                            id: tileRow
                            height: parent.height
                            spacing: 6

                            Repeater {
                                model: dockModel

                                delegate: Rectangle {
                                    id: tile
                                    required property int index
                                    required property int wid
                                    required property string title
                                    required property string app
                                    required property string icon
                                    required property bool focused
                                    required property bool minimized
                                    required property bool maximized
                                    required property bool urgent

                                    readonly property bool isFocused: focused
                                    readonly property bool isMinimized: minimized
                                    readonly property bool isUrgent: urgent
                                    readonly property string iconPath: icon
                                    readonly property string displayTitle: title || app || "Window"
                                    readonly property bool isHovered: tileMa.containsMouse || closeMa.containsMouse

                                    Layout.preferredHeight: dockRoot.chipHeight
                                    Layout.alignment: Qt.AlignVCenter
                                    readonly property int targetWidth: {
                                        const count = Math.max(1, dockModel.count)
                                        const avail = Math.max(200, centerContainer.width - (count - 1) * 6)
                                        const per = Math.floor(avail / count)
                                        return Math.max(116, Math.min(212, per))
                                    }
                                    TextMetrics {
                                        id: titleMetrics
                                        font.family: "Noto Sans CJK SC"
                                        font.pixelSize: 13
                                        font.weight: Font.DemiBold
                                        text: tile.displayTitle
                                    }
                                    Layout.preferredWidth: Math.min(
                                        targetWidth,
                                        Math.max(108, Math.ceil(titleMetrics.advanceWidth) + 58)
                                    )
                                    radius: 7
                                    color: isUrgent
                                        ? (isHovered ? "#5c2a34" : "#4b232c")
                                        : (isFocused
                                            ? (isHovered ? "#425274" : "#3a4866")
                                            : (isMinimized
                                                ? (isHovered ? "#2d364c" : "#222838")
                                                : (isHovered ? "#333d54" : "#2a3245")))
                                    border.width: 1
                                    border.color: isUrgent
                                        ? "#e06c75"
                                        : (isFocused
                                            ? Qt.rgba(panelWin.wsAccent.r, panelWin.wsAccent.g, panelWin.wsAccent.b, 0.58)
                                            : (isHovered ? "#4c5c7e" : (isMinimized ? "#313a50" : "#39445e")))

                                    // Subtle top highlight bevel on active window pill
                                    Rectangle {
                                        visible: tile.isFocused && !tile.isUrgent
                                        anchors.left: parent.left
                                        anchors.right: parent.right
                                        anchors.top: parent.top
                                        anchors.leftMargin: 6
                                        anchors.rightMargin: 6
                                        anchors.topMargin: 1
                                        height: 1
                                        color: "#1cffffff"
                                        z: 2
                                    }

                                    // Unified bottom state indicator:
                                    // - Focused: wide accent bar
                                    // - Open (unfocused): short soft dash
                                    // - Minimized: crisp centered dot (icon & title stay full-color)
                                    Rectangle {
                                        anchors.horizontalCenter: parent.horizontalCenter
                                        anchors.bottom: parent.bottom
                                        anchors.bottomMargin: 2
                                        width: tile.isUrgent
                                            ? 18
                                            : (tile.isFocused
                                                ? Math.min(26, Math.max(16, parent.width * 0.24))
                                                : (tile.isMinimized ? 4 : 8))
                                        height: (tile.isFocused || tile.isUrgent) ? 2.5 : (tile.isMinimized ? 3 : 2)
                                        radius: height / 2
                                        color: tile.isUrgent
                                            ? "#f87171"
                                            : ((tile.isFocused || tile.isHovered)
                                                ? panelWin.wsAccent
                                                : (tile.isMinimized ? "#93a6cb" : "#8b9bbb"))
                                        z: 2

                                        Behavior on width {
                                            NumberAnimation {
                                                duration: 100
                                                easing.type: Easing.OutCubic
                                            }
                                        }
                                    }

                                    MouseArea {
                                        id: tileMa
                                        anchors.fill: parent
                                        hoverEnabled: true
                                        preventStealing: true
                                        acceptedButtons: Qt.LeftButton | Qt.MiddleButton | Qt.RightButton
                                        cursorShape: Qt.PointingHandCursor
                                        z: 0

                                        onEntered: {
                                            if (titleText.truncated) {
                                                panelWin.showTipFor(tile, [tile.displayTitle], tile.wid)
                                            }
                                        }

                                        onExited: {
                                            if (!closeMa.containsMouse) {
                                                panelWin.leaveTipFor(tile)
                                            }
                                        }

                                        onClicked: mouse => {
                                            panelWin.dismissTooltip()
                                            panelWin.closeDrawer()
                                            if (mouse.button === Qt.MiddleButton) {
                                                dockRoot.backend.send({ action: "dock.close", wid: tile.wid })
                                            } else if (mouse.button === Qt.RightButton) {
                                                dockRoot.backend.send({ action: "dock.toggle_maximize", wid: tile.wid })
                                            } else {
                                                dockRoot.backend.send({ action: "dock.activate", wid: tile.wid })
                                            }
                                        }
                                    }

                                    RowLayout {
                                        anchors.fill: parent
                                        anchors.leftMargin: 9
                                        anchors.rightMargin: 6
                                        spacing: 6
                                        z: 1

                                        Image {
                                            visible: tile.iconPath !== ""
                                            source: tile.iconPath !== "" ? ("file://" + tile.iconPath) : ""
                                            Layout.preferredWidth: 16
                                            Layout.preferredHeight: 16
                                            sourceSize.width: 32
                                            sourceSize.height: 32
                                            fillMode: Image.PreserveAspectFit
                                            smooth: true
                                            mipmap: true
                                        }

                                        Rectangle {
                                            visible: tile.iconPath === ""
                                            Layout.preferredWidth: 16
                                            Layout.preferredHeight: 16
                                            radius: 4
                                            color: tile.isFocused ? "#3b5984" : "#313b52"

                                            Text {
                                                anchors.centerIn: parent
                                                text: tile.displayTitle.length > 0 ? tile.displayTitle[0].toUpperCase() : "W"
                                                color: "#eef3ff"
                                                font.family: "Noto Sans CJK SC"
                                                font.pixelSize: 10
                                                font.bold: true
                                            }
                                        }

                                        Text {
                                            id: titleText
                                            Layout.fillWidth: true
                                            text: tile.displayTitle
                                            color: tile.isUrgent
                                                ? "#fff1f2"
                                                : (tile.isFocused
                                                    ? "#f8faff"
                                                    : (tile.isHovered
                                                        ? "#f3f7ff"
                                                        : (tile.isMinimized ? "#d0daee" : "#dde5f5")))
                                            font.family: "Noto Sans CJK SC"
                                            font.pixelSize: 13
                                            font.weight: (tile.isFocused || tile.isUrgent)
                                                ? Font.DemiBold
                                                : Font.Normal
                                            elide: Text.ElideRight
                                        }

                                        Rectangle {
                                            Layout.preferredWidth: 16
                                            Layout.preferredHeight: 16
                                            radius: 4
                                            opacity: tile.isHovered ? 1.0 : 0.0
                                            color: closeMa.containsMouse ? "#d94848" : "transparent"

                                            Text {
                                                anchors.centerIn: parent
                                                text: "×"
                                                color: closeMa.containsMouse ? "#ffffff" : "#9aa7c2"
                                                font.pixelSize: 12
                                                font.bold: true
                                            }

                                            MouseArea {
                                                id: closeMa
                                                anchors.fill: parent
                                                enabled: tile.isHovered
                                                hoverEnabled: true
                                                cursorShape: Qt.PointingHandCursor
                                                z: 2
                                                onExited: {
                                                    if (!tileMa.containsMouse) {
                                                        panelWin.leaveTipFor(tile)
                                                    }
                                                }
                                                onClicked: {
                                                    panelWin.dismissTooltip()
                                                    dockRoot.backend.send({ action: "dock.close", wid: tile.wid })
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }

                // RIGHT ZONE: V1 quiet monochrome status strip + ^ overflow tray + phone player + clock
                RowLayout {
                    id: rightZone
                    anchors.right: parent.right
                    anchors.rightMargin: 12
                    anchors.verticalCenter: parent.verticalCenter
                    anchors.verticalCenterOffset: 1
                    spacing: 3

                    // Workspace-matched dynamic SNI icons
                    Repeater {
                        model: panelWin.workspaceTrayItems
                        delegate: Rectangle {
                            id: wsSniTile
                            required property var modelData
                            readonly property var item: modelData
                            readonly property bool isActive: panelWin.drawerMode === "sni" && dockDrawer.sniItem === item

                            implicitWidth: 30
                            implicitHeight: dockRoot.chipHeight
                            radius: 7
                            color: isActive ? "#364059" : (wsSniMa.containsMouse ? "#1affffff" : "transparent")

                            Image {
                                anchors.centerIn: parent
                                width: 18
                                height: 18
                                source: item.icon || ""
                                sourceSize.width: 36
                                sourceSize.height: 36
                                fillMode: Image.PreserveAspectFit
                                smooth: true
                                mipmap: true
                            }

                            MouseArea {
                                id: wsSniMa
                                anchors.fill: parent
                                hoverEnabled: true
                                acceptedButtons: Qt.LeftButton | Qt.RightButton | Qt.MiddleButton
                                cursorShape: Qt.PointingHandCursor
                                onEntered: {
                                    const lines = []
                                    const t = item.tooltipTitle || item.title || item.id || ""
                                    if (t) lines.push(t)
                                    if (item.tooltipDescription && item.tooltipDescription !== t)
                                        lines.push(item.tooltipDescription)
                                    panelWin.showTipFor(wsSniTile, lines, 0)
                                }
                                onExited: panelWin.leaveTipFor(wsSniTile)
                                onPressed: panelWin.dismissTooltip()
                                onClicked: mouse => {
                                    panelWin.dismissTooltip()
                                    if (mouse.button === Qt.MiddleButton) {
                                        item.secondaryActivate()
                                    } else if (mouse.button === Qt.RightButton || item.onlyMenu) {
                                        if (item.hasMenu && item.menu) {
                                            panelWin.openSniDrawer(item, wsSniTile)
                                        } else {
                                            panelWin.closeDrawer()
                                            dockRoot.activateSniItem(item)
                                        }
                                    } else {
                                        panelWin.closeDrawer()
                                        dockRoot.activateSniItem(item)
                                    }
                                }
                                onWheel: wheel => {
                                    const horiz = Math.abs(wheel.angleDelta.x) > Math.abs(wheel.angleDelta.y)
                                    item.scroll(horiz ? wheel.angleDelta.x : wheel.angleDelta.y, horiz)
                                }
                            }
                        }
                    }

                    // ^ Overflow tray toggle for global SNI icons (iOA / Telegram / CopyQ / Flameshot)
                    Rectangle {
                        id: overflowBtn
                        visible: panelWin.overflowTrayItems.length > 0
                        implicitWidth: 26
                        implicitHeight: dockRoot.chipHeight
                        radius: 7
                        color: panelWin.drawerMode === "overflow"
                            ? "#364059"
                            : (ovMa.containsMouse ? "#1affffff" : "transparent")

                        StatusGlyph {
                            anchors.centerIn: parent
                            width: 14
                            height: 14
                            kind: "chevron"
                            strokeColor: (panelWin.drawerMode === "overflow" || ovMa.containsMouse) ? "#f8faff" : "#a9b6d0"
                        }

                        MouseArea {
                            id: ovMa
                            anchors.fill: parent
                            hoverEnabled: true
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(
                                overflowBtn,
                                ["全局系统托盘 (" + panelWin.overflowTrayItems.length + ")", "点击展开收纳的应用图标"],
                                0
                            )
                            onExited: panelWin.leaveTipFor(overflowBtn)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: panelWin.toggleDrawer("overflow", overflowBtn)
                        }
                    }

                    // Divider between SNI and system telemetry
                    Rectangle {
                        visible: panelWin.workspaceTrayItems.length > 0 || panelWin.overflowTrayItems.length > 0
                        implicitWidth: 1
                        implicitHeight: 16
                        color: "#28ffffff"
                        Layout.leftMargin: 4
                        Layout.rightMargin: 4
                    }

                    // 0. SYSTEM TELEMETRY CLUSTER (CPU sparkline + MEM gauge + DISK ring, zero horizontal jitter)
                    Rectangle {
                        id: v1SysmonChip
                        readonly property var sm: dockRoot.backend.sysmon
                        readonly property bool isOpen: panelWin.drawerMode === "sysmon"
                        readonly property bool isHov: v1SysmonMa.containsMouse
                        readonly property string cpuLvl: (sm && sm.cpu_level) ? sm.cpu_level : "normal"
                        readonly property string memLvl: (sm && sm.mem_level) ? sm.mem_level : "normal"
                        readonly property string dskLvl: (sm && sm.disk_level) ? sm.disk_level : "normal"

                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.ceil(v1SysmonRow.implicitWidth) + 14
                        radius: 7
                        color: isOpen ? "#364059" : (isHov ? "#1affffff" : "transparent")

                        TextMetrics {
                            id: sysPctMetrics
                            text: "100%"
                            font.family: "monospace"
                            font.pixelSize: 12
                            font.weight: Font.Medium
                        }
                        readonly property int fixedPctW: Math.ceil(sysPctMetrics.advanceWidth)

                        RowLayout {
                            id: v1SysmonRow
                            anchors.centerIn: parent
                            spacing: 6

                            // CPU: live 28x14 sparkline + fixed-width tabular %
                            Rectangle {
                                implicitHeight: 22
                                implicitWidth: Math.ceil(cpuSubRow.implicitWidth) + 8
                                radius: 5
                                color: v1SysmonChip.cpuLvl === "danger"
                                    ? "#33f87171"
                                    : (v1SysmonChip.cpuLvl === "warn" ? "#2ef59e0b" : "transparent")

                                RowLayout {
                                    id: cpuSubRow
                                    anchors.centerIn: parent
                                    spacing: 4

                                    SysmonSparkline {
                                        Layout.preferredWidth: 28
                                        Layout.preferredHeight: 14
                                        samples: v1SysmonChip.sm ? (v1SysmonChip.sm.cpu_history || []) : []
                                        maxPoints: 20
                                        strokeWidth: 1.4
                                        lineColor: v1SysmonChip.cpuLvl === "danger"
                                            ? "#fca5a5"
                                            : (v1SysmonChip.cpuLvl === "warn"
                                                ? "#fcd34d"
                                                : ((v1SysmonChip.isHov || v1SysmonChip.isOpen) ? "#93c5fd" : "#7fa4dc"))
                                    }

                                    Text {
                                        Layout.preferredWidth: v1SysmonChip.fixedPctW
                                        horizontalAlignment: Text.AlignRight
                                        text: (v1SysmonChip.sm && v1SysmonChip.sm.cpu_pct != null ? v1SysmonChip.sm.cpu_pct : 0) + "%"
                                        color: panelWin.chipFg(v1SysmonChip.cpuLvl, v1SysmonChip.isHov, v1SysmonChip.isOpen)
                                        font.family: "monospace"
                                        font.pixelSize: 12
                                        font.weight: v1SysmonChip.cpuLvl === "normal" ? Font.Medium : Font.DemiBold
                                    }
                                }
                            }

                            // Memory: live filled RAM icon + fixed-width tabular %
                            Rectangle {
                                implicitHeight: 22
                                implicitWidth: Math.ceil(memSubRow.implicitWidth) + 8
                                radius: 5
                                color: v1SysmonChip.memLvl === "danger"
                                    ? "#33f87171"
                                    : (v1SysmonChip.memLvl === "warn" ? "#2ef59e0b" : "transparent")

                                RowLayout {
                                    id: memSubRow
                                    anchors.centerIn: parent
                                    spacing: 4

                                    StatusGlyph {
                                        Layout.preferredWidth: 14
                                        Layout.preferredHeight: 14
                                        kind: "memory"
                                        state: v1SysmonChip.sm || ({})
                                        strokeColor: panelWin.chipFg(v1SysmonChip.memLvl, v1SysmonChip.isHov, v1SysmonChip.isOpen)
                                    }

                                    Text {
                                        Layout.preferredWidth: v1SysmonChip.fixedPctW
                                        horizontalAlignment: Text.AlignRight
                                        text: (v1SysmonChip.sm && v1SysmonChip.sm.mem_pct != null ? v1SysmonChip.sm.mem_pct : 0) + "%"
                                        color: panelWin.chipFg(v1SysmonChip.memLvl, v1SysmonChip.isHov, v1SysmonChip.isOpen)
                                        font.family: "monospace"
                                        font.pixelSize: 12
                                        font.weight: v1SysmonChip.memLvl === "normal" ? Font.Medium : Font.DemiBold
                                    }
                                }
                            }

                            // Disk: circular capacity ring gauge + I/O dot + fixed-width tabular %
                            Rectangle {
                                implicitHeight: 22
                                implicitWidth: Math.ceil(dskSubRow.implicitWidth) + 8
                                radius: 5
                                color: v1SysmonChip.dskLvl === "danger"
                                    ? "#33f87171"
                                    : (v1SysmonChip.dskLvl === "warn" ? "#2ef59e0b" : "transparent")

                                RowLayout {
                                    id: dskSubRow
                                    anchors.centerIn: parent
                                    spacing: 4

                                    StatusGlyph {
                                        Layout.preferredWidth: 14
                                        Layout.preferredHeight: 14
                                        kind: "disk_ring"
                                        state: v1SysmonChip.sm || ({})
                                        strokeColor: panelWin.chipFg(v1SysmonChip.dskLvl, v1SysmonChip.isHov, v1SysmonChip.isOpen)
                                    }

                                    Text {
                                        Layout.preferredWidth: v1SysmonChip.fixedPctW
                                        horizontalAlignment: Text.AlignRight
                                        text: (v1SysmonChip.sm && v1SysmonChip.sm.disk_pct != null ? v1SysmonChip.sm.disk_pct : 0) + "%"
                                        color: panelWin.chipFg(v1SysmonChip.dskLvl, v1SysmonChip.isHov, v1SysmonChip.isOpen)
                                        font.family: "monospace"
                                        font.pixelSize: 12
                                        font.weight: v1SysmonChip.dskLvl === "normal" ? Font.Medium : Font.DemiBold
                                    }
                                }
                            }
                        }

                        MouseArea {
                            id: v1SysmonMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(v1SysmonChip, (v1SysmonChip.sm && v1SysmonChip.sm.tooltip) ? v1SysmonChip.sm.tooltip : [], 0)
                            onExited: panelWin.leaveTipFor(v1SysmonChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: mouse => {
                                if (mouse.button === Qt.RightButton) {
                                    panelWin.dismissTooltip()
                                    dockRoot.backend.send({ action: "sysmon.open_monitor" })
                                } else {
                                    panelWin.toggleDrawer("sysmon", v1SysmonChip)
                                }
                            }
                        }
                    }

                    // Divider between system telemetry and phone player / hardware chips
                    Rectangle {
                        implicitWidth: 1
                        implicitHeight: 16
                        color: "#28ffffff"
                        Layout.leftMargin: 4
                        Layout.rightMargin: 4
                    }

                    // Dedicated USB Phone Media & Call Bar (positioned right of CPU/MEM/DISK telemetry)
                    Rectangle {
                        id: phoneMediaChip
                        readonly property var pm: dockRoot.backend.phoneMedia
                        readonly property string status: (pm && pm.status) ? pm.status : ((pm && pm.connected) ? "ready" : "disconnected")
                        readonly property bool isConnected: status === "ready"
                        readonly property bool isPlaying: isConnected && !!(pm && pm.playing)
                        readonly property string callState: (pm && pm.call_state) ? pm.call_state : "idle"
                        readonly property bool isRinging: isConnected && callState === "ringing"
                        readonly property bool isOffhook: isConnected && callState === "offhook"
                        readonly property string lvl: (pm && pm.level) ? pm.level : "normal"
                        readonly property bool anyHover: pmInfoMa.containsMouse || pmStatusMa.containsMouse
                            || pmPrevBtn.isHov || pmToggleBtn.isHov || pmNextBtn.isHov

                        property real alertFlash: 0.0
                        property real shakeOffset: 0.0
                        property string flashLabel: ""

                        visible: true
                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.ceil(isConnected ? phoneMediaRow.implicitWidth : phoneStatusRow.implicitWidth) + 14
                        radius: 7
                        transform: Translate { x: phoneMediaChip.shakeOffset }

                        Behavior on implicitWidth {
                            NumberAnimation { duration: 180; easing.type: Easing.OutCubic }
                        }

                        color: !isConnected
                            ? (lvl === "danger"
                                ? (anyHover ? "#45f87171" : "#30f87171")
                                : (lvl === "warn"
                                    ? (anyHover ? "#40f59e0b" : "#2af59e0b")
                                    : (anyHover ? "#1e2638" : "#141a26")))
                            : (isRinging
                                ? "#3822c55e"
                                : (isOffhook
                                    ? "#36f59e0b"
                                    : (isPlaying
                                        ? (anyHover ? "#2d3b56" : "#253047")
                                        : (anyHover ? "#263044" : "#1c2333"))))
                        border.width: 1
                        border.color: !isConnected
                            ? (lvl === "danger"
                                ? "#f87171"
                                : (lvl === "warn"
                                    ? "#fbbf24"
                                    : (anyHover ? "#3f4c69" : "#273044")))
                            : (isRinging
                                ? "#4ade80"
                                : (isOffhook
                                    ? "#fbbf24"
                                    : (isPlaying
                                        ? "#4c6a99"
                                        : (anyHover ? "#455270" : "#323c54"))))

                        Behavior on color {
                            ColorAnimation { duration: 150; easing.type: Easing.OutCubic }
                        }
                        Behavior on border.color {
                            ColorAnimation { duration: 150; easing.type: Easing.OutCubic }
                        }

                        // Soft amber/red flash overlay when a hotkey or click hits disconnected/error state
                        Rectangle {
                            anchors.fill: parent
                            radius: parent.radius
                            color: phoneMediaChip.lvl === "danger" ? "#3df87171" : "#36f59e0b"
                            border.width: 1
                            border.color: phoneMediaChip.lvl === "danger" ? "#fca5a5" : "#fcd34d"
                            opacity: phoneMediaChip.alertFlash
                        }

                        SequentialAnimation {
                            id: alertShakeAnim
                            NumberAnimation { target: phoneMediaChip; property: "shakeOffset"; to: -4.0; duration: 48; easing.type: Easing.OutQuad }
                            NumberAnimation { target: phoneMediaChip; property: "shakeOffset"; to: 4.0; duration: 58; easing.type: Easing.InOutQuad }
                            NumberAnimation { target: phoneMediaChip; property: "shakeOffset"; to: -2.4; duration: 52; easing.type: Easing.InOutQuad }
                            NumberAnimation { target: phoneMediaChip; property: "shakeOffset"; to: 2.0; duration: 48; easing.type: Easing.InOutQuad }
                            NumberAnimation { target: phoneMediaChip; property: "shakeOffset"; to: 0.0; duration: 60; easing.type: Easing.OutCubic }
                        }

                        SequentialAnimation {
                            id: alertFlashAnim
                            NumberAnimation { target: phoneMediaChip; property: "alertFlash"; to: 1.0; duration: 80; easing.type: Easing.OutQuad }
                            PauseAnimation { duration: 220 }
                            NumberAnimation { target: phoneMediaChip; property: "alertFlash"; to: 0.0; duration: 460; easing.type: Easing.OutCubic }
                        }

                        Timer {
                            id: flashLabelTimer
                            interval: 1500
                            onTriggered: phoneMediaChip.flashLabel = ""
                        }

                        Connections {
                            target: dockRoot.backend
                            function onPhoneMediaPulse(button) {
                                if (!phoneMediaChip.isConnected) return
                                if (button === "prev") pmPrevBtn.triggerPulse()
                                else if (button === "toggle") pmToggleBtn.triggerPulse()
                                else if (button === "next") pmNextBtn.triggerPulse()
                            }
                            function onPhoneMediaAlert(reason, detail) {
                                if (reason === "disconnected") phoneMediaChip.flashLabel = "请连接 USB"
                                else if (reason === "unauthorized") phoneMediaChip.flashLabel = "请在手机授权"
                                else if (reason === "no_permissions") phoneMediaChip.flashLabel = "无 USB 权限"
                                else if (reason === "offline") phoneMediaChip.flashLabel = "手机已离线"
                                else phoneMediaChip.flashLabel = "控制异常"
                                flashLabelTimer.restart()
                                alertShakeAnim.restart()
                                alertFlashAnim.restart()
                            }
                        }

                        // Compact modern disconnected / error status pill
                        RowLayout {
                            id: phoneStatusRow
                            visible: !phoneMediaChip.isConnected
                            anchors.centerIn: parent
                            spacing: 5

                            StatusGlyph {
                                Layout.preferredWidth: 14
                                Layout.preferredHeight: 14
                                kind: "phone_device"
                                state: phoneMediaChip.pm || ({ status: "disconnected" })
                                strokeColor: phoneMediaChip.lvl === "danger"
                                    ? "#fca5a5"
                                    : (phoneMediaChip.lvl === "warn"
                                        ? "#fcd34d"
                                        : (phoneMediaChip.alertFlash > 0.1
                                            ? "#fcd34d"
                                            : (phoneMediaChip.anyHover ? "#cbd5e1" : "#7c89a3")))
                            }

                            Text {
                                text: phoneMediaChip.flashLabel !== ""
                                    ? phoneMediaChip.flashLabel
                                    : ((phoneMediaChip.pm && phoneMediaChip.pm.display_text) ? phoneMediaChip.pm.display_text : "未连接")
                                color: phoneMediaChip.lvl === "danger"
                                    ? "#fecaca"
                                    : (phoneMediaChip.lvl === "warn"
                                        ? "#fde68a"
                                        : (phoneMediaChip.flashLabel !== ""
                                            ? "#fde68a"
                                            : (phoneMediaChip.anyHover ? "#d4def0" : "#8794ae")))
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                                font.weight: (phoneMediaChip.lvl !== "normal" || phoneMediaChip.flashLabel !== "")
                                    ? Font.DemiBold : Font.Normal
                            }
                        }

                        MouseArea {
                            id: pmStatusMa
                            anchors.fill: parent
                            visible: !phoneMediaChip.isConnected
                            hoverEnabled: true
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(
                                phoneMediaChip,
                                (phoneMediaChip.pm && phoneMediaChip.pm.tooltip) ? phoneMediaChip.pm.tooltip : [],
                                0
                            )
                            onExited: panelWin.leaveTipFor(phoneMediaChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: {
                                panelWin.dismissTooltip()
                                dockRoot.backend.send({ action: "phone_media.reconnect" })
                            }
                        }

                        RowLayout {
                            id: phoneMediaRow
                            visible: phoneMediaChip.isConnected
                            anchors.centerIn: parent
                            spacing: 4

                            // Track / Call status region (click to toggle, right-click to refresh)
                            Item {
                                id: pmInfoBox
                                Layout.preferredHeight: 24
                                Layout.preferredWidth: Math.min(186, Math.ceil(pmInfoInner.implicitWidth) + 8)

                                Behavior on Layout.preferredWidth {
                                    NumberAnimation { duration: 160; easing.type: Easing.OutCubic }
                                }

                                RowLayout {
                                    id: pmInfoInner
                                    anchors.verticalCenter: parent.verticalCenter
                                    anchors.left: parent.left
                                    anchors.leftMargin: 4
                                    anchors.right: parent.right
                                    anchors.rightMargin: 4
                                    spacing: 6

                                    // Mini 3-bar live equalizer (animates only while playing) / call indicator dot
                                    Item {
                                        Layout.preferredWidth: 12
                                        Layout.preferredHeight: 12

                                        Item {
                                            visible: !phoneMediaChip.isRinging && !phoneMediaChip.isOffhook
                                            anchors.centerIn: parent
                                            width: 11
                                            height: 11

                                            Repeater {
                                                model: 3
                                                delegate: Rectangle {
                                                    required property int index
                                                    x: index * 4.2
                                                    width: 2.4
                                                    radius: 1.2
                                                    anchors.bottom: parent.bottom
                                                    color: phoneMediaChip.isPlaying ? "#60a5fa" : "#64748b"
                                                    height: phoneMediaChip.isPlaying ? animH : (index === 1 ? 6 : 3.5)

                                                    property real animH: index === 0 ? 5 : (index === 1 ? 10 : 7)

                                                    SequentialAnimation on animH {
                                                        running: phoneMediaChip.isConnected && phoneMediaChip.isPlaying && panelWin.dockShown
                                                        loops: Animation.Infinite
                                                        NumberAnimation {
                                                            to: index === 0 ? 11 : (index === 1 ? 4.5 : 10)
                                                            duration: index === 0 ? 360 : (index === 1 ? 290 : 410)
                                                            easing.type: Easing.InOutSine
                                                        }
                                                        NumberAnimation {
                                                            to: index === 0 ? 4 : (index === 1 ? 11 : 4.5)
                                                            duration: index === 0 ? 320 : (index === 1 ? 350 : 310)
                                                            easing.type: Easing.InOutSine
                                                        }
                                                    }
                                                }
                                            }
                                        }

                                        Rectangle {
                                            visible: phoneMediaChip.isRinging || phoneMediaChip.isOffhook
                                            anchors.centerIn: parent
                                            width: 8
                                            height: 8
                                            radius: 4
                                            color: phoneMediaChip.isRinging ? "#4ade80" : "#fbbf24"
                                            SequentialAnimation on opacity {
                                                running: phoneMediaChip.isRinging && panelWin.dockShown
                                                loops: Animation.Infinite
                                                NumberAnimation { to: 0.25; duration: 420 }
                                                NumberAnimation { to: 1.0; duration: 420 }
                                            }
                                        }
                                    }

                                    Text {
                                        Layout.fillWidth: true
                                        Layout.maximumWidth: 162
                                        text: (phoneMediaChip.pm && phoneMediaChip.pm.display_text)
                                            ? phoneMediaChip.pm.display_text : "Phone"
                                        color: phoneMediaChip.isRinging
                                            ? "#dcfce7"
                                            : (phoneMediaChip.isOffhook
                                                ? "#fef3c7"
                                                : (phoneMediaChip.isPlaying ? "#f1f5ff" : "#b8c4dc"))
                                        font.family: "Noto Sans CJK SC"
                                        font.pixelSize: 12
                                        font.weight: (phoneMediaChip.isPlaying || phoneMediaChip.isRinging || phoneMediaChip.isOffhook)
                                            ? Font.DemiBold : Font.Normal
                                        elide: Text.ElideRight
                                    }
                                }

                                MouseArea {
                                    id: pmInfoMa
                                    anchors.fill: parent
                                    hoverEnabled: true
                                    acceptedButtons: Qt.LeftButton | Qt.RightButton
                                    cursorShape: Qt.PointingHandCursor
                                    onEntered: panelWin.showTipFor(
                                        phoneMediaChip,
                                        (phoneMediaChip.pm && phoneMediaChip.pm.tooltip) ? phoneMediaChip.pm.tooltip : [],
                                        0
                                    )
                                    onExited: panelWin.leaveTipFor(phoneMediaChip)
                                    onPressed: panelWin.dismissTooltip()
                                    onClicked: mouse => {
                                        panelWin.dismissTooltip()
                                        if (mouse.button === Qt.RightButton) {
                                            dockRoot.backend.send({ action: "phone_media.refresh" })
                                        } else {
                                            dockRoot.backend.send({ action: "phone_media.control", cmd: "toggle" })
                                        }
                                    }
                                }
                            }

                            // Subtle internal divider between track text and transport buttons
                            Rectangle {
                                implicitWidth: 1
                                implicitHeight: 14
                                color: "#26ffffff"
                            }

                            PhoneTransportButton {
                                id: pmPrevBtn
                                Layout.preferredWidth: 23
                                Layout.preferredHeight: 23
                                glyphKind: "media_prev"
                                glyphSize: 12
                                pressBg: "#4e6fa8"
                                glowColor: "#93c5fd"
                                onHovered: target => panelWin.showTipFor(target, ["上一首  (Ctrl+Alt+Z)"], 0)
                                onUnhovered: target => panelWin.leaveTipFor(target)
                                onPressStarted: panelWin.dismissTooltip()
                                onTriggered: dockRoot.backend.send({ action: "phone_media.control", cmd: "prev" })
                            }

                            PhoneTransportButton {
                                id: pmToggleBtn
                                Layout.preferredWidth: 25
                                Layout.preferredHeight: 23
                                glyphSize: 13
                                glyphKind: phoneMediaChip.isRinging
                                    ? "phone_call"
                                    : (phoneMediaChip.isOffhook
                                        ? "phone_hangup"
                                        : (phoneMediaChip.isPlaying ? "media_pause" : "media_play"))
                                restBg: phoneMediaChip.isRinging
                                    ? "#4022c55e"
                                    : (phoneMediaChip.isOffhook
                                        ? "#40ef4444"
                                        : (phoneMediaChip.isPlaying ? "#2a60a5fa" : "#14ffffff"))
                                hoverBg: phoneMediaChip.isRinging
                                    ? "#22c55e"
                                    : (phoneMediaChip.isOffhook ? "#ef4444" : "#2bffffff")
                                pressBg: phoneMediaChip.isRinging
                                    ? "#16a34a"
                                    : (phoneMediaChip.isOffhook ? "#dc2626" : "#3b82f6")
                                glowColor: phoneMediaChip.isRinging
                                    ? "#86efac"
                                    : (phoneMediaChip.isOffhook ? "#fca5a5" : "#93c5fd")
                                restFg: (phoneMediaChip.isRinging || phoneMediaChip.isOffhook || phoneMediaChip.isPlaying)
                                    ? "#f8faff" : "#d0dbf0"
                                onHovered: target => panelWin.showTipFor(
                                    target,
                                    [
                                        phoneMediaChip.isRinging
                                            ? "接听来电  (Ctrl+Alt+X)"
                                            : (phoneMediaChip.isOffhook
                                                ? "挂断通话  (Ctrl+Alt+X)"
                                                : (phoneMediaChip.isPlaying
                                                    ? "暂停播放  (Ctrl+Alt+X)"
                                                    : "继续播放  (Ctrl+Alt+X)"))
                                    ],
                                    0
                                )
                                onUnhovered: target => panelWin.leaveTipFor(target)
                                onPressStarted: panelWin.dismissTooltip()
                                onTriggered: dockRoot.backend.send({ action: "phone_media.control", cmd: "toggle" })
                            }

                            PhoneTransportButton {
                                id: pmNextBtn
                                Layout.preferredWidth: 23
                                Layout.preferredHeight: 23
                                glyphKind: "media_next"
                                glyphSize: 12
                                pressBg: "#4e6fa8"
                                glowColor: "#93c5fd"
                                onHovered: target => panelWin.showTipFor(target, ["下一首  (Ctrl+Alt+C)"], 0)
                                onUnhovered: target => panelWin.leaveTipFor(target)
                                onPressStarted: panelWin.dismissTooltip()
                                onTriggered: dockRoot.backend.send({ action: "phone_media.control", cmd: "next" })
                            }
                        }
                    }

                    // Divider between phone player and hardware chips
                    Rectangle {
                        visible: phoneMediaChip.visible
                        implicitWidth: 1
                        implicitHeight: 16
                        color: "#28ffffff"
                        Layout.leftMargin: 4
                        Layout.rightMargin: 4
                    }

                    // 1. IME (fcitx5)
                    Rectangle {
                        id: v1ImeChip
                        readonly property string lvl: dockRoot.backend.fcitx5.running === false ? "danger" : "normal"
                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.max(30, Math.ceil(v1ImeText.implicitWidth) + 14)
                        radius: 7
                        color: panelWin.chipBg(lvl, v1ImeMa.containsMouse, panelWin.drawerMode === "fcitx5")

                        Text {
                            id: v1ImeText
                            anchors.centerIn: parent
                            text: dockRoot.backend.fcitx5.label || "—"
                            color: panelWin.chipFg(v1ImeChip.lvl, v1ImeMa.containsMouse, panelWin.drawerMode === "fcitx5")
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 13
                            font.weight: Font.Medium
                        }

                        MouseArea {
                            id: v1ImeMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(v1ImeChip, dockRoot.backend.fcitx5.tooltip || [], 0)
                            onExited: panelWin.leaveTipFor(v1ImeChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: mouse => {
                                if (mouse.button === Qt.RightButton) {
                                    panelWin.toggleDrawer("fcitx5", v1ImeChip)
                                } else {
                                    panelWin.dismissTooltip()
                                    dockRoot.backend.send({ action: "fcitx5.toggle" })
                                }
                            }
                        }
                    }

                    // 2. NETWORK
                    Rectangle {
                        id: v1NetChip
                        readonly property string lvl: panelWin.netAlertLevel
                        readonly property color fg: panelWin.chipFg(lvl, v1NetMa.containsMouse, panelWin.drawerMode === "network")
                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.ceil(v1NetRow.implicitWidth) + 14
                        radius: 7
                        color: panelWin.chipBg(lvl, v1NetMa.containsMouse, panelWin.drawerMode === "network")

                        RowLayout {
                            id: v1NetRow
                            anchors.centerIn: parent
                            spacing: 5

                            StatusGlyph {
                                Layout.preferredWidth: 15
                                Layout.preferredHeight: 15
                                kind: "network"
                                state: dockRoot.backend.network
                                strokeColor: v1NetChip.fg
                            }
                            Text {
                                text: dockRoot.backend.network.label || "OFF"
                                color: v1NetChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 13
                                font.weight: v1NetChip.lvl === "normal" ? Font.Normal : Font.DemiBold
                            }
                        }

                        MouseArea {
                            id: v1NetMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(v1NetChip, dockRoot.backend.network.tooltip || [], 0)
                            onExited: panelWin.leaveTipFor(v1NetChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: mouse => {
                                if (mouse.button === Qt.LeftButton && dockRoot.backend.network.portal_url) {
                                    panelWin.dismissTooltip()
                                    dockRoot.backend.send({ action: "network.portal" })
                                } else {
                                    panelWin.toggleDrawer("network", v1NetChip)
                                }
                            }
                        }
                    }

                    // 3. BLUETOOTH
                    Rectangle {
                        id: v1BtChip
                        readonly property string lvl: panelWin.btAlertLevel
                        readonly property color fg: panelWin.chipFg(lvl, v1BtMa.containsMouse, panelWin.drawerMode === "bluetooth")
                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.ceil(v1BtRow.implicitWidth) + 14
                        radius: 7
                        color: panelWin.chipBg(lvl, v1BtMa.containsMouse, panelWin.drawerMode === "bluetooth")

                        RowLayout {
                            id: v1BtRow
                            anchors.centerIn: parent
                            spacing: 5

                            StatusGlyph {
                                Layout.preferredWidth: 15
                                Layout.preferredHeight: 15
                                kind: "bluetooth"
                                state: dockRoot.backend.bluetooth
                                strokeColor: v1BtChip.fg
                            }
                            Text {
                                text: dockRoot.backend.bluetooth.label || "OFF"
                                color: v1BtChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 13
                                font.weight: v1BtChip.lvl === "normal" ? Font.Normal : Font.DemiBold
                            }
                            Text {
                                readonly property var bd: dockRoot.backend.bluetooth.battery_detail
                                readonly property bool hasLR: !!(bd && ((bd.left !== null && bd.left !== undefined) || (bd.right !== null && bd.right !== undefined)))
                                visible: !!dockRoot.backend.bluetooth.powered && hasLR
                                text: {
                                    if (!hasLR) return ""
                                    const chg = bd.left_charging ? "⚡" : ""
                                    return (bd.left !== null && bd.left !== undefined) ? ("L" + chg + bd.left) : "L--"
                                }
                                color: hasLR
                                    ? panelWin.btBudColor(bd.left, bd.left_charging, bd.left_in_case, v1BtChip.fg)
                                    : v1BtChip.fg
                                opacity: hasLR && ((bd.left === null || bd.left === undefined) || (!bd.left_charging && !bd.left_in_case && bd.left < 25)) ? 1.0 : 0.85
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                                font.weight: hasLR && ((bd.left === null || bd.left === undefined) || (!bd.left_charging && !bd.left_in_case && bd.left < 25)) ? Font.DemiBold : Font.Normal
                            }
                            Text {
                                readonly property var bd: dockRoot.backend.bluetooth.battery_detail
                                readonly property bool hasLR: !!(bd && ((bd.left !== null && bd.left !== undefined) || (bd.right !== null && bd.right !== undefined)))
                                visible: !!dockRoot.backend.bluetooth.powered && hasLR
                                text: {
                                    if (!hasLR) return ""
                                    const chg = bd.right_charging ? "⚡" : ""
                                    return (bd.right !== null && bd.right !== undefined) ? ("R" + chg + bd.right) : "R--"
                                }
                                color: hasLR
                                    ? panelWin.btBudColor(bd.right, bd.right_charging, bd.right_in_case, v1BtChip.fg)
                                    : v1BtChip.fg
                                opacity: hasLR && ((bd.right === null || bd.right === undefined) || (!bd.right_charging && !bd.right_in_case && bd.right < 25)) ? 1.0 : 0.85
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                                font.weight: hasLR && ((bd.right === null || bd.right === undefined) || (!bd.right_charging && !bd.right_in_case && bd.right < 25)) ? Font.DemiBold : Font.Normal
                            }
                            Text {
                                readonly property var bd: dockRoot.backend.bluetooth.battery_detail
                                readonly property bool hasCase: !!(bd && bd.case !== null && bd.case !== undefined)
                                visible: !!dockRoot.backend.bluetooth.powered && hasCase
                                text: hasCase ? ("C" + (bd.case_charging ? "⚡" : "") + bd.case) : ""
                                color: hasCase && !bd.case_charging && bd.case < 15 ? "#fca5a5" : v1BtChip.fg
                                opacity: hasCase && !bd.case_charging && bd.case < 15 ? 0.95 : 0.72
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                            }
                            Text {
                                readonly property var bd: dockRoot.backend.bluetooth.battery_detail
                                readonly property bool hasStructured: !!(bd && ((bd.left !== null && bd.left !== undefined) || (bd.right !== null && bd.right !== undefined) || (bd.case !== null && bd.case !== undefined)))
                                visible: !!dockRoot.backend.bluetooth.powered && !hasStructured && (dockRoot.backend.bluetooth.battery_text || "") !== ""
                                text: dockRoot.backend.bluetooth.battery_text || ""
                                color: v1BtChip.fg
                                opacity: 0.85
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                            }
                        }

                        MouseArea {
                            id: v1BtMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(v1BtChip, dockRoot.backend.bluetooth.tooltip || [], 0)
                            onExited: panelWin.leaveTipFor(v1BtChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: panelWin.toggleDrawer("bluetooth", v1BtChip)
                        }
                    }

                    // 4. GPU
                    Rectangle {
                        id: v1GpuChip
                        readonly property string lvl: panelWin.gpuAlertLevel
                        readonly property color fg: panelWin.chipFg(lvl, v1GpuMa.containsMouse, panelWin.drawerMode === "gpu")
                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.ceil(v1GpuRow.implicitWidth) + 14
                        radius: 7
                        color: panelWin.chipBg(lvl, v1GpuMa.containsMouse, panelWin.drawerMode === "gpu")

                        RowLayout {
                            id: v1GpuRow
                            anchors.centerIn: parent
                            spacing: 5

                            StatusGlyph {
                                Layout.preferredWidth: 15
                                Layout.preferredHeight: 15
                                kind: "gpu"
                                state: dockRoot.backend.gpu
                                strokeColor: v1GpuChip.fg
                            }
                            Text {
                                text: panelWin.gpuCompactLabel
                                color: v1GpuChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 13
                                font.weight: v1GpuChip.lvl === "normal" ? Font.Normal : Font.DemiBold
                            }
                        }

                        MouseArea {
                            id: v1GpuMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(v1GpuChip, dockRoot.backend.gpu.tooltip || [], 0)
                            onExited: panelWin.leaveTipFor(v1GpuChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: panelWin.toggleDrawer("gpu", v1GpuChip)
                        }
                    }

                    // 5. BATTERY
                    Rectangle {
                        id: v1BatChip
                        readonly property string lvl: panelWin.batAlertLevel
                        readonly property color fg: panelWin.chipFg(lvl, v1BatMa.containsMouse, panelWin.drawerMode === "battery")
                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.ceil(v1BatRow.implicitWidth) + 14
                        radius: 7
                        color: panelWin.chipBg(lvl, v1BatMa.containsMouse, panelWin.drawerMode === "battery")

                        RowLayout {
                            id: v1BatRow
                            anchors.centerIn: parent
                            spacing: 5

                            StatusGlyph {
                                Layout.preferredWidth: 15
                                Layout.preferredHeight: 15
                                kind: "battery"
                                state: dockRoot.backend.battery
                                strokeColor: v1BatChip.fg
                            }
                            Text {
                                text: panelWin.batCompactLabel
                                color: v1BatChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 13
                                font.weight: v1BatChip.lvl === "normal" ? Font.Normal : Font.DemiBold
                            }
                        }

                        MouseArea {
                            id: v1BatMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(v1BatChip, dockRoot.backend.battery.tooltip || [], 0)
                            onExited: panelWin.leaveTipFor(v1BatChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: panelWin.toggleDrawer("battery", v1BatChip)
                        }
                    }

                    // Divider before clock
                    Rectangle {
                        implicitWidth: 1
                        implicitHeight: 16
                        color: "#28ffffff"
                        Layout.leftMargin: 4
                        Layout.rightMargin: 4
                    }

                    // 6. CLOCK (always last)
                    Rectangle {
                        id: v1ClockChip
                        implicitHeight: dockRoot.chipHeight
                        implicitWidth: Math.ceil(v1ClockRow.implicitWidth) + 16
                        radius: 7
                        color: panelWin.drawerMode === "clock"
                            ? "#364059"
                            : (v1ClkMa.containsMouse ? "#1affffff" : "transparent")

                        RowLayout {
                            id: v1ClockRow
                            anchors.centerIn: parent
                            anchors.verticalCenterOffset: -1
                            spacing: 6

                            Text {
                                text: panelWin.pad2(dockRoot.clock.hours) + ":" + panelWin.pad2(dockRoot.clock.minutes)
                                color: "#f5f8ff"
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 13
                                font.weight: Font.DemiBold
                            }
                            Text {
                                text: panelWin.shortDateZh(dockRoot.clock.date)
                                color: "#9ba8c4"
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                            }
                        }

                        // Subtle day progress hairline along bottom edge
                        Rectangle {
                            anchors.left: parent.left
                            anchors.right: parent.right
                            anchors.leftMargin: 8
                            anchors.rightMargin: 8
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 2
                            height: 2
                            radius: 1
                            color: "#26ffffff"

                            Rectangle {
                                anchors.left: parent.left
                                anchors.top: parent.top
                                anchors.bottom: parent.bottom
                                width: Math.max(2, parent.width * panelWin.dayProgress(dockRoot.clock.date))
                                radius: 1
                                color: "#60a5fa"
                            }
                        }

                        MouseArea {
                            id: v1ClkMa
                            anchors.fill: parent
                            hoverEnabled: true
                            acceptedButtons: Qt.LeftButton | Qt.RightButton
                            cursorShape: Qt.PointingHandCursor
                            onEntered: panelWin.showTipFor(v1ClockChip, panelWin.clockTooltip(dockRoot.clock.date), 0)
                            onExited: panelWin.leaveTipFor(v1ClockChip)
                            onPressed: panelWin.dismissTooltip()
                            onClicked: panelWin.toggleDrawer("clock", v1ClockChip)
                        }
                    }
                }
            }

            // Unified floating hover tooltip above status bar
            PopupWindow {
                id: tipPopup
                visible: panelWin.dockShown
                    && panelWin.tipVisible
                    && panelWin.drawerMode === ""
                    && !dockRoot.popupMapped
                    && !dockRoot.tipSuppressed
                    && panelWin.tipAnchor !== null
                    && panelWin.tipAnchor.parent !== null
                    && panelWin.tipLines.length > 0
                color: "transparent"
                grabFocus: false

                anchor.item: (panelWin.tipAnchor && panelWin.tipAnchor.parent) ? panelWin.tipAnchor : taskbar
                anchor.edges: Edges.Top
                anchor.gravity: Edges.Top
                anchor.margins.bottom: 6
                anchor.adjustment: PopupAdjustment.Slide

                implicitWidth: Math.ceil(tipCol.implicitWidth) + 20
                implicitHeight: Math.ceil(tipCol.implicitHeight) + 14

                Rectangle {
                    anchors.fill: parent
                    radius: 8
                    color: "#f7202636"
                    border.color: "#3d4866"
                    border.width: 1

                    ColumnLayout {
                        id: tipCol
                        anchors.centerIn: parent
                        spacing: 3

                        Repeater {
                            model: panelWin.tipLines
                            Text {
                                required property string modelData
                                required property int index
                                Layout.maximumWidth: 420
                                elide: Text.ElideRight
                                text: modelData
                                color: index === 0 ? "#f4f7ff" : "#9aa5be"
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: index === 0 ? 12 : 10
                                font.bold: index === 0
                            }
                        }
                    }
                }
            }

            // Brief floating toast above right tray (e.g. "Copied: ...") when standalone tray popup is closed
            PopupWindow {
                id: dockToastWin
                visible: panelWin.dockShown && dockRoot.backend.toastText !== ""
                color: "transparent"
                grabFocus: false

                anchor.item: rightZone
                anchor.edges: Edges.Top
                anchor.gravity: Edges.Top
                anchor.margins.bottom: 6
                anchor.adjustment: PopupAdjustment.Slide

                implicitWidth: Math.ceil(dockToastLabel.implicitWidth) + 22
                implicitHeight: Math.ceil(dockToastLabel.implicitHeight) + 12

                Rectangle {
                    anchors.fill: parent
                    radius: 7
                    color: "#1a3b2e"
                    border.color: "#2f8f66"
                    border.width: 1

                    Text {
                        id: dockToastLabel
                        anchors.centerIn: parent
                        text: dockRoot.backend.toastText
                        color: "#9ef5cc"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 11
                        font.bold: true
                    }
                }
            }
        }
    }
}
