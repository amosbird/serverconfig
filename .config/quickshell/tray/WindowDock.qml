import QtQuick
import QtQuick.Layouts
import QtQuick.Window
import Quickshell

Scope {
    id: dockRoot
    required property var backend
    required property var clock
    required property var thirdPartyItems
    property bool trayOpen: false
    property bool clockDrawerOpen: false

    // Single warm persistent FloatingWindow state shared across screens (small card-sized surface,
    // zero 4K fullscreen compositing, zero GLX cold-start, atomic pre-map geometry so it opens at
    // final size & position in one shot, native X11 focus / Esc / single-click-outside dismissal).
    property string drawerMode: ""
    property bool popupMapped: false
    property bool drawerFocusArmed: false
    property bool tipSuppressed: false
    property var activeOverflowItems: []
    property var activeScreenObj: null
    property var activeAnchorItem: null
    property int activeBarHeight: 34

    onTrayOpenChanged: {
        if (trayOpen) closeDrawer()
    }

    Timer {
        id: tipCooldownTimer
        interval: 550
        onTriggered: dockRoot.tipSuppressed = false
    }

    function computePopupSize() {
        if (drawerMode === "overflow") {
            return {
                w: Math.max(168, Math.ceil(ovCol.implicitWidth) + 22),
                h: Math.max(72, Math.ceil(ovCol.implicitHeight) + 20)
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

    function commitAndShowPopup() {
        if (drawerMode === "") return
        const sz = computePopupSize()
        placePopupAtomic(sz.w, sz.h)
        if (!popupMapped) {
            // Map ONLY after final size & (x, y) are already committed -> single-shot render, zero jump.
            popupMapped = true
        }
    }

    function closeDrawer() {
        const wasOpen = (drawerMode !== "" || popupMapped)
        const wasSysmon = (drawerMode === "sysmon")
        drawerArmTimer.stop()
        drawerFocusCheckTimer.stop()
        popupMapped = false
        drawerFocusArmed = false
        drawerMode = ""
        activeAnchorItem = null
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
        if (drawerMode === name) {
            closeDrawer()
        } else {
            const wasSysmon = (drawerMode === "sysmon")
            drawerFocusArmed = false
            tipSuppressed = true
            tipCooldownTimer.stop()
            activeScreenObj = screenObj
            activeAnchorItem = anchorItem
            activeBarHeight = barH || 34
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
        if (drawerMode === "sni" && dockDrawer.sniItem === sniItem) {
            closeDrawer()
        } else {
            const wasSysmon = (drawerMode === "sysmon")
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
                                                item.activate()
                                                dockRoot.closeDrawer()
                                            }
                                        } else {
                                            item.activate()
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
                const sx = Math.round(modelData.x * dpr)
                const sy = Math.round(modelData.y * dpr)
                for (let i = 0; i < list.length; i++) {
                    if (Math.abs(list[i].x - sx) <= 4 && Math.abs(list[i].y - sy) <= 4)
                        return list[i]
                }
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

            // Separate dynamic SNI icons:
            // - Always pin WeCom & WeChat directly on the bar across every workspace so
            //   unread message tray-icon flashing is always visible at a glance.
            // - Also surface any SNI icon belonging to an app currently open on this workspace.
            // - Remaining background tray icons (iOA, Telegram, CopyQ, Flameshot, ...) tuck into ^.
            readonly property var splitTrayItems: {
                const items = dockRoot.thirdPartyItems || []
                const pinnedWecom = []
                const pinnedWechat = []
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

                    if (isWecom) {
                        pinnedWecom.push(it)
                        continue
                    }
                    if (isWechat) {
                        pinnedWechat.push(it)
                        continue
                    }

                    let matched = false
                    for (let j = 0; j < dockWindows.length; j++) {
                        const app = (dockWindows[j].app || "").toLowerCase()
                        if (app.length >= 3 && hay.indexOf(app) !== -1) {
                            matched = true
                            break
                        }
                    }
                    if (matched) wsDirect.push(it)
                    else overflow.push(it)
                }
                return {
                    direct: pinnedWecom.concat(pinnedWechat, wsDirect),
                    overflow: overflow
                }
            }

            readonly property var workspaceTrayItems: splitTrayItems.direct
            readonly property var overflowTrayItems: splitTrayItems.overflow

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
                if (b.muted || (b.profile || "").toLowerCase() === "hfp") return "warn"
                return "normal"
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
            implicitHeight: 34

            // Unified hover tooltip state
            property var tipAnchor: null
            property var tipLines: []
            property int tipWid: 0
            property bool tipVisible: false

            // Mirror shared drawer mode from dockRoot for chip highlight bindings
            readonly property string drawerMode: dockRoot.drawerMode

            onGroupNameChanged: {
                if (dockRoot.drawerMode !== "") dockRoot.closeDrawer()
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

            function dismissTooltip() {
                tipShowTimer.stop()
                tipHideTimer.stop()
                tipVisible = false
                tipAnchor = null
                tipLines = []
                tipWid = 0
            }

            function showTipFor(anchorItem, lines, wid) {
                if (!lines || lines.length === 0 || drawerMode !== "" || dockRoot.popupMapped || dockRoot.tipSuppressed)
                    return
                tipHideTimer.stop()
                tipAnchor = anchorItem
                tipLines = lines
                tipWid = wid || 0
                if (!tipVisible) {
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
                const state = w.minimized ? "已最小化 · "
                    : (w.maximized ? "已最大化 · "
                        : (w.focused ? "当前焦点 · " : ""))
                const hint = panelWin.isDesktopMode
                    ? "左键切换/最小化 · 右键最大化/还原 · 中键关闭"
                    : "左键切换焦点 · 中键关闭"
                return [title, state + hint]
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
                let sameIds = dockModel.count === items.length
                if (sameIds) {
                    for (let i = 0; i < items.length; i++) {
                        if (dockModel.get(i).wid !== items[i].wid) {
                            sameIds = false
                            break
                        }
                    }
                }
                if (sameIds) {
                    for (let i = 0; i < items.length; i++) {
                        const src = items[i]
                        const dst = dockModel.get(i)
                        if (dst.title !== (src.title || "")) dockModel.setProperty(i, "title", src.title || "")
                        if (dst.app !== (src.app || "")) dockModel.setProperty(i, "app", src.app || "")
                        if (dst.icon !== (src.icon || "")) dockModel.setProperty(i, "icon", src.icon || "")
                        if (dst.focused !== !!src.focused) dockModel.setProperty(i, "focused", !!src.focused)
                        if (dst.minimized !== !!src.minimized) dockModel.setProperty(i, "minimized", !!src.minimized)
                        if (dst.maximized !== !!src.maximized) dockModel.setProperty(i, "maximized", !!src.maximized)
                        if (dst.urgent !== !!src.urgent) dockModel.setProperty(i, "urgent", !!src.urgent)
                    }
                    if (tipWid > 0) {
                        for (let i = 0; i < items.length; i++) {
                            if (items[i].wid === tipWid) {
                                tipLines = windowTipLines(items[i])
                                break
                            }
                        }
                    }
                    return
                }
                if (tipWid > 0) dismissTooltip()
                dockModel.clear()
                for (let i = 0; i < items.length; i++) {
                    const src = items[i]
                    dockModel.append({
                        wid: src.wid,
                        title: src.title || "",
                        app: src.app || "",
                        icon: src.icon || "",
                        focused: !!src.focused,
                        minimized: !!src.minimized,
                        maximized: !!src.maximized,
                        urgent: !!src.urgent
                    })
                }
            }

            onDockWindowsChanged: syncDockModel(dockWindows)
            Component.onCompleted: syncDockModel(dockWindows)

            onDockShownChanged: {
                if (!dockShown) {
                    dismissTooltip()
                    closeDrawer()
                }
            }

            Connections {
                target: dockRoot
                function onTrayOpenChanged() {
                    if (dockRoot.trayOpen) {
                        panelWin.dismissTooltip()
                    }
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
                interval: 380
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

            // V1 Quiet Linear / macOS 34px bottom status bar (lifted slate-graphite surface)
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
                    anchors.leftMargin: 10
                    anchors.verticalCenter: parent.verticalCenter
                    spacing: 7

                    Rectangle {
                        height: 24
                        implicitWidth: wsChipRow.implicitWidth + 16
                        radius: 6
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
                                Layout.preferredWidth: 14
                                Layout.preferredHeight: 14
                                sourceSize.width: 28
                                sourceSize.height: 28
                                fillMode: Image.PreserveAspectFit
                                smooth: true
                                mipmap: true
                            }

                            StatusGlyph {
                                visible: panelWin.wsIconPath === ""
                                Layout.preferredWidth: 14
                                Layout.preferredHeight: 14
                                kind: panelWin.wsIconKind
                                strokeColor: panelWin.wsColor
                            }

                            Text {
                                text: panelWin.displayWsName
                                color: "#f5f8ff"
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                                font.weight: Font.DemiBold
                            }
                        }
                    }

                    Text {
                        visible: panelWin.showCenterWindows && panelWin.dockWindows.length > 0
                        text: panelWin.dockWindows.length + " 窗口"
                        color: "#8d99b5"
                        font.family: "Noto Sans CJK SC"
                        font.pixelSize: 11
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
                        anchors.horizontalCenter: parent.horizontalCenter
                        width: Math.min(parent.width, tileRow.implicitWidth)
                        height: 26
                        contentWidth: tileRow.implicitWidth
                        contentHeight: height
                        interactive: contentWidth > width
                        boundsBehavior: Flickable.StopAtBounds

                        RowLayout {
                            id: tileRow
                            height: parent.height
                            spacing: 5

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

                                    Layout.preferredHeight: 24
                                    Layout.alignment: Qt.AlignVCenter
                                    readonly property int targetWidth: {
                                        const count = Math.max(1, dockModel.count)
                                        const avail = Math.max(200, centerContainer.width - (count - 1) * 5)
                                        const per = Math.floor(avail / count)
                                        return Math.max(108, Math.min(196, per))
                                    }
                                    TextMetrics {
                                        id: titleMetrics
                                        font.family: "Noto Sans CJK SC"
                                        font.pixelSize: 12
                                        font.weight: tile.isFocused ? Font.Medium : Font.Normal
                                        text: (tile.isMinimized ? "▾ " : "") + tile.displayTitle
                                    }
                                    Layout.preferredWidth: Math.min(
                                        targetWidth,
                                        Math.max(104, Math.ceil(titleMetrics.advanceWidth) + 54)
                                    )
                                    radius: 6
                                    opacity: isMinimized ? 0.52 : 1.0
                                    color: isUrgent
                                        ? "#42f87171"
                                        : (isFocused
                                            ? "#323b50"
                                            : (isHovered ? "#2b3346" : "#12ffffff"))
                                    border.width: 1
                                    border.color: isUrgent
                                        ? "#aaf87171"
                                        : (isFocused ? "#526082" : (isHovered ? "#3f4a66" : "#16ffffff"))

                                    // Crisp bottom focus bar inside active window pill
                                    Rectangle {
                                        visible: tile.isFocused && !tile.isUrgent
                                        anchors.horizontalCenter: parent.horizontalCenter
                                        anchors.bottom: parent.bottom
                                        anchors.bottomMargin: 1
                                        width: Math.min(20, Math.max(12, parent.width * 0.22))
                                        height: 2
                                        radius: 1
                                        color: panelWin.wsAccent
                                        z: 2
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
                                            panelWin.showTipFor(
                                                tile,
                                                panelWin.windowTipLines({
                                                    title: tile.title,
                                                    app: tile.app,
                                                    focused: tile.focused,
                                                    minimized: tile.minimized,
                                                    maximized: tile.maximized
                                                }),
                                                tile.wid
                                            )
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
                                        anchors.leftMargin: 8
                                        anchors.rightMargin: 5
                                        spacing: 6
                                        z: 1

                                        Image {
                                            visible: tile.iconPath !== ""
                                            source: tile.iconPath !== "" ? ("file://" + tile.iconPath) : ""
                                            Layout.preferredWidth: 15
                                            Layout.preferredHeight: 15
                                            sourceSize.width: 30
                                            sourceSize.height: 30
                                            fillMode: Image.PreserveAspectFit
                                            smooth: true
                                            mipmap: true
                                        }

                                        Rectangle {
                                            visible: tile.iconPath === ""
                                            Layout.preferredWidth: 15
                                            Layout.preferredHeight: 15
                                            radius: 4
                                            color: tile.isFocused ? "#3b5984" : "#2d3448"

                                            Text {
                                                anchors.centerIn: parent
                                                text: tile.displayTitle.length > 0 ? tile.displayTitle[0].toUpperCase() : "W"
                                                color: "#eef3ff"
                                                font.family: "Noto Sans CJK SC"
                                                font.pixelSize: 9
                                                font.bold: true
                                            }
                                        }

                                        Text {
                                            Layout.fillWidth: true
                                            text: (tile.isMinimized ? "▾ " : "") + tile.displayTitle
                                            color: tile.isFocused ? "#f8faff" : "#c2cce0"
                                            font.family: "Noto Sans CJK SC"
                                            font.pixelSize: 12
                                            font.weight: tile.isFocused ? Font.Medium : Font.Normal
                                            elide: Text.ElideRight
                                        }

                                        Rectangle {
                                            Layout.preferredWidth: 16
                                            Layout.preferredHeight: 16
                                            radius: 4
                                            visible: tile.isHovered
                                            color: closeMa.containsMouse ? "#c84646" : "transparent"

                                            Text {
                                                anchors.centerIn: parent
                                                text: "×"
                                                color: closeMa.containsMouse ? "#ffffff" : "#8d98b0"
                                                font.pixelSize: 12
                                                font.bold: true
                                            }

                                            MouseArea {
                                                id: closeMa
                                                anchors.fill: parent
                                                hoverEnabled: true
                                                cursorShape: Qt.PointingHandCursor
                                                z: 2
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

                // RIGHT ZONE: V1 quiet monochrome status strip + ^ overflow tray + clock
                RowLayout {
                    id: rightZone
                    anchors.right: parent.right
                    anchors.rightMargin: 10
                    anchors.verticalCenter: parent.verticalCenter
                    spacing: 2

                    // Workspace-matched dynamic SNI icons
                    Repeater {
                        model: panelWin.workspaceTrayItems
                        delegate: Rectangle {
                            id: wsSniTile
                            required property var modelData
                            readonly property var item: modelData
                            readonly property bool isActive: panelWin.drawerMode === "sni" && dockDrawer.sniItem === item

                            implicitWidth: 26
                            implicitHeight: 24
                            radius: 6
                            color: isActive ? "#364059" : (wsSniMa.containsMouse ? "#1affffff" : "transparent")

                            Image {
                                anchors.centerIn: parent
                                width: 16
                                height: 16
                                source: item.icon || ""
                                sourceSize.width: 32
                                sourceSize.height: 32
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
                                            item.activate()
                                        }
                                    } else {
                                        panelWin.closeDrawer()
                                        item.activate()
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
                        implicitWidth: 24
                        implicitHeight: 24
                        radius: 6
                        color: panelWin.drawerMode === "overflow"
                            ? "#364059"
                            : (ovMa.containsMouse ? "#1affffff" : "transparent")

                        StatusGlyph {
                            anchors.centerIn: parent
                            width: 13
                            height: 13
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
                        implicitHeight: 14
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

                        implicitHeight: 24
                        implicitWidth: Math.ceil(v1SysmonRow.implicitWidth) + 12
                        radius: 6
                        color: isOpen ? "#364059" : (isHov ? "#1affffff" : "transparent")

                        TextMetrics {
                            id: sysPctMetrics
                            text: "100%"
                            font.family: "monospace"
                            font.pixelSize: 11
                            font.weight: Font.Medium
                        }
                        readonly property int fixedPctW: Math.ceil(sysPctMetrics.advanceWidth)

                        RowLayout {
                            id: v1SysmonRow
                            anchors.centerIn: parent
                            spacing: 6

                            // CPU: live 26x13 sparkline + fixed-width tabular %
                            Rectangle {
                                implicitHeight: 20
                                implicitWidth: Math.ceil(cpuSubRow.implicitWidth) + 8
                                radius: 4
                                color: v1SysmonChip.cpuLvl === "danger"
                                    ? "#33f87171"
                                    : (v1SysmonChip.cpuLvl === "warn" ? "#2ef59e0b" : "transparent")

                                RowLayout {
                                    id: cpuSubRow
                                    anchors.centerIn: parent
                                    spacing: 4

                                    SysmonSparkline {
                                        Layout.preferredWidth: 26
                                        Layout.preferredHeight: 13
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
                                        font.pixelSize: 11
                                        font.weight: v1SysmonChip.cpuLvl === "normal" ? Font.Medium : Font.DemiBold
                                    }
                                }
                            }

                            // Memory: live filled RAM icon + fixed-width tabular %
                            Rectangle {
                                implicitHeight: 20
                                implicitWidth: Math.ceil(memSubRow.implicitWidth) + 8
                                radius: 4
                                color: v1SysmonChip.memLvl === "danger"
                                    ? "#33f87171"
                                    : (v1SysmonChip.memLvl === "warn" ? "#2ef59e0b" : "transparent")

                                RowLayout {
                                    id: memSubRow
                                    anchors.centerIn: parent
                                    spacing: 3

                                    StatusGlyph {
                                        Layout.preferredWidth: 13
                                        Layout.preferredHeight: 13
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
                                        font.pixelSize: 11
                                        font.weight: v1SysmonChip.memLvl === "normal" ? Font.Medium : Font.DemiBold
                                    }
                                }
                            }

                            // Disk: circular capacity ring gauge + I/O dot + fixed-width tabular %
                            Rectangle {
                                implicitHeight: 20
                                implicitWidth: Math.ceil(dskSubRow.implicitWidth) + 8
                                radius: 4
                                color: v1SysmonChip.dskLvl === "danger"
                                    ? "#33f87171"
                                    : (v1SysmonChip.dskLvl === "warn" ? "#2ef59e0b" : "transparent")

                                RowLayout {
                                    id: dskSubRow
                                    anchors.centerIn: parent
                                    spacing: 3

                                    StatusGlyph {
                                        Layout.preferredWidth: 13
                                        Layout.preferredHeight: 13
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
                                        font.pixelSize: 11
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

                    // Divider between system telemetry and hardware chips
                    Rectangle {
                        implicitWidth: 1
                        implicitHeight: 14
                        color: "#28ffffff"
                        Layout.leftMargin: 4
                        Layout.rightMargin: 4
                    }

                    // 1. IME (fcitx5)
                    Rectangle {
                        id: v1ImeChip
                        readonly property string lvl: dockRoot.backend.fcitx5.running === false ? "danger" : "normal"
                        implicitHeight: 24
                        implicitWidth: Math.max(26, Math.ceil(v1ImeText.implicitWidth) + 14)
                        radius: 6
                        color: panelWin.chipBg(lvl, v1ImeMa.containsMouse, panelWin.drawerMode === "fcitx5")

                        Text {
                            id: v1ImeText
                            anchors.centerIn: parent
                            text: dockRoot.backend.fcitx5.label || "—"
                            color: panelWin.chipFg(v1ImeChip.lvl, v1ImeMa.containsMouse, panelWin.drawerMode === "fcitx5")
                            font.family: "Noto Sans CJK SC"
                            font.pixelSize: 12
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
                        implicitHeight: 24
                        implicitWidth: Math.ceil(v1NetRow.implicitWidth) + 14
                        radius: 6
                        color: panelWin.chipBg(lvl, v1NetMa.containsMouse, panelWin.drawerMode === "network")

                        RowLayout {
                            id: v1NetRow
                            anchors.centerIn: parent
                            spacing: 4

                            StatusGlyph {
                                Layout.preferredWidth: 14
                                Layout.preferredHeight: 14
                                kind: "network"
                                state: dockRoot.backend.network
                                strokeColor: v1NetChip.fg
                            }
                            Text {
                                text: dockRoot.backend.network.label || "OFF"
                                color: v1NetChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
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
                        implicitHeight: 24
                        implicitWidth: Math.ceil(v1BtRow.implicitWidth) + 14
                        radius: 6
                        color: panelWin.chipBg(lvl, v1BtMa.containsMouse, panelWin.drawerMode === "bluetooth")

                        RowLayout {
                            id: v1BtRow
                            anchors.centerIn: parent
                            spacing: 4

                            StatusGlyph {
                                Layout.preferredWidth: 14
                                Layout.preferredHeight: 14
                                kind: "bluetooth"
                                state: dockRoot.backend.bluetooth
                                strokeColor: v1BtChip.fg
                            }
                            Text {
                                text: dockRoot.backend.bluetooth.label || "OFF"
                                color: v1BtChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                                font.weight: v1BtChip.lvl === "normal" ? Font.Normal : Font.DemiBold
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
                        implicitHeight: 24
                        implicitWidth: Math.ceil(v1GpuRow.implicitWidth) + 14
                        radius: 6
                        color: panelWin.chipBg(lvl, v1GpuMa.containsMouse, panelWin.drawerMode === "gpu")

                        RowLayout {
                            id: v1GpuRow
                            anchors.centerIn: parent
                            spacing: 4

                            StatusGlyph {
                                Layout.preferredWidth: 14
                                Layout.preferredHeight: 14
                                kind: "gpu"
                                state: dockRoot.backend.gpu
                                strokeColor: v1GpuChip.fg
                            }
                            Text {
                                text: panelWin.gpuCompactLabel
                                color: v1GpuChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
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
                        implicitHeight: 24
                        implicitWidth: Math.ceil(v1BatRow.implicitWidth) + 14
                        radius: 6
                        color: panelWin.chipBg(lvl, v1BatMa.containsMouse, panelWin.drawerMode === "battery")

                        RowLayout {
                            id: v1BatRow
                            anchors.centerIn: parent
                            spacing: 4

                            StatusGlyph {
                                Layout.preferredWidth: 14
                                Layout.preferredHeight: 14
                                kind: "battery"
                                state: dockRoot.backend.battery
                                strokeColor: v1BatChip.fg
                            }
                            Text {
                                text: panelWin.batCompactLabel
                                color: v1BatChip.fg
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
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
                        implicitHeight: 14
                        color: "#28ffffff"
                        Layout.leftMargin: 4
                        Layout.rightMargin: 4
                    }

                    // 6. CLOCK (always last)
                    Rectangle {
                        id: v1ClockChip
                        implicitHeight: 24
                        implicitWidth: Math.ceil(v1ClockRow.implicitWidth) + 16
                        radius: 6
                        color: panelWin.drawerMode === "clock"
                            ? "#364059"
                            : (v1ClkMa.containsMouse ? "#1affffff" : "transparent")

                        RowLayout {
                            id: v1ClockRow
                            anchors.centerIn: parent
                            spacing: 6

                            Text {
                                text: panelWin.pad2(dockRoot.clock.hours) + ":" + panelWin.pad2(dockRoot.clock.minutes)
                                color: "#f5f8ff"
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 12
                                font.weight: Font.Medium
                            }
                            Text {
                                text: panelWin.shortDateZh(dockRoot.clock.date)
                                color: "#9ba8c4"
                                font.family: "Noto Sans CJK SC"
                                font.pixelSize: 11
                            }
                        }

                        // Subtle day progress hairline along bottom edge
                        Rectangle {
                            anchors.left: parent.left
                            anchors.right: parent.right
                            anchors.leftMargin: 8
                            anchors.rightMargin: 8
                            anchors.bottom: parent.bottom
                            anchors.bottomMargin: 1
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
                visible: panelWin.dockShown && !dockRoot.trayOpen && dockRoot.backend.toastText !== ""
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
