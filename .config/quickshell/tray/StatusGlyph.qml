import QtQuick

Canvas {
    id: glyph
    property string kind: ""
    property color strokeColor: "#adb7cc"
    property var state: ({})

    implicitWidth: 14
    implicitHeight: 14

    onKindChanged: requestPaint()
    onStrokeColorChanged: requestPaint()
    onStateChanged: requestPaint()

    onPaint: {
        const ctx = getContext("2d")
        ctx.reset()
        ctx.clearRect(0, 0, width, height)
        const s = Math.min(width, height) / 24.0
        ctx.save()
        ctx.scale(s, s)
        ctx.strokeStyle = strokeColor
        ctx.fillStyle = strokeColor
        ctx.lineCap = "round"
        ctx.lineJoin = "round"
        ctx.lineWidth = 2.1

        const k = glyph.kind

        if (k === "home") {
            ctx.beginPath()
            ctx.moveTo(3, 10.5)
            ctx.lineTo(12, 3)
            ctx.lineTo(21, 10.5)
            ctx.stroke()
            ctx.beginPath()
            ctx.moveTo(5.5, 9.5)
            ctx.lineTo(5.5, 20)
            ctx.lineTo(18.5, 20)
            ctx.lineTo(18.5, 9.5)
            ctx.stroke()
        } else if (k === "local") {
            ctx.beginPath()
            ctx.roundedRect(3, 4, 18, 16, 2.5, 2.5)
            ctx.stroke()
            ctx.beginPath()
            ctx.moveTo(7, 9)
            ctx.lineTo(10.5, 12)
            ctx.lineTo(7, 15)
            ctx.moveTo(12.5, 15)
            ctx.lineTo(17, 15)
            ctx.stroke()
        } else if (k === "work") {
            ctx.beginPath()
            ctx.moveTo(8, 7)
            ctx.lineTo(8, 5)
            ctx.quadraticCurveTo(8, 3.5, 9.5, 3.5)
            ctx.lineTo(14.5, 3.5)
            ctx.quadraticCurveTo(16, 3.5, 16, 5)
            ctx.lineTo(16, 7)
            ctx.stroke()
            ctx.beginPath()
            ctx.roundedRect(3, 7, 18, 13, 2.5, 2.5)
            ctx.moveTo(3, 12)
            ctx.lineTo(21, 12)
            ctx.stroke()
        } else if (k === "remote") {
            ctx.beginPath()
            ctx.roundedRect(3, 4, 18, 6.2, 1.8, 1.8)
            ctx.roundedRect(3, 13.8, 18, 6.2, 1.8, 1.8)
            ctx.moveTo(11, 7.1)
            ctx.lineTo(17.5, 7.1)
            ctx.moveTo(11, 16.9)
            ctx.lineTo(17.5, 16.9)
            ctx.stroke()
            ctx.beginPath()
            ctx.arc(7, 7.1, 1.2, 0, Math.PI * 2)
            ctx.arc(7, 16.9, 1.2, 0, Math.PI * 2)
            ctx.fill()
        } else if (k === "windows") {
            ctx.beginPath()
            ctx.roundedRect(3, 3, 8.2, 8.2, 1.3, 1.3)
            ctx.roundedRect(12.8, 3, 8.2, 8.2, 1.3, 1.3)
            ctx.roundedRect(3, 12.8, 8.2, 8.2, 1.3, 1.3)
            ctx.roundedRect(12.8, 12.8, 8.2, 8.2, 1.3, 1.3)
            ctx.fill()
        } else if (k === "docs") {
            ctx.beginPath()
            ctx.roundedRect(5, 2.5, 14, 19, 2, 2)
            ctx.moveTo(8.5, 8)
            ctx.lineTo(15.5, 8)
            ctx.moveTo(8.5, 12)
            ctx.lineTo(15.5, 12)
            ctx.moveTo(8.5, 16)
            ctx.lineTo(13, 16)
            ctx.stroke()
        } else if (k === "notes") {
            ctx.beginPath()
            ctx.moveTo(12, 20)
            ctx.lineTo(20.5, 20)
            ctx.moveTo(15.5, 3.8)
            ctx.lineTo(20.2, 8.5)
            ctx.lineTo(8.5, 20.2)
            ctx.lineTo(3.5, 20.5)
            ctx.lineTo(4.2, 15.5)
            ctx.closePath()
            ctx.stroke()
        } else if (k === "ops") {
            ctx.beginPath()
            ctx.arc(12, 12, 4, 0, Math.PI * 2)
            ctx.stroke()
            for (let i = 0; i < 6; i++) {
                const ang = i * Math.PI / 3
                ctx.beginPath()
                ctx.moveTo(12 + Math.cos(ang) * 6.5, 12 + Math.sin(ang) * 6.5)
                ctx.lineTo(12 + Math.cos(ang) * 9.5, 12 + Math.sin(ang) * 9.5)
                ctx.stroke()
            }
        } else if (k === "lab") {
            ctx.beginPath()
            ctx.moveTo(9, 3)
            ctx.lineTo(15, 3)
            ctx.moveTo(10, 3)
            ctx.lineTo(10, 9.2)
            ctx.lineTo(4.8, 18.4)
            ctx.quadraticCurveTo(4, 20.5, 6.2, 20.5)
            ctx.lineTo(17.8, 20.5)
            ctx.quadraticCurveTo(20, 20.5, 19.2, 18.4)
            ctx.lineTo(14, 9.2)
            ctx.lineTo(14, 3)
            ctx.stroke()
        } else if (k === "chevron") {
            ctx.lineWidth = 2.4
            ctx.beginPath()
            ctx.moveTo(6.5, 15)
            ctx.lineTo(12, 9.5)
            ctx.lineTo(17.5, 15)
            ctx.stroke()
        } else if (k === "network") {
            const nk = (glyph.state && glyph.state.kind) || "offline"
            if (nk === "eth") {
                ctx.beginPath()
                ctx.roundedRect(3, 5, 18, 12, 2, 2)
                ctx.moveTo(8, 17)
                ctx.lineTo(8, 20)
                ctx.moveTo(16, 17)
                ctx.lineTo(16, 20)
                ctx.moveTo(6, 20)
                ctx.lineTo(18, 20)
                ctx.stroke()
            } else {
                const bars = (glyph.state && glyph.state.bars != null) ? glyph.state.bars : (nk === "offline" ? 0 : 4)
                const radii = [5.2, 9.2, 13.2]
                for (let i = 0; i < 3; i++) {
                    ctx.globalAlpha = (nk === "offline") ? 0.35 : (bars > i ? 1.0 : 0.28)
                    ctx.beginPath()
                    ctx.arc(12, 19.5, radii[i], -Math.PI * 0.77, -Math.PI * 0.23)
                    ctx.stroke()
                }
                ctx.globalAlpha = (nk === "offline") ? 0.45 : 1.0
                ctx.beginPath()
                ctx.arc(12, 19.2, 1.5, 0, Math.PI * 2)
                ctx.fill()
                if (nk === "offline") {
                    ctx.globalAlpha = 1.0
                    ctx.beginPath()
                    ctx.moveTo(4, 4)
                    ctx.lineTo(20, 20)
                    ctx.stroke()
                }
            }
        } else if (k === "bluetooth") {
            const powered = !glyph.state || glyph.state.powered !== false
            ctx.globalAlpha = powered ? 1.0 : 0.45
            ctx.beginPath()
            ctx.moveTo(7, 7)
            ctx.lineTo(17, 17)
            ctx.lineTo(12, 21.5)
            ctx.lineTo(12, 2.5)
            ctx.lineTo(17, 7)
            ctx.lineTo(7, 17)
            ctx.stroke()
        } else if (k === "gpu") {
            ctx.lineWidth = 1.9
            ctx.beginPath()
            ctx.roundedRect(6, 6, 12, 12, 2, 2)
            ctx.moveTo(9, 2.5); ctx.lineTo(9, 6)
            ctx.moveTo(15, 2.5); ctx.lineTo(15, 6)
            ctx.moveTo(9, 18); ctx.lineTo(9, 21.5)
            ctx.moveTo(15, 18); ctx.lineTo(15, 21.5)
            ctx.moveTo(2.5, 9); ctx.lineTo(6, 9)
            ctx.moveTo(2.5, 15); ctx.lineTo(6, 15)
            ctx.moveTo(18, 9); ctx.lineTo(21.5, 9)
            ctx.moveTo(18, 15); ctx.lineTo(21.5, 15)
            ctx.stroke()
            ctx.beginPath()
            ctx.roundedRect(9.5, 9.5, 5, 5, 0.8, 0.8)
            ctx.fill()
        } else if (k === "battery") {
            const pct = (glyph.state && glyph.state.percentage != null)
                ? Math.max(0, Math.min(100, glyph.state.percentage)) : 0
            ctx.lineWidth = 1.9
            ctx.beginPath()
            ctx.roundedRect(2, 6.5, 17.5, 11, 2.2, 2.2)
            ctx.moveTo(21.5, 10)
            ctx.lineTo(21.5, 14)
            ctx.stroke()
            const fillW = Math.max(1.5, 12.5 * (pct / 100.0))
            if (pct > 0) {
                ctx.beginPath()
                ctx.roundedRect(4.5, 9, fillW, 6, 1, 1)
                ctx.fill()
            }
        } else if (k === "memory") {
            const pct = (glyph.state && glyph.state.mem_pct != null)
                ? Math.max(0, Math.min(100, glyph.state.mem_pct)) : 0
            ctx.lineWidth = 1.9
            ctx.beginPath()
            ctx.roundedRect(3, 6, 18, 12, 2.2, 2.2)
            ctx.moveTo(7, 18); ctx.lineTo(7, 21)
            ctx.moveTo(12, 18); ctx.lineTo(12, 21)
            ctx.moveTo(17, 18); ctx.lineTo(17, 21)
            ctx.stroke()
            const innerW = Math.max(1.5, 13.0 * (pct / 100.0))
            if (pct > 0) {
                ctx.globalAlpha = 0.88
                ctx.beginPath()
                ctx.roundedRect(5.5, 8.8, innerW, 6.4, 1.0, 1.0)
                ctx.fill()
            }
        } else if (k === "disk_ring") {
            const pct = (glyph.state && glyph.state.disk_pct != null)
                ? Math.max(0, Math.min(100, glyph.state.disk_pct)) : 0
            const ioActive = !!(glyph.state && glyph.state.disk_io_active)
            ctx.lineWidth = 2.6
            // Background circular track
            ctx.globalAlpha = 0.24
            ctx.beginPath()
            ctx.arc(12, 12, 8.2, 0, Math.PI * 2)
            ctx.stroke()
            // Foreground capacity arc starting from 12 o'clock
            if (pct > 0) {
                ctx.globalAlpha = 1.0
                const startAng = -Math.PI / 2
                const endAng = startAng + (Math.PI * 2) * (pct / 100.0)
                ctx.beginPath()
                ctx.arc(12, 12, 8.2, startAng, endAng)
                ctx.stroke()
            }
            // Subtle center spindle dot (brighter when disk I/O is active)
            ctx.globalAlpha = ioActive ? 1.0 : 0.42
            ctx.beginPath()
            ctx.arc(12, 12, ioActive ? 2.3 : 1.7, 0, Math.PI * 2)
            ctx.fill()
        } else if (k === "media_prev") {
            ctx.beginPath()
            ctx.roundedRect(4.2, 5.2, 2.3, 13.6, 1.0, 1.0)
            ctx.fill()
            ctx.beginPath()
            ctx.moveTo(19.2, 5.6)
            ctx.lineTo(8.8, 12)
            ctx.lineTo(19.2, 18.4)
            ctx.closePath()
            ctx.fill()
        } else if (k === "media_next") {
            ctx.beginPath()
            ctx.moveTo(4.8, 5.6)
            ctx.lineTo(15.2, 12)
            ctx.lineTo(4.8, 18.4)
            ctx.closePath()
            ctx.fill()
            ctx.beginPath()
            ctx.roundedRect(17.5, 5.2, 2.3, 13.6, 1.0, 1.0)
            ctx.fill()
        } else if (k === "media_play") {
            ctx.beginPath()
            ctx.moveTo(7.2, 4.8)
            ctx.lineTo(19.4, 12)
            ctx.lineTo(7.2, 19.2)
            ctx.closePath()
            ctx.fill()
        } else if (k === "media_pause") {
            ctx.beginPath()
            ctx.roundedRect(6.0, 5.0, 4.2, 14.0, 1.2, 1.2)
            ctx.roundedRect(13.8, 5.0, 4.2, 14.0, 1.2, 1.2)
            ctx.fill()
        } else if (k === "phone_call") {
            ctx.lineWidth = 2.0
            ctx.beginPath()
            ctx.moveTo(6.6, 4.2)
            ctx.lineTo(9.8, 4.2)
            ctx.lineTo(11.1, 8.6)
            ctx.lineTo(9.1, 10.2)
            ctx.quadraticCurveTo(10.8, 13.6, 13.8, 14.9)
            ctx.lineTo(15.4, 12.9)
            ctx.lineTo(19.8, 14.2)
            ctx.lineTo(19.8, 17.4)
            ctx.quadraticCurveTo(19.8, 19.8, 17.2, 19.8)
            ctx.quadraticCurveTo(7.2, 18.8, 4.2, 6.8)
            ctx.quadraticCurveTo(4.2, 4.2, 6.6, 4.2)
            ctx.closePath()
            ctx.fill()
        } else if (k === "phone_hangup") {
            ctx.lineWidth = 2.4
            ctx.beginPath()
            ctx.moveTo(3.5, 14.2)
            ctx.quadraticCurveTo(12, 7.6, 20.5, 14.2)
            ctx.stroke()
            ctx.beginPath()
            ctx.roundedRect(3.2, 13.0, 4.6, 3.6, 1.2, 1.2)
            ctx.roundedRect(16.2, 13.0, 4.6, 3.6, 1.2, 1.2)
            ctx.fill()
        } else if (k === "phone_device") {
            const st = (glyph.state && glyph.state.status) || "disconnected"
            const isOff = (st === "disconnected")
            const isAlert = (st === "unauthorized" || st === "no_permissions" || st === "offline" || st === "error")
            ctx.lineWidth = 1.9
            ctx.globalAlpha = isOff ? 0.65 : 1.0
            ctx.beginPath()
            ctx.roundedRect(6.2, 2.8, 11.6, 18.4, 2.3, 2.3)
            ctx.stroke()
            ctx.beginPath()
            ctx.moveTo(10.2, 18.2)
            ctx.lineTo(13.8, 18.2)
            ctx.stroke()
            if (isOff) {
                ctx.globalAlpha = 0.92
                ctx.lineWidth = 2.0
                ctx.beginPath()
                ctx.moveTo(4.2, 4.2)
                ctx.lineTo(19.8, 19.8)
                ctx.stroke()
            } else if (isAlert) {
                ctx.globalAlpha = 1.0
                ctx.lineWidth = 2.1
                ctx.beginPath()
                ctx.moveTo(12, 7.2)
                ctx.lineTo(12, 11.6)
                ctx.stroke()
                ctx.beginPath()
                ctx.arc(12, 14.7, 1.15, 0, Math.PI * 2)
                ctx.fill()
            }
        }

        ctx.restore()
    }
}
