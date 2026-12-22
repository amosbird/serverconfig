import QtQuick

Canvas {
    id: canvas

    // kind: "network" | "bluetooth" | "gpu" | "battery"
    property string kind: ""
    property var state: ({})

    renderStrategy: Canvas.Cooperative
    antialiasing: true

    onKindChanged: requestPaint()
    onStateChanged: requestPaint()
    onWidthChanged: requestPaint()
    onHeightChanged: requestPaint()

    function roundRect(ctx, x, y, w, h, r) {
        ctx.beginPath()
        ctx.moveTo(x + r, y)
        ctx.lineTo(x + w - r, y)
        ctx.arcTo(x + w, y, x + w, y + r, r)
        ctx.lineTo(x + w, y + h - r)
        ctx.arcTo(x + w, y + h, x + w - r, y + h, r)
        ctx.lineTo(x + r, y + h)
        ctx.arcTo(x, y + h, x, y + h - r, r)
        ctx.lineTo(x, y + r)
        ctx.arcTo(x, y, x + r, y, r)
        ctx.closePath()
    }

    onPaint: {
        const ctx = getContext("2d")
        if (!ctx || width <= 0 || height <= 0)
            return
        ctx.clearRect(0, 0, width, height)
        ctx.save()

        // Draw in a virtual 96x52 upper-glyph coordinate box, preserving Qt's HiDPI transform.
        const sx = width / 96.0
        const sy = height / 52.0
        ctx.scale(sx, sy)

        if (kind === "network") {
            drawNetwork(ctx)
        } else if (kind === "bluetooth") {
            drawBluetooth(ctx)
        } else if (kind === "gpu") {
            drawGpu(ctx)
        } else if (kind === "battery") {
            drawBattery(ctx)
        }

        ctx.restore()
    }

    function drawNetwork(ctx) {
        const s = state || {}
        const nkind = s.kind || "offline"
        if (nkind === "wired") {
            ctx.strokeStyle = "rgba(255,255,255,0.94)"
            ctx.fillStyle = "rgba(255,255,255,0.94)"
            ctx.lineWidth = 4.2
            roundRect(ctx, 27, 8, 42, 34, 6)
            ctx.stroke()
            ctx.fillRect(38, 8, 20, 9)
            for (let i = 0; i < 4; i++) {
                ctx.fillRect(33 + i * 8, 25, 4, 12)
            }
        } else {
            const bars = (s.bars === null || s.bars === undefined) ? (nkind === "offline" ? 0 : 4) : s.bars
            const cx = 48
            const cy = 43
            const radii = [12, 22, 32]
            ctx.lineCap = "round"
            ctx.lineWidth = 5.0
            for (let i = 0; i < radii.length; i++) {
                const active = nkind !== "offline" && bars >= (i + 2)
                ctx.strokeStyle = active ? "rgba(255,255,255,0.95)" : "rgba(255,255,255,0.28)"
                ctx.beginPath()
                ctx.arc(cx, cy, radii[i], -Math.PI * 0.78, -Math.PI * 0.22)
                ctx.stroke()
            }
            ctx.fillStyle = (nkind !== "offline" && bars >= 1) ? "rgba(255,255,255,0.95)" : "rgba(255,255,255,0.32)"
            ctx.beginPath()
            ctx.arc(cx, cy, 4.8, 0, Math.PI * 2)
            ctx.fill()

            if (nkind === "offline") {
                ctx.strokeStyle = "rgba(255,255,255,0.92)"
                ctx.lineWidth = 5.0
                ctx.beginPath()
                ctx.moveTo(26, 44)
                ctx.lineTo(70, 10)
                ctx.stroke()
            }
        }

        if (s.portal_url) {
            ctx.fillStyle = "rgba(255,255,255,0.96)"
            ctx.beginPath()
            ctx.arc(78, 14, 10, 0, Math.PI * 2)
            ctx.fill()
            ctx.fillStyle = "#e6731a"
            ctx.fillRect(76.2, 8.5, 3.6, 7.0)
            ctx.beginPath()
            ctx.arc(78, 19.2, 2.0, 0, Math.PI * 2)
            ctx.fill()
        }
    }

    function drawBluetooth(ctx) {
        const cx = 48
        const cy = 27
        const size = 34
        const top = cy - size / 2
        const bottom = cy + size / 2
        const right = cx + size * 0.32
        ctx.strokeStyle = "rgba(255,255,255,0.94)"
        ctx.lineWidth = size * 0.11
        ctx.lineCap = "round"
        ctx.lineJoin = "round"
        ctx.beginPath()
        ctx.moveTo(cx, top)
        ctx.lineTo(right, cy - size * 0.18)
        ctx.lineTo(cx - size * 0.28, cy + size * 0.12)
        ctx.moveTo(cx, bottom)
        ctx.lineTo(right, cy + size * 0.18)
        ctx.lineTo(cx - size * 0.28, cy - size * 0.12)
        ctx.moveTo(cx, top)
        ctx.lineTo(cx, bottom)
        ctx.stroke()
    }

    function drawGpu(ctx) {
        const s = state || {}
        const active = !!s.dgpu_active
        ctx.strokeStyle = "rgba(255,255,255,0.94)"
        ctx.fillStyle = "rgba(255,255,255,0.94)"
        ctx.lineWidth = 3.6
        roundRect(ctx, 31, 12, 34, 28, 5)
        ctx.stroke()
        // Pins on all 4 sides (3 per side)
        ctx.lineWidth = 3.0
        ctx.lineCap = "round"
        for (let i = 0; i < 3; i++) {
            const px = 39 + i * 9
            ctx.beginPath()
            ctx.moveTo(px, 6); ctx.lineTo(px, 11)
            ctx.moveTo(px, 41); ctx.lineTo(px, 46)
            ctx.stroke()
            const py = 18 + i * 8
            ctx.beginPath()
            ctx.moveTo(25, py); ctx.lineTo(30, py)
            ctx.moveTo(66, py); ctx.lineTo(71, py)
            ctx.stroke()
        }
        roundRect(ctx, 39, 19, 18, 14, 2.5)
        if (active) {
            ctx.fill()
        } else {
            ctx.lineWidth = 2.6
            ctx.stroke()
        }
    }

    function drawBattery(ctx) {
        const s = state || {}
        const pct = (s.percentage === null || s.percentage === undefined) ? 0 : Math.max(0, Math.min(100, s.percentage))
        const charging = !!s.charging

        ctx.strokeStyle = "rgba(255,255,255,0.94)"
        ctx.fillStyle = "rgba(255,255,255,0.94)"
        ctx.lineWidth = 4.0
        roundRect(ctx, 17, 13, 54, 28, 6)
        ctx.stroke()
        // Terminal nub
        roundRect(ctx, 72, 21, 6, 12, 2)
        ctx.fill()

        const fillW = Math.round(44 * (pct / 100.0))
        if (fillW > 0) {
            roundRect(ctx, 22, 18, fillW, 18, 3)
            ctx.fill()
        }

        if (charging) {
            ctx.fillStyle = s.color || "#1a78f2"
            ctx.beginPath()
            ctx.moveTo(47, 15)
            ctx.lineTo(37, 29)
            ctx.lineTo(44, 29)
            ctx.lineTo(41, 39)
            ctx.lineTo(52, 25)
            ctx.lineTo(45, 25)
            ctx.closePath()
            ctx.fill()
        }
    }
}
