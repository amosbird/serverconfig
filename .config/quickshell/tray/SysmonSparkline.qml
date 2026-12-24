import QtQuick

Canvas {
    id: spark
    property var samples: []
    property color lineColor: "#8eb4f0"
    property real strokeWidth: 1.5
    property bool showGrid: false
    property int maxPoints: 24

    implicitWidth: 26
    implicitHeight: 14

    onSamplesChanged: requestPaint()
    onLineColorChanged: requestPaint()
    onWidthChanged: requestPaint()
    onHeightChanged: requestPaint()

    onPaint: {
        const ctx = getContext("2d")
        ctx.reset()
        ctx.clearRect(0, 0, width, height)
        if (width <= 2 || height <= 2)
            return

        const padX = showGrid ? 2 : 1
        const padTop = showGrid ? 4 : 1.5
        const padBot = showGrid ? 3 : 1.5
        const plotW = Math.max(1, width - padX * 2)
        const plotH = Math.max(1, height - padTop - padBot)

        if (showGrid) {
            ctx.strokeStyle = "rgba(255, 255, 255, 0.08)"
            ctx.lineWidth = 1
            for (let g = 1; g <= 3; g++) {
                const gy = Math.round(padTop + plotH * (g / 4.0)) + 0.5
                ctx.beginPath()
                ctx.moveTo(padX, gy)
                ctx.lineTo(width - padX, gy)
                ctx.stroke()
            }
        } else {
            // Subtle baseline for compact bar sparkline
            ctx.strokeStyle = "rgba(255, 255, 255, 0.14)"
            ctx.lineWidth = 1
            const by = height - 0.5
            ctx.beginPath()
            ctx.moveTo(padX, by)
            ctx.lineTo(width - padX, by)
            ctx.stroke()
        }

        const raw = samples || []
        const n = Math.max(2, maxPoints)
        const pts = []
        const startIdx = Math.max(0, raw.length - n)
        const slice = raw.slice(startIdx)
        const padLeft = n - slice.length
        for (let i = 0; i < padLeft; i++) pts.push(0)
        for (let i = 0; i < slice.length; i++) {
            const v = Number(slice[i])
            pts.push(isNaN(v) ? 0 : Math.max(0, Math.min(100, v)))
        }

        const stepX = plotW / (pts.length - 1)
        const coords = []
        for (let i = 0; i < pts.length; i++) {
            const x = padX + i * stepX
            const y = padTop + plotH * (1.0 - pts[i] / 100.0)
            coords.push({ x: x, y: y })
        }

        const c = spark.lineColor
        const grad = ctx.createLinearGradient(0, padTop, 0, padTop + plotH)
        grad.addColorStop(0.0, Qt.rgba(c.r, c.g, c.b, showGrid ? 0.34 : 0.38))
        grad.addColorStop(1.0, Qt.rgba(c.r, c.g, c.b, 0.02))

        ctx.beginPath()
        ctx.moveTo(coords[0].x, padTop + plotH)
        for (let i = 0; i < coords.length; i++) {
            ctx.lineTo(coords[i].x, coords[i].y)
        }
        ctx.lineTo(coords[coords.length - 1].x, padTop + plotH)
        ctx.closePath()
        ctx.fillStyle = grad
        ctx.fill()

        ctx.beginPath()
        ctx.moveTo(coords[0].x, coords[0].y)
        for (let i = 1; i < coords.length; i++) {
            ctx.lineTo(coords[i].x, coords[i].y)
        }
        ctx.strokeStyle = c
        ctx.lineWidth = spark.strokeWidth
        ctx.lineJoin = "round"
        ctx.lineCap = "round"
        ctx.stroke()

        if (showGrid && coords.length > 0) {
            const last = coords[coords.length - 1]
            ctx.beginPath()
            ctx.arc(last.x, last.y, 2.5, 0, Math.PI * 2)
            ctx.fillStyle = c
            ctx.fill()
        }
    }
}
