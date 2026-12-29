import QtQuick

Item {
    id: tbtn

    property string glyphKind: "media_play"
    property int glyphSize: 12
    property color restBg: "transparent"
    property color hoverBg: "#22ffffff"
    property color pressBg: "#3b82f6"
    property color glowColor: "#93c5fd"
    property color restFg: "#b8c5de"
    property color hoverFg: "#f8faff"

    property real pressProgress: 0.0
    property real rippleScale: 0.86
    property real rippleOpacity: 0.0
    readonly property bool isHov: tbtnMa.containsMouse

    signal triggered()
    signal hovered(Item target)
    signal unhovered(Item target)
    signal pressStarted()

    function triggerPulse() {
        downAnim.stop()
        upAnim.stop()
        pulseSeq.restart()
        rippleAnim.restart()
    }

    NumberAnimation {
        id: downAnim
        target: tbtn
        property: "pressProgress"
        to: 1.0
        duration: 60
        easing.type: Easing.OutQuad
    }

    NumberAnimation {
        id: upAnim
        target: tbtn
        property: "pressProgress"
        to: 0.0
        duration: 210
        easing.type: Easing.OutBack
        easing.overshoot: 1.35
    }

    SequentialAnimation {
        id: pulseSeq
        NumberAnimation {
            target: tbtn
            property: "pressProgress"
            to: 1.0
            duration: 65
            easing.type: Easing.OutQuad
        }
        PauseAnimation { duration: 40 }
        NumberAnimation {
            target: tbtn
            property: "pressProgress"
            to: 0.0
            duration: 220
            easing.type: Easing.OutBack
            easing.overshoot: 1.45
        }
    }

    ParallelAnimation {
        id: rippleAnim
        NumberAnimation {
            target: tbtn
            property: "rippleScale"
            from: 0.86
            to: 1.44
            duration: 270
            easing.type: Easing.OutCubic
        }
        NumberAnimation {
            target: tbtn
            property: "rippleOpacity"
            from: 0.52
            to: 0.0
            duration: 270
            easing.type: Easing.OutCubic
        }
    }

    // Soft expanding halo ring for crisp hotkey & click feedback
    Rectangle {
        anchors.fill: parent
        radius: 7
        color: "transparent"
        border.width: 1.5
        border.color: tbtn.glowColor
        scale: tbtn.rippleScale
        opacity: tbtn.rippleOpacity
    }

    // Tactile button body (all transforms interpolated continuously from pressProgress)
    Item {
        anchors.fill: parent
        scale: 1.0 - 0.17 * tbtn.pressProgress
        transform: Translate { y: 1.5 * tbtn.pressProgress }

        Rectangle {
            anchors.fill: parent
            radius: 6
            color: tbtn.isHov ? tbtn.hoverBg : tbtn.restBg
            Behavior on color {
                ColorAnimation { duration: 110; easing.type: Easing.OutCubic }
            }
        }

        Rectangle {
            anchors.fill: parent
            radius: 6
            color: tbtn.pressBg
            border.width: 1
            border.color: tbtn.glowColor
            opacity: tbtn.pressProgress
        }

        StatusGlyph {
            anchors.centerIn: parent
            width: tbtn.glyphSize
            height: tbtn.glyphSize
            kind: tbtn.glyphKind
            strokeColor: tbtn.pressProgress > 0.25
                ? "#ffffff"
                : (tbtn.isHov ? tbtn.hoverFg : tbtn.restFg)
        }
    }

    MouseArea {
        id: tbtnMa
        anchors.fill: parent
        hoverEnabled: true
        cursorShape: Qt.PointingHandCursor
        onEntered: tbtn.hovered(tbtn)
        onExited: tbtn.unhovered(tbtn)
        onPressed: {
            tbtn.pressStarted()
            pulseSeq.stop()
            upAnim.stop()
            downAnim.restart()
        }
        onReleased: {
            if (!pulseSeq.running) {
                downAnim.stop()
                upAnim.restart()
            }
        }
        onCanceled: {
            downAnim.stop()
            upAnim.restart()
        }
        onClicked: {
            rippleAnim.restart()
            tbtn.triggered()
        }
    }
}
