import QtQuick
import Quickshell
import Quickshell.Services.SystemTray

ShellRoot {
    id: shellRoot

    Backend {
        id: backend
    }

    WindowDock {
        id: windowDock
        backend: backend
        clock: clock
        thirdPartyItems: shellRoot.thirdPartyItems
    }

    SystemClock {
        id: clock
        precision: windowDock.clockDrawerOpen
            ? SystemClock.Seconds
            : SystemClock.Minutes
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
}
