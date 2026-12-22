"""A fixed order for this repo's icons at the right end of the tray row.

stalonetray lays icons out in arrival order and compacts slots immediately
whenever an icon is destroyed (shrink-back mode). A login is a race, and apps
started later dock at the right end, so our indicators keep themselves at the
tail of the row without ever restarting the tray.

An indicator only docks into a row that has stopped moving: applications that
were still starting have their slots by then, and ours come after them. Each
indicator holds a `Tail`, which reads the row off X on a wall clock boundary,
and they dock one after another, in `ORDER`. The processes never talk to each
other. The shared clock is all the agreement they need, and an indicator that
is not running simply leaves a gap.

The same reading keeps the row in order later: when the last slots are not
`ORDER` they all destroy their icons at that same instant (letting stalonetray
compact later-docked app icons to the left), pause briefly for compaction, and
dock back in `ORDER` within the same check window. If an identical unsorted row
persists across `MAX_SORT_TRIES` attempts, the tail stops retrying until the
row changes rather than spinning or restarting the tray.
"""

import time

import xcffib
import xcffib.xproto
from gi.repository import GLib

# Our icons at the end of the row, left to right, and the slots each covers.
SLOTS = {
    "fcitx5-indicator": 1,
    "network-indicator": 1,
    "bluetooth-indicator": 1,
    "gpu-indicator": 1,
    "battery-indicator": 1,
    "clock-indicator": 2,
}
ORDER = tuple(SLOTS)

# The row is read on a wall clock boundary, so every indicator sees the same
# row and reaches the same verdict; a read is a couple of dozen X round trips
# over the local socket.
CHECK_MS = 2000

# Grace between the reads and the first icon leaving the row, so that every
# indicator judges the same row rather than one a sort has already started on.
DECIDE_MS = 100

# Pause after undock so stalonetray finishes compacting remaining app icons left
# before indicators dock back in ORDER within the same check window.
SETTLE_MS = 200

# Spacing between the icons coming back, which is what puts them in ORDER.
STEP_MS = 150

# Maximum consecutive sort attempts on the exact same unsorted row before waiting
# quietly for the row to change (prevents infinite undock/dock loops).
MAX_SORT_TRIES = 2


def ms_to_next_check():
    """Delay to the next boundary, the same instant in every indicator."""
    return CHECK_MS - int(time.time() * 1000) % CHECK_MS + 20


def expected_tail(row):
    """The last slots of a sorted row: whoever is docked, in ORDER."""
    tail = []
    for instance in ORDER:
        if row.count(instance):
            tail += [instance] * SLOTS[instance]
    return tail


def sorted_row(row):
    """Whether the row ends in ORDER."""
    tail = expected_tail(row)
    return row[len(row) - len(tail) :] == tail


class TrayRow:
    """The stalonetray icon row, read straight off X."""

    def __init__(self):
        self.conn = None
        self.atom = None

    def connection(self):
        if self.conn is None:
            self.conn = xcffib.connect()
            name = f"_NET_SYSTEM_TRAY_S{self.conn.pref_screen}".encode()
            self.atom = self.conn.core.InternAtom(False, len(name), name).reply().atom
        return self.conn

    def drop(self):
        conn, self.conn = self.conn, None
        self.atom = None
        if conn is not None:
            try:
                conn.disconnect()
            except Exception:
                pass

    def instances(self):
        """The row as instance names, left to right, or None when unreadable."""
        try:
            return self.read_instances()
        except Exception:
            # A broken X connection reconnects on the next check.
            self.drop()
            return None

    def read_instances(self):
        conn = self.connection()
        tray = conn.core.GetSelectionOwner(self.atom).reply().owner
        if not tray:
            return None
        try:
            children = conn.core.QueryTree(tray).reply().children
        except xcffib.xproto.WindowError:
            return None
        slots = []
        for window in children:
            try:
                attrs = conn.core.GetWindowAttributes(window).reply()
                if attrs.map_state == xcffib.xproto.MapState.Unmapped:
                    continue
                instance = self.instance_of(conn, window)
                if instance is None:
                    continue
                x = conn.core.GetGeometry(window).reply().x
            except xcffib.xproto.WindowError:
                # An icon window vanished mid-scan; skip it rather than
                # pretending the whole tray disappeared.
                continue
            slots.append((x, instance))
        return [instance for _x, instance in sorted(slots)]

    @staticmethod
    def instance_of(conn, window):
        """WM_CLASS instance of the icon embedded in a tray slot."""
        candidates = list(conn.core.QueryTree(window).reply().children) + [window]
        for candidate in candidates:
            try:
                value = (
                    conn.core.GetProperty(
                        False,
                        candidate,
                        xcffib.xproto.Atom.WM_CLASS,
                        xcffib.xproto.Atom.STRING,
                        0,
                        64,
                    )
                    .reply()
                    .value.to_string()
                )
            except xcffib.xproto.WindowError:
                continue
            if value:
                return value.split("\0")[0]
        return None


class Tail:
    """Holds one indicator's icons in their place at the end of the row.

    The indicator hands over the two halves of owning them: `dock` makes the
    icons, `undock` drops them. Hiding an icon and showing it again would be
    the obvious way to leave the row and come back, but this tray forgets an
    icon that does that often enough to matter, and new windows it takes.
    """

    def __init__(self, instance, dock, undock):
        self.instance = instance
        self.dock = dock
        self.undock = undock
        self.row = TrayRow()
        self.docked = False
        self.moving = False
        self.before = None
        self.tried = None
        self.tries = 0
        self.schedule()

    def schedule(self):
        GLib.timeout_add(ms_to_next_check(), self.check)

    def check(self):
        self.schedule()
        if self.moving:
            return False
        row = self.row.instances()
        before, self.before = self.before, row
        if row is None:
            # No tray. Drop the icons rather than let them dock themselves
            # into the first slot a tray that comes back offers them.
            self.tried = None
            self.tries = 0
            if self.docked:
                self.leave()
            return False
        if row != before:
            # The row is still filling up, or a sort is still in flight; a
            # row that is halfway through something says nothing about order.
            return False
        if not self.docked:
            self.arrive()
            return False
        if row.count(self.instance) != SLOTS[self.instance]:
            # The tray drops a dock request now and then. Ask again, in place.
            self.sort()
            return False
        if sorted_row(row):
            self.tried = None
            self.tries = 0
            return False
        key = tuple(row)
        if key == self.tried:
            if self.tries >= MAX_SORT_TRIES:
                return False
            self.tries += 1
        else:
            self.tried = key
            self.tries = 1
        self.sort()
        return False

    def _enter_delay_ms(self):
        """Wall-aligned dock offset shared by initial arrival and sort re-entry."""
        return DECIDE_MS + SETTLE_MS + STEP_MS * (ORDER.index(self.instance) + 1)

    def sort(self):
        """Leave the row and dock back in ORDER within the same check window.

        stalonetray compacts slots as soon as an icon is destroyed, so pausing
        SETTLE_MS after DECIDE_MS lets every indicator undock and lets the tray
        compact late apps to the left before indicators re-dock in ORDER.
        """
        self.moving = True
        GLib.timeout_add(DECIDE_MS, self._leave_for_sort)
        GLib.timeout_add(self._enter_delay_ms(), self.enter)

    def _leave_for_sort(self):
        self.undock()
        self.docked = False
        return False

    def leave(self):
        self.undock()
        self.docked = False
        self.moving = False
        return False

    def arrive(self):
        """Take our slots, after those of the indicators before us."""
        self.moving = True
        GLib.timeout_add(self._enter_delay_ms(), self.enter)

    def enter(self):
        self.dock()
        self.docked = True
        self.moving = False
        return False
