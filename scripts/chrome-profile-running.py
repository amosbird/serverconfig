#!/usr/bin/env -S python3 -B -S

import contextlib
import errno
import fcntl
import hashlib
import os
import socket
import stat
import sys

_PACKED_RE = None
_SINGLETON_NAMES = ("SingletonSocket", "SingletonCookie", "SingletonLock")
_DEAD_SOCKET_ERRNOS = frozenset({
    errno.ENOENT,
    errno.ECONNREFUSED,
    errno.ENOTDIR,
    errno.ELOOP,
    errno.ENOTSOCK,
})


def profile_variants(profile_arg):
    variants = {os.fsencode(profile_arg)}
    normalized = os.path.normpath(profile_arg)
    variants.add(os.fsencode(normalized))
    try:
        variants.add(os.fsencode(os.path.realpath(profile_arg)))
    except OSError:
        pass
    return frozenset(variants)


def command_matches_profile(payload, profile):
    if isinstance(profile, (bytes, bytearray)):
        targets = (bytes(profile),)
    else:
        targets = tuple(profile)
    arguments = payload.split(b"\0")
    option = b"--user-data-dir"
    exact_values = {option + b"=" + target for target in targets}
    target_set = set(targets)
    for index, argument in enumerate(arguments):
        if argument in exact_values:
            return True
        if argument == option and index + 1 < len(arguments) and arguments[index + 1] in target_set:
            return True

    fields = [argument for argument in arguments if argument]
    if len(fields) != 1 or b" " not in fields[0] or option not in fields[0]:
        return False
    global _PACKED_RE
    if _PACKED_RE is None:
        import re
        _PACKED_RE = re.compile(
            rb"(?:^|\s)--user-data-dir(?:=([^\s]+)|\s+([^\s]+))(?=\s|$)"
        )
    matches = _PACKED_RE.findall(fields[0])
    if len(matches) != 1:
        return False
    return (matches[0][0] or matches[0][1]) in target_set


def is_profile_process_running(proc_root, profile_arg):
    variants = profile_variants(profile_arg)
    entries = list(os.scandir(proc_root))
    for entry in entries:
        if not entry.name.isdigit():
            continue
        try:
            with open(os.path.join(entry.path, "cmdline"), "rb") as stream:
                payload = stream.read()
        except OSError:
            continue
        if command_matches_profile(payload, variants):
            return True
    return False


def is_singleton_socket_live(profile_dir):
    socket_link = os.path.join(profile_dir, "SingletonSocket")
    try:
        info = os.lstat(socket_link)
    except FileNotFoundError:
        return False
    except OSError:
        return True
    if not (stat.S_ISLNK(info.st_mode) or stat.S_ISSOCK(info.st_mode)):
        return False
    try:
        target = os.path.realpath(socket_link)
    except OSError:
        return True
    with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as client:
        client.settimeout(0.2)
        try:
            client.connect(target)
            return True
        except OSError as error:
            if error.errno in _DEAD_SOCKET_ERRNOS:
                return False
            return True


def _ensure_private_directory(path):
    os.makedirs(path, mode=0o700, exist_ok=True)
    info = os.lstat(path)
    if stat.S_ISLNK(info.st_mode) or not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid():
        return False
    if stat.S_IMODE(info.st_mode) != 0o700:
        os.chmod(path, 0o700)
    return True


@contextlib.contextmanager
def profile_cleanup_lock(profile_arg):
    runtime_dir = os.environ.get("XDG_RUNTIME_DIR")
    if not runtime_dir:
        yield
        return
    fd = None
    try:
        info = os.lstat(runtime_dir)
        if not stat.S_ISLNK(info.st_mode) and stat.S_ISDIR(info.st_mode) and info.st_uid == os.getuid():
            abush_dir = os.path.join(runtime_dir, "abush")
            lock_dir = os.path.join(abush_dir, "profile-locks")
            if _ensure_private_directory(abush_dir) and _ensure_private_directory(lock_dir):
                canonical = os.path.realpath(os.path.expanduser(profile_arg))
                key = hashlib.sha256(os.fsencode(canonical)).hexdigest()
                lock_path = os.path.join(lock_dir, f"{key}.lock")
                flags = os.O_CREAT | os.O_RDWR | getattr(os, "O_CLOEXEC", 0) | getattr(os, "O_NOFOLLOW", 0)
                candidate = os.open(lock_path, flags, 0o600)
                try:
                    file_info = os.fstat(candidate)
                    if stat.S_ISREG(file_info.st_mode) and file_info.st_uid == os.getuid():
                        fcntl.flock(candidate, fcntl.LOCK_EX)
                        fd = candidate
                    else:
                        os.close(candidate)
                except OSError:
                    os.close(candidate)
    except OSError:
        fd = None
    try:
        yield
    finally:
        if fd is not None:
            try:
                fcntl.flock(fd, fcntl.LOCK_UN)
            except OSError:
                pass
            os.close(fd)


def snapshot_singleton_links(profile_dir):
    snapshot = {}
    for name in _SINGLETON_NAMES:
        path = os.path.join(profile_dir, name)
        try:
            info = os.lstat(path)
        except OSError:
            continue
        if not stat.S_ISLNK(info.st_mode):
            continue
        try:
            target = os.readlink(path)
        except OSError:
            continue
        snapshot[name] = (info.st_dev, info.st_ino, target)
    return snapshot


def singleton_lock_belongs_to_local_host(lock_target):
    parts = lock_target.rsplit("-", 1)
    if len(parts) != 2:
        return False
    host, pid_text = parts
    if not host or not pid_text.isdigit() or int(pid_text) <= 0:
        return False
    local_host = os.environ.get("ABUSH_TEST_HOSTNAME") or socket.gethostname()
    return host == local_host


def clean_stale_singleton(proc_root, profile_arg):
    with profile_cleanup_lock(profile_arg):
        snapshot = snapshot_singleton_links(profile_arg)
        if is_singleton_socket_live(profile_arg):
            return 0
        if is_profile_process_running(proc_root, profile_arg):
            return 0
        if not snapshot:
            return 1
        lock_path = os.path.join(profile_arg, "SingletonLock")
        if os.path.lexists(lock_path) and "SingletonLock" not in snapshot:
            return 1
        if "SingletonLock" in snapshot and not singleton_lock_belongs_to_local_host(
            snapshot["SingletonLock"][2]
        ):
            return 1
        for name in _SINGLETON_NAMES:
            expected = snapshot.get(name)
            if expected is None:
                continue
            path = os.path.join(profile_arg, name)
            try:
                current = os.lstat(path)
                if not stat.S_ISLNK(current.st_mode):
                    continue
                if (current.st_dev, current.st_ino, os.readlink(path)) != expected:
                    continue
                os.unlink(path)
            except FileNotFoundError:
                continue
            except OSError:
                continue
        return 1


def main():
    args = sys.argv[1:]
    clean = False
    if args and args[0] == "--clean-stale-singleton":
        clean = True
        args = args[1:]
    if len(args) != 2:
        print(
            "usage: chrome-profile-running.py [--clean-stale-singleton] PROC_ROOT PROFILE",
            file=sys.stderr,
        )
        return 2
    proc_root, profile_arg = args
    try:
        if clean:
            return clean_stale_singleton(proc_root, profile_arg)
        return 0 if is_profile_process_running(proc_root, profile_arg) else 1
    except OSError as error:
        print(f"chrome profile process scan failed: {error}", file=sys.stderr)
        return 2


if __name__ == "__main__":
    raise SystemExit(main())
