#!/usr/bin/env python3
"""
Deterministic ELF offset & prologue-fingerprint resolver for Tencent WeChat Linux
(/opt/wechat/wechat). Generates `wechat_offsets.generated.h` for
`wechat_next_unread.c` so `wechat-bin` upgrades can rebuild the LD_PRELOAD hook
automatically without manual reverse engineering.

Fails closed (non-zero exit) if any structural invariant or prologue constraint
no longer matches the installed binary.
"""

import argparse
import re
import struct
import subprocess
import sys
from pathlib import Path


class ResolveError(RuntimeError):
    pass


class ElfBinary:
    def __init__(self, path: Path):
        self.path = path
        self.data = path.read_bytes()
        if self.data[:4] != b"\x7fELF" or self.data[4] != 2 or self.data[5] != 1:
            raise ResolveError(f"{path} is not a 64-bit little-endian ELF binary")

        e_shoff = struct.unpack_from("<Q", self.data, 40)[0]
        e_shentsize, e_shnum, e_shstrndx = struct.unpack_from("<HHH", self.data, 58)

        raw_secs = []
        for i in range(e_shnum):
            off = e_shoff + i * e_shentsize
            sh_name, sh_type, sh_flags, sh_addr, sh_offset, sh_size = struct.unpack_from(
                "<IIQQQQ", self.data, off
            )
            raw_secs.append((sh_name, sh_type, sh_flags, sh_addr, sh_offset, sh_size))

        shstr_off = raw_secs[e_shstrndx][4]
        self.sections = {}
        for sh_name, sh_type, sh_flags, sh_addr, sh_offset, sh_size in raw_secs:
            end = self.data.find(b"\x00", shstr_off + sh_name)
            name = self.data[shstr_off + sh_name : end].decode("ascii", "replace")
            self.sections[name] = {
                "type": sh_type,
                "flags": sh_flags,
                "va": sh_addr,
                "off": sh_offset,
                "size": sh_size,
            }

        for req in (".text", ".rodata", ".rela.dyn", ".data"):
            if req not in self.sections:
                raise ResolveError(f"missing required ELF section {req}")

        self.build_id = self._parse_build_id()
        self.relas, self.rev_relas = self._parse_relative_relas()

    def _parse_build_id(self) -> str:
        sec = self.sections.get(".note.gnu.build-id")
        if not sec or sec["size"] < 16:
            return "unknown"
        off = sec["off"]
        namesz, descsz, ntype = struct.unpack_from("<III", self.data, off)
        if ntype != 3:
            return "unknown"
        desc_off = off + 12 + ((namesz + 3) & ~3)
        return self.data[desc_off : desc_off + descsz].hex()

    def _parse_relative_relas(self):
        sec = self.sections[".rela.dyn"]
        relas = {}
        rev = {}
        view = memoryview(self.data)[sec["off"] : sec["off"] + sec["size"]]
        for r_offset, r_info, r_addend in struct.iter_unpack("<QQq", view):
            if (r_info & 0xFFFFFFFF) == 8:  # R_X86_64_RELATIVE
                relas[r_offset] = r_addend
                rev.setdefault(r_addend, []).append(r_offset)
        return relas, rev

    def va_to_off(self, va: int) -> int:
        for sec in self.sections.values():
            if sec["size"] and sec["type"] != 8:  # not SHT_NOBITS
                if sec["va"] <= va < sec["va"] + sec["size"]:
                    return sec["off"] + (va - sec["va"])
        raise ResolveError(f"VA 0x{va:x} not in any file-backed section")

    def read_va(self, va: int, size: int) -> bytes:
        off = self.va_to_off(va)
        return self.data[off : off + size]

    def in_section(self, sec_name: str, va: int) -> bool:
        sec = self.sections.get(sec_name)
        return bool(sec and sec["va"] <= va < sec["va"] + sec["size"])

    def disasm(self, start_va: int, stop_va: int):
        """Return list of (va, raw_bytes, mnemonic_and_operands) using objdump."""
        out = subprocess.check_output(
            [
                "objdump",
                "-d",
                f"--start-address=0x{start_va:x}",
                f"--stop-address=0x{stop_va:x}",
                str(self.path),
            ],
            text=True,
            stderr=subprocess.DEVNULL,
        )
        insns = []
        pat = re.compile(r"^\s*([0-9a-f]+):\s+((?:[0-9a-f]{2} )+)\s*(.*)$")
        for line in out.splitlines():
            m = pat.match(line)
            if not m:
                continue
            va = int(m.group(1), 16)
            raw = bytes.fromhex(m.group(2))
            asm = m.group(3).strip()
            insns.append((va, raw, asm))
        return insns

    def find_func_start(self, va_inside: int, max_back: int = 0x400) -> int:
        """Scan backward in .text for 0xcc (int3) inter-function padding."""
        off = self.va_to_off(va_inside)
        text = self.sections[".text"]
        min_off = max(text["off"], off - max_back)
        # Look for at least one 0xcc padding byte immediately before a 16-byte aligned entry.
        cand = off & ~0xF
        while cand >= min_off:
            if cand > text["off"] and self.data[cand - 1] == 0xCC:
                return text["va"] + (cand - text["off"])
            cand -= 16
        raise ResolveError(f"could not find function start before 0x{va_inside:x}")

    def find_rip_refs(self, target_va: int, start_va: int, end_va: int, opcodes=(0x8D, 0x8B)):
        """Fast scan for RIP-relative `48/4c 8d/8b modrm disp32` in [start_va, end_va)."""
        text = self.sections[".text"]
        s_va = max(start_va, text["va"])
        e_va = min(end_va, text["va"] + text["size"])
        if s_va >= e_va:
            return []
        va_delta = text["va"] - text["off"]
        s_off = s_va - va_delta
        e_off = e_va - va_delta
        data = self.data
        hits = []
        # Fast anchor search on 2-byte prefixes (48 8d, 4c 8d, 48 8b, 4c 8b).
        for rex in (0x48, 0x4C):
            for op in opcodes:
                pat = bytes((rex, op))
                pos = s_off
                while True:
                    pos = data.find(pat, pos, e_off - 6)
                    if pos < 0:
                        break
                    if (data[pos + 2] & 0xC7) == 0x05:
                        rel = struct.unpack_from("<i", data, pos + 3)[0]
                        va = pos + va_delta
                        if va + 7 + rel == target_va:
                            hits.append(va)
                    pos += 2
        hits.sort()
        return hits

    def find_rodata_cstr(self, text: bytes) -> int:
        sec = self.sections[".rodata"]
        needle = text + b"\x00"
        pos = self.data.find(needle, sec["off"], sec["off"] + sec["size"])
        if pos < 0:
            raise ResolveError(f".rodata string not found: {text!r}")
        # Require exact string start (preceded by NUL or section start) when short.
        if len(text) <= 16:
            while pos >= 0 and pos > sec["off"] and self.data[pos - 1] != 0:
                pos = self.data.find(needle, pos + 1, sec["off"] + sec["size"])
            if pos < 0:
                raise ResolveError(f"exact .rodata string not found: {text!r}")
        return sec["va"] + (pos - sec["off"])

    def find_qt5_method_index(self, mo_va: int, method_name: bytes) -> int:
        """Read Qt5 QMetaObject metadata/stringdata tables and return exact method index."""
        sd_va = self.relas.get(mo_va + 8, 0)
        mdata_va = self.relas.get(mo_va + 16, 0)
        if not sd_va or not mdata_va:
            raise ResolveError(f"incomplete QMetaObject @ 0x{mo_va:x}")
        sd_off = self.va_to_off(sd_va)
        mdata_off = self.va_to_off(mdata_va)
        hdr = struct.unpack_from("<14I", self.data, mdata_off)
        method_cnt, method_off = hdr[4], hdr[5]
        for idx in range(method_cnt):
            name_idx = struct.unpack_from("<I", self.data, mdata_off + (method_off + idx * 5) * 4)[0]
            e_off = sd_off + name_idx * 24
            _ref, sz, _alloc, _pad, rel = struct.unpack_from("<iiIIq", self.data, e_off)
            if self.data[e_off + rel : e_off + rel + sz] == method_name:
                return idx
        raise ResolveError(f"Qt5 method {method_name!r} not found in QMetaObject @ 0x{mo_va:x}")

    def find_qt5_metaobject(self, class_name: bytes):
        """Return (mo_va, static_metacall_va) for a Qt5 Q_OBJECT class."""
        sec = self.sections[".data"]
        needle = class_name + b"\x00"
        nlen = len(class_name)
        pos = sec["off"]
        end = sec["off"] + sec["size"]
        while True:
            pos = self.data.find(needle, pos, end)
            if pos < 0:
                raise ResolveError(f"Qt5 QMetaObject string not found for {class_name!r}")
            # Search backward for Qt5 QByteArrayData header (ref=-1, size=nlen, alloc=0, offset=rel).
            for off in range(pos - 24, max(sec["off"], pos - 0x2000), -8):
                ref, sz, alloc, _pad, rel = struct.unpack_from("<iiIIq", self.data, off)
                if ref == -1 and sz == nlen and alloc == 0 and off + rel == pos:
                    sd_va = sec["va"] + (off - sec["off"])
                    for r_off in self.rev_relas.get(sd_va, []):
                        mo_va = r_off - 8
                        mc_va = self.relas.get(mo_va + 24, 0)
                        if self.in_section(".text", mc_va):
                            return mo_va, mc_va
            pos += len(needle)


def parse_rip_target(asm: str):
    m = re.search(r"#\s*([0-9a-f]+)\b", asm)
    return int(m.group(1), 16) if m else None


def parse_call_or_jmp_target(asm: str):
    m = re.match(r"^(?:call|jmp)\s+([0-9a-f]+)\b", asm)
    return int(m.group(1), 16) if m else None


def resolve_all(elf: ElfBinary) -> dict:
    text = elf.sections[".text"]
    text_start = text["va"]
    text_end = text["va"] + text["size"]

    # 1. QCoreApplication::installNativeEventFilter & theMainThread
    nf_str_va = elf.find_rodata_cstr(
        b"Native event filters are not applied when the Qt::AA_PluginApplication attribute is set"
    )
    nf_refs = elf.find_rip_refs(nf_str_va, text_start, text_end, opcodes=(0x8D,))
    if len(nf_refs) != 1:
        raise ResolveError(f"expected 1 ref to installNativeEventFilter warning, got {nf_refs}")
    off_install_filter = elf.find_func_start(nf_refs[0])
    nf_insns = elf.disasm(off_install_filter, off_install_filter + 0x50)
    off_main_thread = None
    for _va, _raw, asm in nf_insns:
        if asm.startswith("mov") and "(%rip),%rdi" in asm:
            tgt = parse_rip_target(asm)
            if tgt and elf.in_section(".bss", tgt):
                off_main_thread = tgt
                break
    if off_main_thread is None:
        raise ResolveError("could not resolve QCoreApplicationPrivate::theMainThread")

    # 2. QCoreApplication::self via QCoreApplication::exec warning
    exec_str_va = elf.find_rodata_cstr(
        b"QCoreApplication::exec: The event loop is already running"
    )
    exec_refs = elf.find_rip_refs(exec_str_va, text_start, text_end, opcodes=(0x8D,))
    if len(exec_refs) != 1:
        raise ResolveError(f"expected 1 ref to QCoreApplication::exec warning, got {exec_refs}")
    exec_insns = elf.disasm(exec_refs[0] - 0x160, exec_refs[0])
    off_qcoreapp_self = None
    for _va, _raw, asm in reversed(exec_insns):
        if asm.startswith("mov") and "(%rip),%rdi" in asm:
            tgt = parse_rip_target(asm)
            if tgt and elf.in_section(".bss", tgt):
                off_qcoreapp_self = tgt
                break
    if off_qcoreapp_self is None:
        raise ResolveError("could not resolve QCoreApplication::self")

    # 3. MainTabBar::DoubleClickAtIndex (signal 1) -> MainWindow::init_tabbar
    mtb_mo_va, mtb_mc_va = elf.find_qt5_metaobject(b"mmui::MainTabBar")
    mtb_insns = elf.disasm(mtb_mc_va, mtb_mc_va + 0x400)
    # Find signal 1 emitter: function after qt_static_metacall loading mtb_mo_va and mov $0x1, %edx
    double_click_va = None
    for i, (va, _raw, asm) in enumerate(mtb_insns):
        if parse_rip_target(asm) == mtb_mo_va and "%rsi" in asm:
            window = mtb_insns[i : i + 5]
            if any(re.search(r"mov\s+\$0x1,%edx", w[2]) for w in window):
                fn_start = elf.find_func_start(va, max_back=0x400)
                if fn_start != mtb_mc_va:
                    double_click_va = fn_start
                    break
    if double_click_va is None:
        raise ResolveError("could not locate mmui::MainTabBar::DoubleClickAtIndex signal")

    dc_refs = elf.find_rip_refs(double_click_va, text_start, text_end, opcodes=(0x8D,))
    if len(dc_refs) != 1:
        raise ResolveError(f"expected 1 ref to MainTabBar::DoubleClickAtIndex, got {dc_refs}")
    off_init_tabbar = elf.find_func_start(dc_refs[0], max_back=0x200)

    # Verify init_tabbar stolen prologue (>= 14 bytes, clean instruction boundary, no RIP-relative).
    init_insns = elf.disasm(off_init_tabbar, off_init_tabbar + 0x30)
    init_stolen = 0
    for _va, raw, asm in init_insns:
        if "(%rip)" in asm:
            raise ResolveError(
                f"unexpected RIP-relative instruction in init_tabbar prologue: {asm}"
            )
        init_stolen += len(raw)
        if init_stolen >= 14:
            break
    if init_stolen < 14 or init_stolen > 24:
        raise ResolveError(f"bad init_tabbar stolen length: {init_stolen}")

    # 4. MainWindow::~MainWindow & vtable base via MainWindow QMetaObject -> metaObject() -> vtable
    mw_mo_va, mw_mc_va = elf.find_qt5_metaobject(b"mmui::MainWindow")
    mw_meta_fn_va = None
    for va, _raw, asm in elf.disasm(mw_mc_va, mw_mc_va + 0x100):
        if parse_rip_target(asm) == mw_mo_va and "%rax" in asm:
            mw_meta_fn_va = elf.find_func_start(va, max_back=0x40)
            break
    if mw_meta_fn_va is None:
        raise ResolveError("could not locate mmui::MainWindow::metaObject()")
    mw_vtables = elf.rev_relas.get(mw_meta_fn_va, [])
    if len(mw_vtables) != 1:
        raise ResolveError(f"expected 1 MainWindow vtable, got {mw_vtables}")
    mw_vtable_va = mw_vtables[0]
    off_mw_dtor = elf.relas.get(mw_vtable_va + 0x18, 0)
    if not elf.in_section(".text", off_mw_dtor):
        raise ResolveError(f"invalid MainWindow::~MainWindow VA 0x{off_mw_dtor:x}")

    # Analyze ~MainWindow prologue: support either clean >=14B prologue OR <=13B clean + 1 `lea disp(%rip), %rax`
    dtor_insns = elf.disasm(off_mw_dtor, off_mw_dtor + 0x40)
    dtor_stolen = 0
    dtor_lea_offset = -1
    dtor_vtable_base = 0
    for _va, raw, asm in dtor_insns:
        asm_body = asm.split("#", 1)[0].strip()
        if "(%rip)" in asm_body:
            if dtor_lea_offset != -1 or not (asm_body.startswith("lea") and asm_body.endswith(",%rax")):
                raise ResolveError(f"unsupported RIP-relative instruction in ~MainWindow: {asm}")
            tgt = parse_rip_target(asm)
            if tgt is None:
                raise ResolveError(f"could not parse LEA target in ~MainWindow: {asm}")
            dtor_lea_offset = dtor_stolen
            dtor_vtable_base = tgt
        dtor_stolen += len(raw)
        if dtor_stolen >= 14:
            break
    if dtor_stolen < 14 or dtor_stolen > 28:
        raise ResolveError(f"bad ~MainWindow stolen length: {dtor_stolen}")
    if dtor_lea_offset >= 0 and dtor_lea_offset + 7 != dtor_stolen:
        raise ResolveError(
            f"expected ~MainWindow LEA to end stolen block: off={dtor_lea_offset}, len={dtor_stolen}"
        )

    # 5. DoubleClickAtIndex slot -> ChatPage::onChatTabDoubleClick -> shared_weak_release
    init_tail = elf.disasm(dc_refs[0], dc_refs[0] + 0x60)
    slot_impl_va = None
    for _va, _raw, asm in init_tail[1:]:
        if asm.startswith("lea") and "%rcx" in asm:
            tgt = parse_rip_target(asm)
            if tgt and elf.in_section(".text", tgt):
                slot_impl_va = tgt
                break
    if slot_impl_va is None:
        raise ResolveError("could not locate MainTabBar::DoubleClickAtIndex slot impl")

    slot_insns = elf.disasm(slot_impl_va, slot_impl_va + 0x60)
    on_dc_va = None
    for _va, _raw, asm in slot_insns:
        if asm.startswith("jmp"):
            tgt = parse_call_or_jmp_target(asm)
            if tgt and abs(tgt - off_init_tabbar) < 0x40000:
                on_dc_va = tgt
                break
    if on_dc_va is None:
        raise ResolveError("could not locate MainWindow::onChatTabDoubleClick")

    on_dc_insns = elf.disasm(on_dc_va, on_dc_va + 0x100)
    chat_page_dc_va = None
    for _va, _raw, asm in reversed(on_dc_insns):
        if asm.startswith("jmp"):
            chat_page_dc_va = parse_call_or_jmp_target(asm)
            if chat_page_dc_va:
                break
    if chat_page_dc_va is None:
        raise ResolveError("could not locate ChatPage double-click handler")

    cp_dc_insns = elf.disasm(chat_page_dc_va, chat_page_dc_va + 0xE0)
    off_shared_weak_release = None
    for idx, (_va, _raw, asm) in enumerate(cp_dc_insns):
        if asm.startswith("jmp"):
            tgt = parse_call_or_jmp_target(asm)
            if tgt and not (chat_page_dc_va <= tgt < chat_page_dc_va + 0xE0):
                # Must follow the __on_zero_shared virtual call `call *0x10(%rax)`.
                prev_window = [w[2] for w in cp_dc_insns[max(0, idx - 6) : idx]]
                if any("*0x10(%rax)" in p for p in prev_window):
                    off_shared_weak_release = tgt
                    break
    if off_shared_weak_release is None:
        raise ResolveError("could not locate __shared_weak_count::__release_weak")

    # 6. Resolve shortcut command IDs from "ctrl+alt+down" (next unread) and "ctrl+1" (chat tab)
    def find_shortcut_cmd(key_str: bytes) -> int:
        s_va = elf.find_rodata_cstr(key_str)
        refs = elf.find_rip_refs(s_va, text_start, text_end, opcodes=(0x8D,))
        for r_va in refs:
            insns = elf.disasm(r_va, r_va + 0x40)
            for _va, _raw, asm in insns:
                m = re.match(r"^mov\s+\$0x([0-9a-f]+),%edx$", asm)
                if m:
                    val = int(m.group(1), 16)
                    if 0 < val < 0x100:
                        return val
        raise ResolveError(f"could not resolve shortcut command id for {key_str!r}")

    cmd_next_unread = find_shortcut_cmd(b"ctrl+alt+down")
    cmd_chat_tab = find_shortcut_cmd(b"ctrl+1")

    # 7. Locate ChatPage::SelectNextUnreadChat & ChatMasterView::SelectNextUnreadChat + GetSessions
    # ChatPage::SelectNextUnreadChat immediately follows chat_page_dc_va (within 0x200 bytes)
    # and is called by ChatPage::handleMenuAction(cmd_next_unread).
    cp_next_insns = elf.disasm(chat_page_dc_va + 0xC0, chat_page_dc_va + 0x500)
    # Find ChatPage::handleMenuAction jump table referencing cmd_next_unread, or scan the next wrapper
    off_select_unread = None
    # Verify via the jump table in ChatPage::handleMenuAction (located right after chat_page_dc_va)
    jt_va = None
    jt_base_cmd = None
    for idx, (_va, _raw, asm) in enumerate(cp_next_insns):
        m = re.match(r"^lea\s+-0x([0-9a-f]+)\(%r\w+\),%edx$", asm)
        if m:
            jt_base_cmd = int(m.group(1), 16)
        if asm.startswith("lea") and "(%rip),%rcx" in asm:
            cand_jt = parse_rip_target(asm)
            if cand_jt and elf.in_section(".rodata", cand_jt) and jt_base_cmd is not None:
                jt_va = cand_jt
                break
    if jt_va is None or cmd_next_unread < jt_base_cmd:
        raise ResolveError("could not locate ChatPage command jump table")
    jt_off = elf.va_to_off(jt_va + (cmd_next_unread - jt_base_cmd) * 4)
    case_va = jt_va + struct.unpack_from("<i", elf.data, jt_off)[0]
    case_insns = elf.disasm(case_va, case_va + 0x20)
    cp_select_unread_va = None
    for _va, _raw, asm in case_insns:
        if asm.startswith("call"):
            cp_select_unread_va = parse_call_or_jmp_target(asm)
            break
    if cp_select_unread_va is None:
        raise ResolveError("could not locate ChatPage::SelectNextUnreadChat wrapper")

    # Inside cp_select_unread_va, first call outside shared_ptr release is ChatMasterView::SelectNextUnreadChat
    for _va, _raw, asm in elf.disasm(cp_select_unread_va, cp_select_unread_va + 0xB0):
        if asm.startswith("call"):
            tgt = parse_call_or_jmp_target(asm)
            if tgt and tgt != off_shared_weak_release and abs(tgt - cp_select_unread_va) < 0x100000:
                off_select_unread = tgt
                break
    if off_select_unread is None:
        raise ResolveError("could not locate ChatMasterView::SelectNextUnreadChat")

    # Inside ChatMasterView::SelectNextUnreadChat, 1st call = LocateNextUnread, 2nd call = GetSessions
    su_calls = []
    for _va, _raw, asm in elf.disasm(off_select_unread, off_select_unread + 0x40):
        if asm.startswith("call"):
            tgt = parse_call_or_jmp_target(asm)
            if tgt:
                su_calls.append(tgt)
    if len(su_calls) < 2:
        raise ResolveError(
            "could not locate LocateNextUnread/GetSessions inside SelectNextUnreadChat"
        )
    off_locate_unread = su_calls[0]
    off_get_sessions = su_calls[1]

    # 8. Locate MainTabBar::selectItemAtIndex via MainWindow command handler for cmd_chat_tab (ctrl+1)
    # Match: mov $cmd_chat_tab, %esi ... cmpl $0x0,0x3a0(%rbx); je ...; mov 0x2b0(%rbx),%rdi; xor %esi,%esi; call <target>
    mw_region_insns = elf.disasm(off_init_tabbar + 0x4000, off_init_tabbar + 0xD000)
    off_select_tab_item = None
    pat_cmd = f"mov    $0x{cmd_chat_tab:x},%esi"
    for i, (_va, _raw, asm) in enumerate(mw_region_insns):
        if asm.split("#", 1)[0].strip() == pat_cmd:
            sub = mw_region_insns[i : i + 45]
            for j in range(len(sub) - 4):
                a0 = sub[j][2].split("#", 1)[0].strip()
                a2 = sub[j + 2][2].split("#", 1)[0].strip()
                a3 = sub[j + 3][2].split("#", 1)[0].strip()
                a4 = sub[j + 4][2].split("#", 1)[0].strip()
                if (
                    "0x3a0(%rbx)" in a0
                    and "0x2b0(%rbx),%rdi" in a2
                    and a3 == "xor    %esi,%esi"
                    and a4.startswith("call")
                ):
                    tgt = parse_call_or_jmp_target(a4)
                    if tgt and abs(tgt - off_init_tabbar) < 0x80000:
                        off_select_tab_item = tgt
                        break
            if off_select_tab_item:
                break
    if off_select_tab_item is None:
        raise ResolveError("could not locate MainTabBar::selectItemAtIndex")

    # 9. Locate MainWindow close-to-tray helper via MainWindow::closeEvent (vtable +0x118)
    mw_close_event_va = elf.relas.get(mw_vtable_va + 0x118, 0)
    if not elf.in_section(".text", mw_close_event_va):
        raise ResolveError(f"invalid MainWindow::closeEvent VA 0x{mw_close_event_va:x}")
    ce_insns = elf.disasm(mw_close_event_va, mw_close_event_va + 0x30)
    if not any("0x12(%rsi)" in a for _, _, a in ce_insns[:4]):
        raise ResolveError(
            f"unexpected MainWindow::closeEvent @ 0x{mw_close_event_va:x} (missing QEvent::ignore)"
        )
    off_close_to_tray = None
    for _va, _raw, asm in ce_insns:
        if asm.startswith("call"):
            tgt = parse_call_or_jmp_target(asm)
            if tgt and abs(tgt - off_init_tabbar) < 0x40000:
                off_close_to_tray = tgt
                break
    if off_close_to_tray is None:
        raise ResolveError("could not locate MainWindow close-to-tray helper")

    close_stolen = 0
    for _va, raw, asm in elf.disasm(off_close_to_tray, off_close_to_tray + 0x30):
        if "(%rip)" in asm.split("#", 1)[0]:
            raise ResolveError(f"unexpected RIP-relative instruction in close_to_tray: {asm}")
        close_stolen += len(raw)
        if close_stolen >= 14:
            break
    if close_stolen < 14 or close_stolen > 24:
        raise ResolveError(f"bad close_to_tray stolen length: {close_stolen}")

    # 10. Locate real QuitWeChat(0, 0) via MessageNotificationUIService::QuitWeChatFromSystemTray
    #     Resolve the exact method index from QMetaObject metadata, index the static_metacall
    #     jump table (never assume instruction order matches method index!), follow its
    #     QTimer::singleShot functor, and extract the target QuitWeChat(bool, bool) function.
    mn_mo_va, mn_mc_va = elf.find_qt5_metaobject(b"mmui::MessageNotificationUIService")
    quit_method_idx = elf.find_qt5_method_index(mn_mo_va, b"QuitWeChatFromSystemTray")
    mn_mc_insns = elf.disasm(mn_mc_va, mn_mc_va + 0x50)
    mn_jt_va = None
    for _va, _raw, asm in mn_mc_insns:
        if asm.startswith("lea") and "(%rip)," in asm:
            cand = parse_rip_target(asm)
            if cand and elf.in_section(".rodata", cand):
                mn_jt_va = cand
                break
    if mn_jt_va is None:
        raise ResolveError("could not locate MessageNotificationUIService::qt_static_metacall jump table")
    mn_case_va = mn_jt_va + struct.unpack_from(
        "<i", elf.data, elf.va_to_off(mn_jt_va + quit_method_idx * 4)
    )[0]
    quit_slot_va = None
    for _va, _raw, asm in elf.disasm(mn_case_va, mn_case_va + 0x20):
        if asm.startswith("jmp") or asm.startswith("call"):
            quit_slot_va = parse_call_or_jmp_target(asm)
            if quit_slot_va:
                break
    if quit_slot_va is None:
        raise ResolveError("could not resolve QuitWeChatFromSystemTray slot address")

    # QuitWeChatFromSystemTray schedules a QTimer::singleShot functor via `lea functor(%rip), %rcx`.
    functor_va = None
    for _va, _raw, asm in elf.disasm(quit_slot_va, quit_slot_va + 0x40):
        if asm.startswith("lea") and "(%rip)," in asm:
            cand = parse_rip_target(asm)
            if cand and elf.in_section(".text", cand):
                functor_va = cand
                break
    if functor_va is None:
        raise ResolveError("could not locate QuitWeChatFromSystemTray QTimer functor")

    # Inside the functor (op == 1 branch), find `xor %edi,%edi; xor %esi,%esi; jmp QuitWeChat`.
    off_app_quit = None
    f_insns = elf.disasm(functor_va, functor_va + 0x30)
    for i in range(len(f_insns) - 2):
        a0 = f_insns[i][2].split("#", 1)[0].strip()
        a1 = f_insns[i + 1][2].split("#", 1)[0].strip()
        a2 = f_insns[i + 2][2].split("#", 1)[0].strip()
        if a0 == "xor    %edi,%edi" and a1 == "xor    %esi,%esi" and a2.startswith("jmp"):
            cand = parse_call_or_jmp_target(a2)
            if cand and elf.in_section(".text", cand):
                # Sanity check: real QuitWeChat references QCoreApplication::self inside its body.
                if any(
                    parse_rip_target(qa) == off_qcoreapp_self
                    for _, _, qa in elf.disasm(cand, cand + 0x60)
                ):
                    off_app_quit = cand
                    break
    if off_app_quit is None:
        raise ResolveError("could not locate QuitWeChat(bool, bool) from QuitWeChatFromSystemTray")

    # 11. Locate MainWindow::forwardCommandToDrawer (tail-called on cmd=0x29 / Esc)
    off_drawer_cmd = None
    for i, (_va, _raw, asm) in enumerate(mw_region_insns):
        if asm.split("#", 1)[0].strip() == "mov    $0x29,%esi":
            for _sva, _sraw, sasm in mw_region_insns[i + 1 : i + 16]:
                if sasm.startswith("jmp"):
                    cand = parse_call_or_jmp_target(sasm)
                    if cand and abs(cand - off_init_tabbar) < 0x40000:
                        off_drawer_cmd = cand
                        break
            if off_drawer_cmd:
                break
    if off_drawer_cmd is None:
        raise ResolveError("could not locate MainWindow::forwardCommandToDrawer for cmd=0x29")

    drawer_cmd_stolen = 0
    for _va, raw, asm in elf.disasm(off_drawer_cmd, off_drawer_cmd + 0x30):
        if "(%rip)" in asm.split("#", 1)[0]:
            raise ResolveError(f"unexpected RIP-relative instruction in drawer_cmd: {asm}")
        drawer_cmd_stolen += len(raw)
        if drawer_cmd_stolen >= 14:
            break
    if drawer_cmd_stolen < 14 or drawer_cmd_stolen > 24:
        raise ResolveError(f"bad drawer_cmd stolen length: {drawer_cmd_stolen}")

    # 12. Locate MainWindow::singleColumnNavigate via DetailView::OnContextRefresh signal slot
    dv_mo_va, dv_mc_va = elf.find_qt5_metaobject(b"mmui::DetailView")
    dv_sig0_va = None
    for va, _raw, asm in elf.disasm(dv_mc_va, dv_mc_va + 0x200):
        if parse_rip_target(asm) == dv_mo_va and "%rsi" in asm:
            fn_start = elf.find_func_start(va, max_back=0x200)
            if fn_start != dv_mc_va:
                dv_sig0_va = fn_start
                break
    if dv_sig0_va is None:
        raise ResolveError("could not locate mmui::DetailView::OnContextRefresh signal")
    dv_refs = elf.find_rip_refs(dv_sig0_va, off_init_tabbar, off_init_tabbar + 0x10000, opcodes=(0x8D,))
    off_single_col_nav = None
    for r_va in dv_refs:
        for _sva, _sraw, sasm in elf.disasm(r_va, r_va + 0x40):
            if sasm.startswith("lea") and "%rcx" in sasm:
                slot_va = parse_rip_target(sasm)
                if slot_va and elf.in_section(".text", slot_va):
                    for _lva, _lraw, lasm in elf.disasm(slot_va, slot_va + 0xA0):
                        if lasm.startswith("jmp"):
                            tgt = parse_call_or_jmp_target(lasm)
                            if (
                                tgt
                                and not (slot_va <= tgt < slot_va + 0x200)
                                and abs(tgt - off_init_tabbar) < 0x20000
                            ):
                                off_single_col_nav = tgt
                                break
                if off_single_col_nav:
                    break
        if off_single_col_nav:
            break
    if off_single_col_nav is None:
        raise ResolveError("could not locate MainWindow::singleColumnNavigate")

    # 13. Locate ChatMasterView::selectSessionAtIndex inside SelectNextUnreadChat
    off_select_session = None
    su_body = elf.disasm(off_select_unread, off_select_unread + 0x2C0)
    for i, (_va, _raw, asm) in enumerate(su_body):
        if "0x78(%rax)" in asm and asm.startswith("cmpl"):
            for _sva, _sraw, sasm in su_body[i + 1 : i + 12]:
                if sasm.startswith("call"):
                    tgt = parse_call_or_jmp_target(sasm)
                    if tgt and abs(tgt - off_select_unread) < 0x20000:
                        off_select_session = tgt
                        break
            if off_select_session:
                break
    if off_select_session is None:
        raise ResolveError("could not locate ChatMasterView::selectSessionAtIndex")

    # 14. Locate ChatMasterView::switchListKey inside selectSessionAtIndex (called 4x for sublists)
    off_switch_list_key = None
    call_counts = {}
    for _sva, _sraw, sasm in elf.disasm(off_select_session, off_select_session + 0x260):
        if sasm.startswith("call"):
            tgt = parse_call_or_jmp_target(sasm)
            if tgt and abs(tgt - off_select_session) < 0x20000 and tgt != off_get_sessions:
                call_counts[tgt] = call_counts.get(tgt, 0) + 1
    slk_cands = [va for va, cnt in call_counts.items() if cnt >= 3]
    if len(slk_cands) != 1:
        raise ResolveError(
            f"expected 1 ChatMasterView::switchListKey candidate, got {[hex(x) for x in slk_cands]}"
        )
    off_switch_list_key = slk_cands[0]

    # Collect byte fingerprints from the resolved addresses.
    return {
        "build_id": elf.build_id,
        "OFF_MAINWINDOW_INIT_TABBAR": off_init_tabbar,
        "INIT_TABBAR_STOLEN_LEN": init_stolen,
        "OFF_MAINWINDOW_DTOR": off_mw_dtor,
        "DTOR_STOLEN_LEN": dtor_stolen,
        "DTOR_LEA_OFFSET": dtor_lea_offset,
        "OFF_MAINWINDOW_VTABLE_BASE": dtor_vtable_base,
        "OFF_MAINWINDOW_CLOSE_TO_TRAY": off_close_to_tray,
        "CLOSE_TO_TRAY_STOLEN_LEN": close_stolen,
        "OFF_MAINWINDOW_DRAWER_CMD": off_drawer_cmd,
        "DRAWER_CMD_STOLEN_LEN": drawer_cmd_stolen,
        "OFF_MAINWINDOW_SINGLE_COL_NAV": off_single_col_nav,
        "OFF_APP_QUIT": off_app_quit,
        "OFF_MAINTABBAR_SELECT_ITEM": off_select_tab_item,
        "OFF_CHATMASTERVIEW_LOCATE_UNREAD": off_locate_unread,
        "OFF_CHATMASTERVIEW_GET_SESSIONS": off_get_sessions,
        "OFF_CHATMASTERVIEW_SELECT_UNREAD": off_select_unread,
        "OFF_CHATMASTERVIEW_SELECT_SESSION": off_select_session,
        "OFF_CHATMASTERVIEW_SWITCH_LIST_KEY": off_switch_list_key,
        "OFF_SHARED_WEAK_RELEASE": off_shared_weak_release,
        "OFF_QCOREAPP_INSTALL_NATIVE_FILTER": off_install_filter,
        "OFF_QCOREAPP_SELF": off_qcoreapp_self,
        "OFF_QCOREAPP_MAIN_THREAD": off_main_thread,
        "FP_INIT_TABBAR": elf.read_va(off_init_tabbar, max(21, init_stolen)),
        "FP_DTOR": elf.read_va(off_mw_dtor, max(24, dtor_stolen)),
        "FP_CLOSE_TO_TRAY": elf.read_va(off_close_to_tray, max(16, close_stolen)),
        "FP_DRAWER_CMD": elf.read_va(off_drawer_cmd, max(16, drawer_cmd_stolen)),
        "FP_SINGLE_COL_NAV": elf.read_va(off_single_col_nav, 16),
        "FP_APP_QUIT": elf.read_va(off_app_quit, 16),
        "FP_INSTALL_FILTER": elf.read_va(off_install_filter, 16),
        "FP_SELECT_TAB": elf.read_va(off_select_tab_item, 12),
        "FP_LOCATE_UNREAD": elf.read_va(off_locate_unread, 16),
        "FP_GET_SESSIONS": elf.read_va(off_get_sessions, 16),
        "FP_SELECT_UNREAD": elf.read_va(off_select_unread, 16),
        "FP_SELECT_SESSION": elf.read_va(off_select_session, 16),
        "FP_SWITCH_LIST_KEY": elf.read_va(off_switch_list_key, 16),
        "FP_SHARED_RELEASE": elf.read_va(off_shared_weak_release, 16),
    }


def format_c_array(name: str, raw: bytes) -> str:
    hex_bytes = ", ".join(f"0x{b:02x}" for b in raw)
    return f"static const uint8_t {name}[{len(raw)}] = {{ {hex_bytes} }};"


def render_header(res: dict) -> str:
    lines = [
        "/* Auto-generated by resolve_offsets.py — do not edit by hand. */",
        f"/* Target BuildID: {res['build_id']} */",
        "",
        f"#define OFF_MAINWINDOW_INIT_TABBAR          0x{res['OFF_MAINWINDOW_INIT_TABBAR']:08x}UL",
        f"#define INIT_TABBAR_STOLEN_LEN              {res['INIT_TABBAR_STOLEN_LEN']}U",
        f"#define OFF_MAINWINDOW_DTOR                 0x{res['OFF_MAINWINDOW_DTOR']:08x}UL",
        f"#define DTOR_STOLEN_LEN                     {res['DTOR_STOLEN_LEN']}U",
        f"#define DTOR_LEA_OFFSET                     {res['DTOR_LEA_OFFSET']}",
        f"#define OFF_MAINWINDOW_VTABLE_BASE          0x{res['OFF_MAINWINDOW_VTABLE_BASE']:08x}UL",
        f"#define OFF_MAINWINDOW_CLOSE_TO_TRAY        0x{res['OFF_MAINWINDOW_CLOSE_TO_TRAY']:08x}UL",
        f"#define CLOSE_TO_TRAY_STOLEN_LEN            {res['CLOSE_TO_TRAY_STOLEN_LEN']}U",
        f"#define OFF_MAINWINDOW_DRAWER_CMD           0x{res['OFF_MAINWINDOW_DRAWER_CMD']:08x}UL",
        f"#define DRAWER_CMD_STOLEN_LEN               {res['DRAWER_CMD_STOLEN_LEN']}U",
        f"#define OFF_MAINWINDOW_SINGLE_COL_NAV       0x{res['OFF_MAINWINDOW_SINGLE_COL_NAV']:08x}UL",
        f"#define OFF_APP_QUIT                        0x{res['OFF_APP_QUIT']:08x}UL",
        f"#define OFF_MAINTABBAR_SELECT_ITEM          0x{res['OFF_MAINTABBAR_SELECT_ITEM']:08x}UL",
        f"#define OFF_CHATMASTERVIEW_LOCATE_UNREAD    0x{res['OFF_CHATMASTERVIEW_LOCATE_UNREAD']:08x}UL",
        f"#define OFF_CHATMASTERVIEW_GET_SESSIONS     0x{res['OFF_CHATMASTERVIEW_GET_SESSIONS']:08x}UL",
        f"#define OFF_CHATMASTERVIEW_SELECT_UNREAD    0x{res['OFF_CHATMASTERVIEW_SELECT_UNREAD']:08x}UL",
        f"#define OFF_CHATMASTERVIEW_SELECT_SESSION   0x{res['OFF_CHATMASTERVIEW_SELECT_SESSION']:08x}UL",
        f"#define OFF_CHATMASTERVIEW_SWITCH_LIST_KEY  0x{res['OFF_CHATMASTERVIEW_SWITCH_LIST_KEY']:08x}UL",
        f"#define OFF_SHARED_WEAK_RELEASE             0x{res['OFF_SHARED_WEAK_RELEASE']:08x}UL",
        f"#define OFF_QCOREAPP_INSTALL_NATIVE_FILTER  0x{res['OFF_QCOREAPP_INSTALL_NATIVE_FILTER']:08x}UL",
        f"#define OFF_QCOREAPP_SELF                   0x{res['OFF_QCOREAPP_SELF']:08x}UL",
        f"#define OFF_QCOREAPP_MAIN_THREAD            0x{res['OFF_QCOREAPP_MAIN_THREAD']:08x}UL",
        "",
        format_c_array("fp_init_tabbar", res["FP_INIT_TABBAR"]),
        format_c_array("fp_dtor", res["FP_DTOR"]),
        format_c_array("fp_close_to_tray", res["FP_CLOSE_TO_TRAY"]),
        format_c_array("fp_drawer_cmd", res["FP_DRAWER_CMD"]),
        format_c_array("fp_single_col_nav", res["FP_SINGLE_COL_NAV"]),
        format_c_array("fp_app_quit", res["FP_APP_QUIT"]),
        format_c_array("fp_install_filter", res["FP_INSTALL_FILTER"]),
        format_c_array("fp_select_tab", res["FP_SELECT_TAB"]),
        format_c_array("fp_locate_unread", res["FP_LOCATE_UNREAD"]),
        format_c_array("fp_get_sessions", res["FP_GET_SESSIONS"]),
        format_c_array("fp_select_unread", res["FP_SELECT_UNREAD"]),
        format_c_array("fp_select_session", res["FP_SELECT_SESSION"]),
        format_c_array("fp_switch_list_key", res["FP_SWITCH_LIST_KEY"]),
        format_c_array("fp_shared_release", res["FP_SHARED_RELEASE"]),
        "",
    ]
    return "\n".join(lines)


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description="Resolve WeChat Linux offsets for next-unread hook.")
    parser.add_argument(
        "binary",
        nargs="?",
        default="/opt/wechat/wechat",
        help="Path to WeChat ELF binary (default: /opt/wechat/wechat)",
    )
    parser.add_argument(
        "-o",
        "--output",
        help="Write generated C header to this path (default: print to stdout)",
    )
    args = parser.parse_args(argv)

    try:
        elf = ElfBinary(Path(args.binary))
        res = resolve_all(elf)
        header = render_header(res)
    except ResolveError as exc:
        print(f"resolve_offsets: ERROR: {exc}", file=sys.stderr)
        return 1

    if args.output:
        Path(args.output).write_text(header, encoding="utf-8")
    else:
        sys.stdout.write(header)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
