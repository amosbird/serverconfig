#!/usr/bin/env python3
"""
Deterministic ELF offset & prologue-fingerprint resolver for Tencent WeCom Linux
(/opt/UniWecom/WeCom). Generates `wecom_offsets.generated.h` for
`wecom_cursor_fix.c` so `uniwecom-bin` upgrades can rebuild the LD_PRELOAD hook
automatically without manual reverse engineering.

Fails closed (non-zero exit) if any structural invariant or prologue constraint
no longer matches the installed binary.
"""

import argparse
import bisect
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

        for req in (".text", ".rodata", ".rela.dyn", ".eh_frame_hdr"):
            if req not in self.sections:
                raise ResolveError(f"missing required ELF section {req}")

        self.build_id = self._parse_build_id()
        self.eh_starts = self._parse_eh_frame_hdr()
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

    def _parse_eh_frame_hdr(self):
        """Parse GNU .eh_frame_hdr binary search table -> sorted list of function start VAs."""
        sec = self.sections[".eh_frame_hdr"]
        off = sec["off"]
        hdr_va = sec["va"]
        ver, eh_ptr_enc, fde_cnt_enc, table_enc = struct.unpack_from("<BBBB", self.data, off)
        if ver != 1 or table_enc != 0x3B:  # DW_EH_PE_datarel | DW_EH_PE_sdata4
            raise ResolveError(
                f"unsupported .eh_frame_hdr encoding: ver={ver} table_enc=0x{table_enc:x}"
            )
        pos = off + 4
        # Skip eh_frame_ptr (normally 4-byte pcrel sdata4 = 0x1b)
        if (eh_ptr_enc & 0x0F) == 0x0B or (eh_ptr_enc & 0x0F) == 0x03:
            pos += 4
        elif (eh_ptr_enc & 0x0F) == 0x0C or (eh_ptr_enc & 0x0F) == 0x04:
            pos += 8
        else:
            raise ResolveError(f"unsupported eh_frame_ptr encoding 0x{eh_ptr_enc:x}")
        if (fde_cnt_enc & 0x0F) not in (0x03, 0x0B):
            raise ResolveError(f"unsupported fde_count encoding 0x{fde_cnt_enc:x}")
        fde_count = struct.unpack_from("<I", self.data, pos)[0]
        pos += 4
        table_bytes = memoryview(self.data)[pos : pos + fde_count * 8]
        return [hdr_va + init_rel for init_rel, _fde_rel in struct.iter_unpack("<ii", table_bytes)]

    def _parse_relative_relas(self):
        sec = self.sections[".rela.dyn"]
        relas = {}
        rev = {}
        view = memoryview(self.data)[sec["off"] : sec["off"] + sec["size"]]
        for r_offset, r_info, r_addend in struct.iter_unpack("<QQq", view):
            if (r_info & 0xFFFFFFFF) == 8:
                relas[r_offset] = r_addend
                rev.setdefault(r_addend, []).append(r_offset)
        return relas, rev

    def va_to_off(self, va: int) -> int:
        for sec in self.sections.values():
            if sec["size"] and sec["type"] != 8:
                if sec["va"] <= va < sec["va"] + sec["size"]:
                    return sec["off"] + (va - sec["va"])
        raise ResolveError(f"VA 0x{va:x} not in any file-backed section")

    def read_va(self, va: int, size: int) -> bytes:
        off = self.va_to_off(va)
        return self.data[off : off + size]

    def in_section(self, sec_name: str, va: int) -> bool:
        sec = self.sections.get(sec_name)
        return bool(sec and sec["va"] <= va < sec["va"] + sec["size"])

    def find_func_start(self, va_inside: int) -> int:
        idx = bisect.bisect_right(self.eh_starts, va_inside) - 1
        if idx < 0:
            raise ResolveError(f"no .eh_frame_hdr FDE covering 0x{va_inside:x}")
        return self.eh_starts[idx]

    def disasm(self, start_va: int, stop_va: int):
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
            insns.append((int(m.group(1), 16), bytes.fromhex(m.group(2)), m.group(3).strip()))
        return insns

    def find_rodata_cstr(self, text: bytes) -> int:
        sec = self.sections[".rodata"]
        needle = text + b"\x00"
        pos = self.data.find(needle, sec["off"], sec["off"] + sec["size"])
        if pos < 0:
            raise ResolveError(f".rodata string not found: {text!r}")
        if len(text) <= 24:
            while pos >= 0 and pos > sec["off"] and self.data[pos - 1] != 0:
                pos = self.data.find(needle, pos + 1, sec["off"] + sec["size"])
            if pos < 0:
                raise ResolveError(f"exact .rodata string not found: {text!r}")
        return sec["va"] + (pos - sec["off"])

    def find_rip_refs(self, target_va: int, start_va: int, end_va: int, opcodes=(0x8D,)):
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

    def find_typeinfo(self, mangled_name: bytes) -> int:
        name_va = self.find_rodata_cstr(mangled_name)
        refs = self.rev_relas.get(name_va, [])
        if len(refs) != 1:
            raise ResolveError(
                f"expected 1 typeinfo ref for {mangled_name!r}, got {[hex(x) for x in refs]}"
            )
        return refs[0] - 8


def parse_rip_target(asm: str):
    m = re.search(r"#\s*([0-9a-f]+)\b", asm)
    return int(m.group(1), 16) if m else None


def parse_call_or_jmp_target(asm: str):
    m = re.match(r"^(?:call|jmp)\s+([0-9a-f]+)\b", asm)
    return int(m.group(1), 16) if m else None


def compute_clean_stolen_len(elf: ElfBinary, func_va: int, label: str) -> int:
    insns = elf.disasm(func_va, func_va + 0x30)
    stolen = 0
    for _va, raw, asm in insns:
        asm_body = asm.split("#", 1)[0].strip()
        if "(%rip)" in asm_body:
            raise ResolveError(f"unexpected RIP-relative instruction in {label} prologue: {asm}")
        stolen += len(raw)
        if stolen >= 14:
            break
    if stolen < 14 or stolen > 24:
        raise ResolveError(f"bad {label} stolen length: {stolen}")
    return stolen


def resolve_all(elf: ElfBinary) -> dict:
    text = elf.sections[".text"]
    text_start = text["va"]
    text_end = text["va"] + text["size"]

    # 1. OFF_MAIN_SWITCH_TAB_VIEW via unique MainWindowView log string
    sw_str_va = elf.find_rodata_cstr(
        b"[MainWindowView] innerSwitchTabContentView addWidget, type:"
    )
    sw_refs = elf.find_rip_refs(sw_str_va, text_start, text_end)
    if len(sw_refs) != 1:
        raise ResolveError(f"expected 1 ref to innerSwitchTabContentView log, got {sw_refs}")
    off_switch_tab = elf.find_func_start(sw_refs[0])
    switch_tab_stolen = compute_clean_stolen_len(elf, off_switch_tab, "switch_tab_view")

    # 2. OFF_FIND_UNREAD_INDEX via unique ChatConversationListUnreadNavigator log string
    fu_str_va = elf.find_rodata_cstr(b"Find not shield unread index: ")
    fu_refs = elf.find_rip_refs(fu_str_va, text_start, text_end)
    if len(fu_refs) != 1:
        raise ResolveError(f"expected 1 ref to 'Find not shield unread index: ', got {fu_refs}")
    fu_caller_insns = elf.disasm(fu_refs[0] - 0x60, fu_refs[0])
    off_find_unread = None
    for i in range(len(fu_caller_insns) - 2):
        _va, _raw, asm0 = fu_caller_insns[i]
        _va1, _raw1, asm1 = fu_caller_insns[i + 1]
        _va2, _raw2, asm2 = fu_caller_insns[i + 2]
        if (
            asm0.startswith("call")
            and "%eax," in asm1
            and asm2.split("#", 1)[0].strip() == "test   %eax,%eax"
        ):
            tgt = parse_call_or_jmp_target(asm0)
            if tgt and abs(tgt - fu_refs[0]) < 0x10000:
                off_find_unread = tgt
                break
    if off_find_unread is None:
        raise ResolveError("could not locate ChatConversationListUnreadNavigator::find_unread_index")
    find_unread_stolen = compute_clean_stolen_len(elf, off_find_unread, "find_unread_index")

    # 3. OFF_GET_MAIN_MODULE & OFF_GET_IM_MODULE via ProfileModule -> MainModule / ImModule dynamic_cast
    profile_ti = elf.find_typeinfo(b"N5wecom4core13ProfileModuleE")
    main_mod_ti = elf.find_typeinfo(b"N5wecom4main10MainModuleE")
    im_mod_ti = elf.find_typeinfo(b"N5wecom2im8ImModuleE")

    def find_module_getter(target_ti: int, label: str) -> int:
        refs = elf.find_rip_refs(target_ti, text_start, text_end)
        cands = []
        for r_va in refs:
            fn_va = elf.find_func_start(r_va)
            if r_va - fn_va > 0x40:
                continue
            insns = elf.disasm(fn_va, r_va + 0x20)
            # Getter shape: push %rax; mov (%rdi),%rax; lea key_fn(%rip),%rsi; call *0x20(%rax);
            #               test %rax,%rax; je ...; lea ProfileModule_ti(%rip),%rsi; lea target_ti(%rip),%rdx
            has_vcall = any("*0x20(%rax)" in a for _, _, a in insns)
            has_profile_ti = any(parse_rip_target(a) == profile_ti for _, _, a in insns)
            if has_vcall and has_profile_ti and fn_va not in cands:
                cands.append(fn_va)
        if len(cands) != 1:
            raise ResolveError(
                f"expected 1 {label} getter, got {[hex(c) for c in cands]}"
            )
        return cands[0]

    off_get_main_module = find_module_getter(main_mod_ti, "get_main_module")
    off_get_im_module = find_module_getter(im_mod_ti, "get_im_module")

    return {
        "build_id": elf.build_id,
        "OFF_MAIN_SWITCH_TAB_VIEW": off_switch_tab,
        "SWITCH_TAB_STOLEN_LEN": switch_tab_stolen,
        "OFF_FIND_UNREAD_INDEX": off_find_unread,
        "FIND_UNREAD_STOLEN_LEN": find_unread_stolen,
        "OFF_GET_MAIN_MODULE": off_get_main_module,
        "OFF_GET_IM_MODULE": off_get_im_module,
        "FP_SWITCH_TAB": elf.read_va(off_switch_tab, max(22, switch_tab_stolen)),
        "FP_FIND_UNREAD": elf.read_va(off_find_unread, max(24, find_unread_stolen)),
        "FP_GET_MAIN_MODULE": elf.read_va(off_get_main_module, 16),
        "FP_GET_IM_MODULE": elf.read_va(off_get_im_module, 16),
    }


def format_c_array(name: str, raw: bytes) -> str:
    hex_bytes = ", ".join(f"0x{b:02x}" for b in raw)
    return f"static const uint8_t {name}[{len(raw)}] = {{ {hex_bytes} }};"


def render_header(res: dict) -> str:
    lines = [
        "/* Auto-generated by resolve_offsets.py — do not edit by hand. */",
        f"/* Target BuildID: {res['build_id']} */",
        "",
        f"#define OFF_MAIN_SWITCH_TAB_VIEW  0x{res['OFF_MAIN_SWITCH_TAB_VIEW']:08x}UL",
        f"#define SWITCH_TAB_STOLEN_LEN     {res['SWITCH_TAB_STOLEN_LEN']}U",
        f"#define OFF_FIND_UNREAD_INDEX     0x{res['OFF_FIND_UNREAD_INDEX']:08x}UL",
        f"#define FIND_UNREAD_STOLEN_LEN    {res['FIND_UNREAD_STOLEN_LEN']}U",
        f"#define OFF_GET_MAIN_MODULE       0x{res['OFF_GET_MAIN_MODULE']:08x}UL",
        f"#define OFF_GET_IM_MODULE         0x{res['OFF_GET_IM_MODULE']:08x}UL",
        "",
        format_c_array("fp_switch_tab", res["FP_SWITCH_TAB"]),
        format_c_array("fp_find_unread", res["FP_FIND_UNREAD"]),
        format_c_array("fp_get_main_module", res["FP_GET_MAIN_MODULE"]),
        format_c_array("fp_get_im_module", res["FP_GET_IM_MODULE"]),
        "",
    ]
    return "\n".join(lines)


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description="Resolve WeCom Linux offsets for next-unread hook.")
    parser.add_argument(
        "binary",
        nargs="?",
        default="/opt/UniWecom/WeCom",
        help="Path to WeCom ELF binary (default: /opt/UniWecom/WeCom)",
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
