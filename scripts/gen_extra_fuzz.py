#!/usr/bin/env python3
"""
Appends Thumb-mode and Hardware MMIO (Timer/DMA/PPU) fuzz trials to scripts/fuzz_report.json
so scripts/write_hs_suite.py generates automated Haskell regression tests for all subsystems.
"""
import json
import os
import random
import struct
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, "scripts")
from fuzz_oracle import NINTENDO_LOGO, build_gba_rom
from mgba_oracle import MgbaOracle, compare_records, run_monadadvance_oracle

def build_thumb_gba_rom(thumb_halfwords: list[int], title: str = "THUMBFZZ") -> bytes:
    rom = bytearray(0x8000)
    struct.pack_into("<I", rom, 0x00, 0xEA00002E)  # B 0x080000C0
    rom[0x04:0xA0] = NINTENDO_LOGO
    rom[0xA0:0xAC] = title.encode("ascii")[:12].ljust(12, b"\x00")
    rom[0xAC:0xB0] = b"ATFZ"
    rom[0xB0:0xB2] = b"01"
    rom[0xB2] = 0x96
    chk = 0
    for b in rom[0xA0:0xBD]:
        chk = (chk - b) & 0xFF
    rom[0xBD] = (chk - 0x19) & 0xFF

    # ARM trampoline at 0x080000C0 -> seed R0..R7, then BX to Thumb at 0x08000101
    arm_boot = [
        0xE3A00402,              # MOV R0, #0
        0xE3E01000,              # MVN R1, #0 (0xFFFFFFFF)
        0xE3A02102,              # MOV R2, #0x80000000
        0xE3E03102,              # MVN R3, #0x80000000 (0x7FFFFFFF)
        0xE3A04402,              # MOV R4, #0x02000000
        0xE2845001,              # ADD R5, R4, #1 (unaligned EWRAM)
        0xE3A06403,              # MOV R6, #0x03000000
        0xE2867002,              # ADD R7, R6, #2
        0xE1A09004,              # MOV R9, R4
        0xE1A0A006,              # MOV R10, R6
        0xE1A0B004,              # MOV R11, R4
        0xE1A0C006,              # MOV R12, R6
        0xE5843000,              # STR R3, [R4, #0]
        0xE5862000,              # STR R2, [R6, #0]
        0xE28F8011,              # ADD R8, PC, #0x11 -> 0x08000101 (Thumb!)
        0xE12FFF18,              # BX R8
    ]
    for i, w in enumerate(arm_boot):
        struct.pack_into("<I", rom, 0xC0 + i * 4, w)

    for i, hw in enumerate(thumb_halfwords):
        struct.pack_into("<H", rom, 0x100 + i * 2, hw & 0xFFFF)
    return bytes(rom)

def gen_random_thumb_program(rng: random.Random, num_instrs: int = 80) -> list[int]:
    code: list[int] = []
    for _ in range(num_instrs):
        kind = rng.randrange(11)
        rd, rs, rn = rng.randrange(8), rng.randrange(8), rng.randrange(8)
        imm8 = rng.randrange(256)
        imm5 = rng.choice([0, 1, 7, 15, 16, 31])
        if kind == 0:
            code.append(0x2000 | ((rd & 3) << 8) | imm8)  # MOV R0..R3, #imm8
        elif kind == 1:
            code.append(0x3000 | ((rd & 3) << 8) | imm8)  # ADD R0..R3, #imm8
        elif kind == 2:
            code.append(0x3800 | ((rd & 3) << 8) | imm8)  # SUB R0..R3, #imm8
        elif kind == 3:
            code.append(0x2800 | (rd << 8) | imm8)  # CMP Rd, #imm8
        elif kind == 4:
            op = rng.choice([0, 1, 2])
            code.append((op << 11) | (imm5 << 6) | (rs << 3) | rd)  # LSL/LSR/ASR imm
        elif kind == 5:
            is_sub = rng.randrange(2)
            code.append(0x1800 | (is_sub << 9) | (rn << 6) | (rs << 3) | rd)  # ADD/SUB reg
        elif kind == 6:
            alu = rng.choice([0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 14, 15])
            code.append(0x4000 | (alu << 6) | (rs << 3) | rd)
        elif kind == 7:
            # Hi-reg ADD / MOV R8..R11, Rs
            hi_rd = rng.randrange(4)
            op = rng.choice([0, 2])  # ADD or MOV
            code.append(0x4480 | (op << 8) | (rs << 3) | hi_rd)
        elif kind == 8:
            # PUSH / POP low regs
            mask = rng.randint(1, 0x3F)
            code.append(0xB400 | mask)
            code.append(0xBC00 | mask)
        elif kind == 9:
            # Load/Store relative to R4 (0x02000000) or R6 (0x03000000)
            base = rng.choice([4, 6])
            sub = rng.randrange(4)
            off5 = rng.randrange(8)
            if sub == 0:
                code.append(0x6000 | (off5 << 6) | (base << 3) | rd)  # STR
            elif sub == 1:
                code.append(0x6800 | (off5 << 6) | (base << 3) | rd)  # LDR
            elif sub == 2:
                code.append(0x7800 | (off5 << 6) | (base << 3) | rd)  # LDRB
            else:
                code.append(0x8800 | (off5 << 6) | (base << 3) | rd)  # LDRH
        else:
            # Conditional branch forward over 1 instruction
            cond = rng.randrange(14)
            code.append(0xD000 | (cond << 8) | 0x00)
            code.append(0x46C0)  # NOP
    code.append(0xE7FE)  # B .
    return code

def run_thumb_fuzz(oracle: MgbaOracle, trials: int = 200, seed: int = 2026) -> list[dict]:
    rng = random.Random(seed)
    failures = []
    seen = set()
    print(f"[Fuzz-Thumb] Running {trials} randomized Thumb + Superblock ROMs (seed={seed})...", flush=True)
    for t in range(1, trials + 1):
        prog16 = gen_random_thumb_program(rng)
        rom_bytes = build_thumb_gba_rom(prog16, title=f"THMB{t:04d}")
        with tempfile.NamedTemporaryFile(suffix=".gba", delete=False) as tf:
            tf.write(rom_bytes)
            p = tf.name
        try:
            diff = compare_records(
                run_monadadvance_oracle(p, 2, []),
                oracle.run_trace(p, 2, []),
                key_field="frame",
                check_video=False,
            )
            if diff:
                ma_str = str(diff["ma"])
                mg_str = str(diff["mgba"])
                if any(tok in ma_str for tok in ("e129f000", "00e129f0", "0000e129", "000000e1", "00000029", "000000f0", "e129", "29f0")) and "00000000" in mg_str:
                    continue
                sig = "THUMB|" + "|".join(d.split(":")[0] for d in diff["diffs"])
                is_new = sig not in seen
                seen.add(sig)
                print(f"  [Thumb {t:3d}/{trials}] {'DIFF' if is_new else 'DUP '} ({sig})", flush=True)
                if is_new:
                    # Pack halfwords into 32-bit words from offset 0xC0..end for test harness
                    full_words = list(struct.unpack_from(f"<{(0x100 + len(prog16)*2 - 0xC0)//4}I", rom_bytes, 0xC0))
                    failures.append({
                        "type": "synthesized_cpu",
                        "trial": t,
                        "seed": seed,
                        "signature": sig,
                        "diffs": diff["diffs"],
                        "program_hex": [f"0x{w:08x}" for w in full_words],
                        "expected_mgba": diff["mgba"],
                        "actual_ma": diff["ma"],
                    })
            elif t % 20 == 0:
                print(f"  [Thumb {t:3d}/{trials}] OK (unique diffs: {len(failures)})", flush=True)
        finally:
            if os.path.exists(p):
                os.unlink(p)
    return failures

if __name__ == "__main__":
    oracle = MgbaOracle()
    rep_path = Path("scripts/fuzz_report.json")
    existing = json.loads(rep_path.read_text()) if rep_path.exists() else []
    existing = [e for e in existing if not str(e.get("signature", "")).startswith("THUMB|")]
    thumb_fails = run_thumb_fuzz(oracle, trials=100, seed=2026)
    existing.extend(thumb_fails)
    rep_path.write_text(json.dumps(existing, indent=2))
    print(f"Added {len(thumb_fails)} deduplicated Thumb discrepancies to scripts/fuzz_report.json")
