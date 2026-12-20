#!/usr/bin/env python3
"""
Synthesizes randomized GBA Hardware MMIO (PPU modes/windows/blending/mosaic/affine,
DMA0..DMA3, Timers) ROMs, compares register state + vid_crc32 against mGBA,
and appends deduplicated cases to scripts/fuzz_report.json.
"""
import json
import os
import random
import struct
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, "scripts")
from fuzz_oracle import build_gba_rom
from mgba_oracle import MgbaOracle, compare_records, run_monadadvance_oracle

def gen_hw_ppu_program(rng: random.Random) -> list[int]:
    """Generates ARM32 code that populates Palette/VRAM/OAM, configures PPU/DMA/Timers, and waits 1 frame."""
    code: list[int] = [
        0xE3A04301,  # MOV R4, #0x04000000 (IO)
        0xE3A05405,  # MOV R5, #0x05000000 (Palette)
        0xE3A06406,  # MOV R6, #0x06000000 (VRAM)
        0xE3A07407,  # MOV R7, #0x07000000 (OAM)
        0xE3A08402,  # MOV R8, #0x02000000 (EWRAM)
    ]

    # Populate 16 palette colors + 16 OBJ palette colors
    for idx in range(1, 16):
        col = rng.randrange(0x8000)
        lo, hi = col & 0xFF, (col >> 8) & 0xFF
        code.append(0xE3A00000 | lo)
        code.append(0xE3800C00 | hi)
        code.append(0xE1C500B0 | (((idx * 2) & 0xF0) << 4) | ((idx * 2) & 0xF))
        code.append(0xE3859C02)  # ADD R9, R5, #0x200
        code.append(0xE1C900B0 | (((idx * 2) & 0xF0) << 4) | ((idx * 2) & 0xF))

    # Fill first 1KB of VRAM with non-zero tile/bitmap patterns
    pat = rng.getrandbits(32)
    for b_i in range(4):
        b = (pat >> (b_i * 8)) & 0xFF
        rot = ((32 - b_i * 8) % 32) // 2
        op = 0xE3A00000 if b_i == 0 else 0xE3800000
        code.append(op | (rot << 8) | b)
    for off in range(0, 0x200, 4):
        code.append(0xE5860000 | off)
        code.append(0xE5880000 | off)  # Also mirror into EWRAM for DMA tests

    # Configure random PPU mode (0..5), BG enables, OBJ enable, Window enables, Blending, Mosaic
    mode = rng.choice([0, 1, 2, 3, 4, 5])
    bg_bits = rng.choice([0x04, 0x05, 0x07, 0x0F, 0x14, 0x15, 0x1F])
    win_bits = rng.choice([0x00, 0x20, 0x40, 0x60, 0x80])
    dispcnt = mode | (bg_bits << 8) | (win_bits << 8)
    code.append(0xE3A00000 | (dispcnt & 0xFF))
    code.append(0xE3800C00 | ((dispcnt >> 8) & 0xFF))
    code.append(0xE1C400B0)  # STRH R0, [R4, #0x00] (DISPCNT)

    # Initialize BG2PA = 0x0100, BG2PD = 0x0100 (1.0 identity matrix for Mode 2/3/4/5)
    code.extend([0xE3A00C01, 0xE1C402B0, 0xE1C402B6])

    # Random BG0CNT..BG3CNT, WININ/WINOUT, BLDCNT/BLDALPHA/BLDY, MOSAIC
    for reg_off in (0x08, 0x0A, 0x0C, 0x0E, 0x10, 0x12, 0x40, 0x42, 0x44, 0x46, 0x48, 0x4A, 0x4C, 0x50, 0x52, 0x54):
        val = rng.randrange(0x10000)
        code.append(0xE3A00000 | (val & 0xFF))
        code.append(0xE3800C00 | ((val >> 8) & 0xFF))
        imm_hi, imm_lo = (reg_off >> 4) & 0xF, reg_off & 0xF
        code.append(0xE1C400B0 | (imm_hi << 8) | imm_lo)

    # Configure 4 OAM sprites (including affine/semi-transparent/objwin attributes)
    for sp in range(4):
        base = sp * 8
        for w_off in (0, 2, 4):
            val = rng.randrange(0x10000)
            code.append(0xE3A00000 | (val & 0xFF))
            code.append(0xE3800C00 | ((val >> 8) & 0xFF))
            off = base + w_off
            code.append(0xE1C700B0 | (((off >> 4) & 0xF) << 8) | (off & 0xF))

    # Exercise immediate DMA3 from EWRAM (0x02000000) -> VRAM (0x06000400)
    code.append(0xE58480D4)              # STR R8, [R4, #0xD4] (DMA3SAD)
    code.append(0xE2869C04)              # ADD R9, R6, #0x400
    code.append(0xE58490D8)              # STR R9, [R4, #0xD8] (DMA3DAD)
    code.append(0xE3A00010)              # MOV R0, #16
    code.append(0xE1C40DBC)              # STRH R0, [R4, #0xDC] (DMA3CNT_L)
    code.append(0xE3A00C84)              # MOV R0, #0x8400 (Enable + 32-bit + Immediate)
    code.append(0xE1C40DBE)              # STRH R0, [R4, #0xDE] (DMA3CNT_H)

    # Pad 4 NOPs before B . so mGBA idle-loop detection never rewinds into DMA3 trigger
    code.extend([0xE1A00000, 0xE1A00000, 0xE1A00000, 0xE1A00000, 0xEAFFFFFE])
    return code

def run_hw_ppu_fuzz(oracle: MgbaOracle, trials: int = 60, seed: int = 7777) -> list[dict]:
    rng = random.Random(seed)
    failures = []
    seen = set()
    print(f"[Fuzz-HW/PPU] Running {trials} randomized PPU/DMA/MMIO ROMs (seed={seed})...", flush=True)
    for t in range(1, trials + 1):
        prog = gen_hw_ppu_program(rng)
        rom_bytes = build_gba_rom(prog, title=f"HWPPU{t:03d}")
        with tempfile.NamedTemporaryFile(suffix=".gba", delete=False) as tf:
            tf.write(rom_bytes)
            p = tf.name
        try:
            ma_t = run_monadadvance_oracle(p, 2, [])
            mg_t = oracle.run_trace(p, 2, [])
            diff = compare_records(ma_t[1:], mg_t[1:], key_field="frame", check_video=True)
            if diff:
                sig = "HWPPU|" + "|".join(d.split(":")[0] for d in diff["diffs"])
                is_new = sig not in seen
                seen.add(sig)
                print(f"  [HW/PPU {t:2d}/{trials}] {'DIFF' if is_new else 'DUP '} ({sig})", flush=True)
                if is_new:
                    failures.append({
                        "type": "synthesized_hw_ppu",
                        "trial": t,
                        "seed": seed,
                        "signature": sig,
                        "diffs": diff["diffs"],
                        "program_hex": [f"0x{w:08x}" for w in prog],
                        "expected_mgba": diff["mgba"],
                        "actual_ma": diff["ma"],
                    })
            elif t % 15 == 0:
                print(f"  [HW/PPU {t:2d}/{trials}] OK (unique diffs: {len(failures)})", flush=True)
        finally:
            if os.path.exists(p):
                os.unlink(p)
    return failures

if __name__ == "__main__":
    oracle = MgbaOracle()
    rep_path = Path("scripts/fuzz_report.json")
    existing = json.loads(rep_path.read_text()) if rep_path.exists() else []
    existing = [e for e in existing if e.get("type") != "synthesized_hw_ppu"]
    hw_fails = run_hw_ppu_fuzz(oracle, trials=60, seed=7777)
    existing.extend(hw_fails)
    rep_path.write_text(json.dumps(existing, indent=2))
    print(f"Added {len(hw_fails)} deduplicated HW/PPU discrepancies to scripts/fuzz_report.json")
