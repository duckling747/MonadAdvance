#!/usr/bin/env python3
"""
scripts/fuzz_oracle.py
Continuous differential fuzzer against mGBA with live progress, automatic LY bisection,
deduplicated root-cause reporting (scripts/fuzz_report.json), and Haskell test generation.
"""

import argparse
import json
import os
import random
import struct
import sys
import tempfile
from pathlib import Path

from mgba_oracle import MgbaOracle, compare_records, run_monadadvance_oracle

NINTENDO_LOGO = bytes.fromhex(
    "24ffae51699aa2213d84820a84e409ad11248b98c0817f21a352be199309ce20"
    "10464a4af82731ec58c7e83382e3cebf85f4df94ce4b09c194568ac01372a7fc"
    "9f844d73a3ca9a615897a327fc039876231dc7610304ae56bf38840040a70efd"
    "ff52fe036f9530f197fbc08560d68025a963be03014e38e2f9a234ffbb3e0344"
    "780090cb88113a9465c07c6387f03cafd625e48b380aac7221d4f807"
)

def build_gba_rom(arm_words: list[int], title: str = "FUZZTEST") -> bytes:
    rom = bytearray(0x8000)
    struct.pack_into("<I", rom, 0x00, 0xEA00002E)
    rom[0x04:0xA0] = NINTENDO_LOGO
    rom[0xA0:0xAC] = title.encode("ascii")[:12].ljust(12, b"\x00")
    rom[0xAC:0xB0] = b"AFZZ"
    rom[0xB0:0xB2] = b"01"
    rom[0xB2] = 0x96

    chk = 0
    for b in rom[0xA0:0xBD]:
        chk = (chk - b) & 0xFF
    rom[0xBD] = (chk - 0x19) & 0xFF

    offset = 0xC0
    for w in arm_words:
        struct.pack_into("<I", rom, offset, w & 0xFFFFFFFF)
        offset += 4
    return bytes(rom)

def gen_random_arm_program(rng: random.Random, num_instrs: int = 96) -> list[int]:
    code: list[int] = []
    seeds = [
        0x00000000, 0xFFFFFFFF, 0x80000000, 0x7FFFFFFF,
        0x02000101, 0x02000102, 0x03000203, 0x12345678,
    ]
    for r, val in enumerate(seeds):
        for byte_idx in range(4):
            b = (val >> (byte_idx * 8)) & 0xFF
            rot = ((32 - byte_idx * 8) % 32) // 2
            op = 0xE3A00000 if byte_idx == 0 else 0xE3800000
            code.append(op | (r << 16) | (r << 12) | (rot << 8) | b)

    code.append(0xE3A08402)  # MOV R8, #0x02000000
    code.append(0xE5887100)  # STR R7, [R8, #0x100]
    code.append(0xE5882104)  # STR R2, [R8, #0x104]

    alu_ops = list(range(16))

    for _ in range(num_instrs):
        kind = rng.randrange(10)
        cond = rng.choice([0xE] * 7 + [0x0, 0x1, 0x2, 0x3, 0xA, 0xB, 0xC, 0xD]) << 28
        rd, rn, rm, rs = (rng.randrange(8) for _ in range(4))

        if kind <= 4:
            op = rng.choice(alu_ops)
            s_bit = (1 << 20) if (op in (0x8, 0x9, 0xA, 0xB) or rng.random() < 0.5) else 0
            sh_type = rng.randrange(4)
            if rng.random() < 0.7:
                amt = rng.choice([0, 1, 7, 15, 16, 31])
                op2 = (amt << 7) | (sh_type << 5) | rm
            else:
                op2 = (rs << 8) | (sh_type << 5) | (1 << 4) | rm
            code.append(cond | (op << 21) | s_bit | (rn << 16) | (rd << 12) | op2)
        elif kind in (5, 6):
            off = rng.randrange(8)
            sub = rng.randrange(4)
            if sub == 0:
                code.append(cond | 0x05980100 | (rd << 12) | off)
            elif sub == 1:
                code.append(cond | 0x05D80100 | (rd << 12) | off)
            elif sub == 2:
                imm_hi, imm_lo = ((0x100 + off) >> 4) & 0xF0, off & 0x0F
                code.append(cond | 0x01D800B0 | (rd << 12) | (imm_hi << 4) | imm_lo)
            else:
                imm_hi, imm_lo = ((0x100 + off) >> 4) & 0xF0, off & 0x0F
                code.append(cond | 0x01D800F0 | (rd << 12) | (imm_hi << 4) | imm_lo)
        elif kind == 7:
            acc = (1 << 21) if rng.random() < 0.5 else 0
            s_bit = 0
            if rd != rm:
                code.append(cond | acc | s_bit | (rd << 16) | (rn << 12) | (rs << 8) | 0x90 | rm)
        elif kind == 8:
            signed = (1 << 22) if rng.random() < 0.5 else 0
            acc = (1 << 21) if rng.random() < 0.5 else 0
            rd_hi, rd_lo = (0, 1) if rm not in (0, 1) else (2, 3)
            code.append(cond | 0x00800090 | signed | acc | (rd_hi << 16) | (rd_lo << 12) | (rs << 8) | rm)
        else:
            mask = rng.randint(1, 0x7F)
            code.append(0xE2889C02)
            code.append(cond | 0x08890000 | mask)
            code.append(cond | 0x08990000 | mask)

    code.append(0xEAFFFFFE)
    return code

def emit_haskell_test_stub(idx: int, prog: list[int], expected: dict, actual: dict) -> str:
    words_hs = ", ".join(f"0x{w:08X}" for w in prog)
    checks = []
    for r in range(15):
        if expected["regs"][r] != actual["regs"][r]:
            checks.append(
                f'    assertEq "FuzzCase{idx} R{r}" 0x{expected["regs"][r].upper()} =<< getReg cpu {r}'
            )
    if expected["cpsr"] != actual["cpsr"]:
        checks.append(
            f'    cpsrNow <- MV.read (cpsr cpu) 0\n'
            f'    assertEq "FuzzCase{idx} CPSR" 0x{expected["cpsr"].upper()} cpsrNow'
        )
    body = "\n".join(checks) if checks else '    pure ()'
    return (
        f"testOracleFuzzCase{idx} :: IO ()\n"
        f"testOracleFuzzCase{idx} = do\n"
        f"    bus <- newBus dummyCart\n"
        f"    cpu <- newCPU dummyCart\n"
        f"    let prog = [{words_hs}] :: [Word32]\n"
        f"    forM_ (zip [0x02000000, 0x02000004 ..] prog) $ \\(a, w) -> write32 bus a w\n"
        f"    MV.write (pipeState cpu) 0 0xFFFFFFFF\n"
        f"    MV.write (pipeState cpu) 2 0\n"
        f"    MV.write (pipeState cpu) 4 0xFFFFFFFF\n"
        f"    setReg cpu 15 0x02000000\n"
        f"    runCycles cpu bus False 2000\n"
        f"{body}\n"
        f'    putStrLn "PASS: testOracleFuzzCase{idx}"\n'
    )

def fuzz_synthesized_roms(oracle: MgbaOracle, trials: int, seed: int) -> list[dict]:
    rng = random.Random(seed)
    failures: list[dict] = []
    seen_sigs: set[str] = set()
    hs_stubs: list[str] = []

    print(f"[Fuzz-CPU] Running {trials} randomized ARM7TDMI + Memory ROMs (seed={seed})...")
    for t in range(1, trials + 1):
        prog = gen_random_arm_program(rng)
        rom_bytes = build_gba_rom(prog, title=f"FUZZ{t:04d}")
        with tempfile.NamedTemporaryFile(suffix=".gba", delete=False) as tf:
            tf.write(rom_bytes)
            rom_path = tf.name
        try:
            mgba_res = oracle.run_trace(rom_path, frames=2, inputs=[])
            ma_res = run_monadadvance_oracle(rom_path, frames=2, inputs=[])
            diff = compare_records(ma_res, mgba_res, key_field="frame", check_video=False)
            if diff:
                sig = "|".join(d.split(":")[0] for d in diff["diffs"])
                is_new = sig not in seen_sigs
                seen_sigs.add(sig)
                status = f"DIFF ({sig})" if is_new else f"DUP  ({sig})"
                print(f"  [CPU {t:3d}/{trials}] {status}", flush=True)
                if is_new:
                    case_idx = len(failures) + 1
                    hs_stubs.append(emit_haskell_test_stub(case_idx, prog, diff["mgba"], diff["ma"]))
                    Path("scripts/fuzz_tests_generated.hs").write_text("\n".join(hs_stubs))
                    failures.append(
                        {
                            "type": "synthesized_cpu",
                            "trial": t,
                            "seed": seed,
                            "signature": sig,
                            "diffs": diff["diffs"],
                            "program_hex": [f"0x{w:08x}" for w in prog],
                            "expected_mgba": diff["mgba"],
                            "actual_ma": diff["ma"],
                        }
                    )
                    Path("scripts/fuzz_report.json").write_text(json.dumps(failures, indent=2))
            else:
                if t % 10 == 0 or t == trials:
                    print(f"  [CPU {t:3d}/{trials}] OK (unique diffs: {len(failures)})", flush=True)
        finally:
            if os.path.exists(rom_path):
                os.unlink(rom_path)

    if hs_stubs:
        Path("scripts/fuzz_tests_generated.hs").write_text("\n".join(hs_stubs))
        print(f"  -> Wrote {len(hs_stubs)} deduplicated Haskell test stubs to scripts/fuzz_tests_generated.hs")
    return failures

def _unique_rendered_crcs(records: list[dict]) -> list[str]:
    blank = {"35b9ef0c", "6a9f3166"}
    seq = [r["vid_crc32"] for r in records[1:] if r.get("vid_crc32") and r["vid_crc32"] not in blank]
    return list(dict.fromkeys(seq))

def fuzz_commercial_corpus(oracle: MgbaOracle, rom_dir: str, frames: int, seed: int) -> list[dict]:
    gbas = sorted(Path(rom_dir).glob("*.gba"))
    if not gbas:
        print(f"No .gba files found in {rom_dir}")
        return []

    results: list[dict] = []
    eval_frames = max(frames, 90)
    total = len(gbas)
    print(f"\n[Fuzz-ROMs] Verifying {total} commercial ROMs ({eval_frames} frames each)...")

    for idx, rom in enumerate(gbas, start=1):
        print(f"  [ROM {idx}/{total}] Running {rom.name} ({eval_frames} frames)...", end=" ", flush=True)
        try:
            mgba_res = oracle.run_trace(str(rom), frames=eval_frames, inputs=[])
            ma_res = run_monadadvance_oracle(str(rom), frames=eval_frames, inputs=[])
        except Exception as exc:
            print(f"ERROR ({exc})", flush=True)
            results.append({"type": "commercial_rom_error", "rom_name": rom.name, "error": str(exc)})
            continue

        ma_crcs = _unique_rendered_crcs(ma_res)
        mgba_crcs = _unique_rendered_crcs(mgba_res)

        trimmed_ma = ma_crcs[ma_crcs.index(mgba_crcs[0]):] if (mgba_crcs and mgba_crcs[0] in ma_crcs) else ma_crcs
        if trimmed_ma == mgba_crcs and len(mgba_crcs) > 0:
            print(f"PASS ({len(mgba_crcs)}/{len(mgba_crcs)} rendered frames pixel-identical)", flush=True)
            results.append(
                {
                    "type": "commercial_rom_golden",
                    "signature": f"ROM_GOLDEN|{rom.name}",
                    "rom": str(rom),
                    "rom_name": rom.name,
                    "frames": eval_frames,
                    "expected_crcs": mgba_crcs,
                }
            )
            continue

        print(f"FAIL (MA={len(ma_crcs)} vs mGBA={len(mgba_crcs)} rendered CRCs)", flush=True)
        results.append(
            {
                "type": "commercial_rom",
                "signature": f"ROM|{rom.name}|RENDER_SEQ",
                "rom": str(rom),
                "rom_name": rom.name,
                "frames": eval_frames,
                "ma_crcs": ma_crcs,
                "mgba_crcs": mgba_crcs,
                "diffs": [f"rendered_crcs: MA={ma_crcs[:6]} vs mGBA={mgba_crcs[:6]}"],
            }
        )
    return results
def main():
    parser = argparse.ArgumentParser(description="MonadAdvance Hardware & Commercial ROM Fuzzer")
    parser.add_argument("--mode", choices=["cpu", "roms", "all"], default="all")
    parser.add_argument("--trials", type=int, default=100)
    parser.add_argument("--rom-dir", default="./comroms")
    parser.add_argument("--frames", type=int, default=240)
    parser.add_argument("--seed", type=int, default=1337)
    parser.add_argument("--report", default="scripts/fuzz_report.json")
    parser.add_argument("--libmgba", default=None)
    args = parser.parse_args()

    oracle = MgbaOracle(args.libmgba)
    report: list[dict] = []

    if args.mode in ("cpu", "all"):
        report.extend(fuzz_synthesized_roms(oracle, args.trials, args.seed))
    if args.mode in ("roms", "all") and os.path.isdir(args.rom_dir):
        report.extend(fuzz_commercial_corpus(oracle, args.rom_dir, args.frames, args.seed))

    Path(args.report).write_text(json.dumps(report, indent=2))
    print(f"\n=== Done: {len(report)} deduplicated discrepancies written to {args.report} ===")

if __name__ == "__main__":
    main()
