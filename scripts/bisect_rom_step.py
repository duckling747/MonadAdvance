#!/usr/bin/env python3
"""
scripts/bisect_rom_step.py
Steps mGBA (core.step()) and MonadAdvance (stepCPU) in instruction-count lockstep
and binary-searches for the exact retired instruction #N where a commercial ROM diverges.
"""
import argparse
import os
import subprocess
import sys
from pathlib import Path

def find_ma_bin() -> str:
    for p in Path("dist-newstyle").rglob("monadadvance"):
        if p.is_file() and os.access(p, os.X_OK) and "test" not in p.name:
            return str(p)
    raise FileNotFoundError("Could not find compiled monadadvance binary in dist-newstyle")

def run_mgba_steps(rom_path: str, target_steps: int) -> dict:
    import mgba.core, mgba.log
    mgba.log.silence()
    core = mgba.core.load_path(rom_path)
    cfg = mgba.core.Config()
    cfg["useBios"] = 0
    cfg["skipBios"] = 1
    core.load_config(cfg)
    core.reset()
    for _ in range(target_steps):
        core.step()
    cpu = core.cpu
    cpsr_val = cpu.cpsr.packed & 0xFFFFFFFF
    is_thumb = bool((cpsr_val >> 5) & 1)
    cur_pc = (cpu.gprs[15] - (2 if is_thumb else 4)) & 0xFFFFFFFF
    regs = [f"{cpu.gprs[r] & 0xFFFFFFFF:08x}" for r in range(15)] + [f"{cur_pc:08x}"]
    return {
        "pc": f"{cur_pc:08x}",
        "cpsr": f"{cpsr_val:08x}",
        "regs": regs,
    }

def run_ma_steps(bin_path: str, rom_path: str, target_steps: int) -> dict:
    res = subprocess.run(
        [bin_path, "--oracle-steps", str(target_steps), rom_path],
        text=True,
        capture_output=True,
        check=True,
    )
    for line in res.stdout.splitlines():
        if line.startswith("STEP|"):
            _, pc, fl, rstr = line.split("|")
            return {"pc": pc, "cpsr": fl, "regs": rstr.split()}
    raise RuntimeError(f"MA step failed:\n{res.stderr}")

def diff_states(ma: dict, mg: dict) -> list[str]:
    diffs = []
    if ma["pc"] != mg["pc"]:
        diffs.append(f"pc: MA={ma['pc']} vs mGBA={mg['pc']}")
    if ma["cpsr"] != mg["cpsr"]:
        diffs.append(f"cpsr: MA={ma['cpsr']} vs mGBA={mg['cpsr']}")
    for r in range(15):
        if ma["regs"][r] != mg["regs"][r]:
            diffs.append(f"R{r}: MA={ma['regs'][r]} vs mGBA={mg['regs'][r]}")
    return diffs

def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("rom", help="Path to .gba ROM")
    ap.add_argument("--max-steps", type=int, default=20000)
    args = ap.parse_args()

    bin_path = find_ma_bin()
    lo, hi = 1, args.max_steps
    if not diff_states(run_ma_steps(bin_path, args.rom, hi), run_mgba_steps(args.rom, hi)):
        print(f"MATCH across all {hi} retired instructions!")
        return

    while lo < hi:
        mid = (lo + hi) // 2
        if diff_states(run_ma_steps(bin_path, args.rom, mid), run_mgba_steps(args.rom, mid)):
            hi = mid
        else:
            lo = mid + 1

    print(f"First divergence on {Path(args.rom).name} at retired instruction #{lo}:")
    print(f"  Before (#{lo - 1}):", run_mgba_steps(args.rom, lo - 1))
    ma = run_ma_steps(bin_path, args.rom, lo)
    mg = run_mgba_steps(args.rom, lo)
    print(f"  At (#{lo}) diffs:", diff_states(ma, mg))

if __name__ == "__main__":
    main()
