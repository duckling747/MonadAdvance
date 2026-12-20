#!/usr/bin/env python3
"""
scripts/minimize_case.py
1-minimal delta-debugger (ddmin) for any synthesized ARM or Thumb test case in scripts/fuzz_report.json.
"""
import argparse
import json
import os
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, "scripts")
from fuzz_oracle import build_gba_rom
from gen_extra_fuzz import build_thumb_gba_rom
from mgba_oracle import MgbaOracle, compare_records, run_monadadvance_oracle

def minimize_thumb(oracle: MgbaOracle, entry: dict):
    words = [int(w, 16) for w in entry["program_hex"][16:]]
    hws = []
    for w in words:
        hws.append(w & 0xFFFF)
        hws.append((w >> 16) & 0xFFFF)
    if 0xE7FE in hws:
        hws = hws[:hws.index(0xE7FE)]

    def check(seq: list[int]):
        rom = build_thumb_gba_rom(seq + [0xE7FE, 0xE7FE])
        with tempfile.NamedTemporaryFile(suffix=".gba", delete=False) as tf:
            tf.write(rom)
            p = tf.name
        try:
            return compare_records(
                run_monadadvance_oracle(p, 2, []),
                oracle.run_trace(p, 2, []),
                key_field="frame",
                check_video=False,
            )
        finally:
            os.unlink(p)

    cur = list(hws)
    changed = True
    while changed:
        changed = False
        i = 0
        while i < len(cur):
            cand = cur[:i] + cur[i + 1:]
            if check(cand):
                cur = cand
                changed = True
            else:
                i += 1
    d = check(cur)
    print("Minimal Thumb halfwords:", [f"0x{h:04x}" for h in cur])
    print("Diff:", d["diffs"] if d else "none")

def main():
    parser = argparse.ArgumentParser(description="Delta-minimize a failing fuzz case")
    parser.add_argument("index", type=int, help="1-based index in scripts/fuzz_report.json")
    args = parser.parse_args()

    report = json.loads(Path("scripts/fuzz_report.json").read_text())
    entry = report[args.index - 1]
    oracle = MgbaOracle()
    print(f"Minimizing Case #{args.index}: {entry.get('signature') or entry.get('rom_name')}")
    if str(entry.get("signature", "")).startswith("THUMB|"):
        minimize_thumb(oracle, entry)
    else:
        print("Non-Thumb case:", entry.get("diffs"))

if __name__ == "__main__":
    main()
