#!/usr/bin/env python3
"""
Differential fuzzer comparing MonadAdvance vs mGBA on GBA Audio hardware:
- PSG Channels 1..4 (sweep, duty, envelopes, length counters, wave 32/64-step, noise 7/15-bit)
- SOUNDCNT_X (0x04000084) live read-only status bits 0..3
- DirectSound DMA1/DMA2 FIFO A/B refills driven by Timer 0/1 overflows
"""
import json
import random
import sys
import tempfile
from pathlib import Path

sys.path.insert(0, "scripts")
from fuzz_oracle import build_gba_rom
from mgba_oracle import MgbaOracle, compare_records, run_monadadvance_oracle


def emit_mov32(code: list[int], rd: int, val: int) -> None:
    code.append(0xE3A00000 | (rd << 12) | (val & 0xFF))
    if val & 0xFF00:
        code.append(0xE3800C00 | (rd << 12) | (rd << 16) | ((val >> 8) & 0xFF))
    if val & 0xFF0000:
        code.append(0xE3800800 | (rd << 12) | (rd << 16) | ((val >> 16) & 0xFF))
    if val & 0xFF000000:
        code.append(0xE3800400 | (rd << 12) | (rd << 16) | ((val >> 24) & 0xFF))


def emit_strh_io(code: list[int], off: int, val: int) -> None:
    emit_mov32(code, 8, val & 0xFFFF)
    hi = (off >> 4) & 0xF
    lo = off & 0xF
    code.append(0xE1C480B0 | (hi << 8) | lo)  # STRH R8, [R4, #off]


def emit_str_io(code: list[int], off: int, val: int) -> None:
    emit_mov32(code, 8, val & 0xFFFFFFFF)
    code.append(0xE5848000 | (off & 0xFFF))  # STR R8, [R4, #off]


def gen_random_audio_rom(rng: random.Random, title: str) -> bytes:
    code: list[int] = [
        0xE3A04404,  # MOV R4, #0x04000000 (IO)
        0xE3A05402,  # MOV R5, #0x02000000 (EWRAM)
        0xE3A06403,  # MOV R6, #0x03000000 (IWRAM)
    ]

    # Populate EWRAM & IWRAM with non-zero PCM sample tables for DirectSound DMA
    for off in range(0, 0x100, 4):
        sample_word = rng.getrandbits(32) | 0x01010101
        emit_mov32(code, 8, sample_word)
        code.append(0xE5858000 | off)
        code.append(0xE5868000 | off)

    # Master sound enable + random SOUNDCNT_L / SOUNDCNT_H routing
    emit_strh_io(code, 0x84, 0x0080)
    sndcnt_l = rng.getrandbits(16) | 0x7777
    sndcnt_h = (rng.getrandbits(16) & 0x770F)  # Keep FIFO reset bits 11/15 clear initially
    emit_strh_io(code, 0x80, sndcnt_l)
    emit_strh_io(code, 0x82, sndcnt_h)

    # Randomize Wave RAM (both banks)
    for bank in (0x0000, 0x0040):
        emit_strh_io(code, 0x70, bank)
        for woff in range(0x90, 0xA0, 2):
            emit_strh_io(code, woff, rng.getrandbits(16))

    # Configure PSG Channels 1..4
    # Ch1: sweep + envelope + trigger
    ch1_sw = (rng.randint(0, 4) << 4) | (rng.randint(0, 1) << 3) | rng.randint(0, 4)
    ch1_env = (rng.randint(1, 15) << 12) | (rng.randint(0, 1) << 11) | (rng.randint(0, 4) << 8) | (rng.randint(0, 3) << 6) | rng.randint(0, 63)
    ch1_freq = 0x8000 | (rng.randint(0, 1) << 14) | rng.randint(400, 1800)
    emit_strh_io(code, 0x60, ch1_sw)
    emit_strh_io(code, 0x62, ch1_env)
    emit_strh_io(code, 0x64, ch1_freq)

    # Ch2: square + envelope + trigger
    ch2_env = (rng.randint(1, 15) << 12) | (rng.randint(0, 1) << 11) | (rng.randint(0, 4) << 8) | (rng.randint(0, 3) << 6) | rng.randint(0, 63)
    ch2_freq = 0x8000 | (rng.randint(0, 1) << 14) | rng.randint(400, 1900)
    emit_strh_io(code, 0x68, ch2_env)
    emit_strh_io(code, 0x6C, ch2_freq)

    # Ch3: wave 32/64-step + force 75% / standard volume + trigger
    ch3_cnt_l = 0x0080 | (rng.randint(0, 1) << 6) | (rng.randint(0, 1) << 5)
    ch3_cnt_h = (rng.randint(0, 7) << 13) | rng.randint(0, 255)
    ch3_cnt_x = 0x8000 | (rng.randint(0, 1) << 14) | rng.randint(500, 1950)
    emit_strh_io(code, 0x70, ch3_cnt_l)
    emit_strh_io(code, 0x72, ch3_cnt_h)
    emit_strh_io(code, 0x74, ch3_cnt_x)

    # Ch4: noise 7/15-bit + envelope + trigger
    ch4_cnt_l = (rng.randint(1, 15) << 12) | (rng.randint(0, 1) << 11) | (rng.randint(0, 4) << 8) | rng.randint(0, 63)
    ch4_cnt_h = 0x8000 | (rng.randint(0, 1) << 14) | (rng.randint(0, 10) << 4) | (rng.randint(0, 1) << 3) | rng.randint(0, 7)
    emit_strh_io(code, 0x78, ch4_cnt_l)
    emit_strh_io(code, 0x7C, ch4_cnt_h)

    # Configure DirectSound DMA1 (FIFO A) & DMA2 (FIFO B) + Timer 0/1
    emit_str_io(code, 0xBC, 0x02000000)  # DMA1SAD
    emit_str_io(code, 0xC0, 0x040000A0)  # DMA1DAD (FIFO_A)
    emit_strh_io(code, 0xC4, 0x0000)
    emit_strh_io(code, 0xC6, 0xB640)     # Enable + Special (FIFO) + 32-bit + Repeat + Fixed dst

    emit_str_io(code, 0xC8, 0x03000000)  # DMA2SAD
    emit_str_io(code, 0xCC, 0x040000A4)  # DMA2DAD (FIFO_B)
    emit_strh_io(code, 0xD0, 0x0000)
    emit_strh_io(code, 0xD2, 0xB640)     # Enable + Special (FIFO) + 32-bit + Repeat + Fixed dst

    # Timer 0 & Timer 1 reloads (~16kHz..32kHz sample rates)
    tm0_reload = rng.choice([0xFB00, 0xFC00, 0xFD00, 0xFE00])
    tm1_reload = rng.choice([0xFB00, 0xFC00, 0xFD00, 0xFE00])
    emit_strh_io(code, 0x100, tm0_reload)
    emit_strh_io(code, 0x102, 0x0080)     # Enable Timer 0 (16.78 MHz)
    emit_strh_io(code, 0x104, tm1_reload)
    emit_strh_io(code, 0x106, 0x0080)     # Enable Timer 1 (16.78 MHz)

    # Loop: continuously sample live SOUNDCNT_X (0x04000084) into R0 and wait for VBlank
    # so every frame boundary captures live SOUNDCNT_X status bits 0..3!
    loop_idx = len(code)
    code.append(0xE1D408B4)  # LDRH R0, [R4, #0x84] (live SOUNDCNT_X!)
    code.append(0xE1D410B6)  # LDRH R1, [R4, #0x06] (VCOUNT)
    code.append(0xE3510078)  # CMP R1, #120
    back_off = (loop_idx - (len(code) + 2)) & 0xFFFFFF
    code.append(0x1A000000 | back_off)  # BNE loop_idx
    code.append(0xEAFFFFFE)  # B . (freeze on frame 0 VBlank with R0 = SOUNDCNT_X!)

    return build_gba_rom(code, title=title)


def main():
    oracle = MgbaOracle()
    rng = random.Random(9090)
    trials = 60
    diffs_found = []
    seen = set()
    print(f"[Fuzz-Audio] Running {trials} randomized PSG + DirectSound DMA Audio ROMs (seed=9090)...", flush=True)
    for t in range(1, trials + 1):
        rom_bytes = gen_random_audio_rom(rng, title=f"AUD{t:05d}")
        with tempfile.NamedTemporaryFile(suffix=".gba", delete=False) as tf:
            tf.write(rom_bytes)
            p = tf.name
        try:
            ma_recs = run_monadadvance_oracle(p, 6, [])
            mg_recs = oracle.run_trace(p, 6, [])
            diff = compare_records(ma_recs, mg_recs, key_field="frame", check_video=False)
            if diff:
                sig = "AUDIO|" + "|".join(d.split(":")[0] for d in diff["diffs"])
                is_new = sig not in seen
                seen.add(sig)
                print(f"  [Audio {t:2d}/{trials}] {'DIFF' if is_new else 'DUP '} ({sig}) -> {diff['diffs']}")
                if is_new:
                    diffs_found.append(diff)
            elif t % 15 == 0:
                print(f"  [Audio {t:2d}/{trials}] OK (unique diffs: {len(diffs_found)})", flush=True)
        finally:
            Path(p).unlink(missing_ok=True)

    print(f"\n[Fuzz-Audio] Finished {trials} trials: {len(diffs_found)} unique discrepancies.")


if __name__ == "__main__":
    main()
