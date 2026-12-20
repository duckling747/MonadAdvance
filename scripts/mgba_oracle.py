#!/usr/bin/env python3
"""
scripts/mgba_oracle.py
Deterministic libmgba oracle + automatic frame & scanline (LY) bisector for MonadAdvance.
"""

import argparse
import ctypes
import ctypes.util
import json
import os
import subprocess
import sys
import tempfile
import zlib
from pathlib import Path

GBA_VIDEO_HORIZONTAL_PIXELS = 240
GBA_VIDEO_VERTICAL_PIXELS = 160
REG_R0_BASE = 0
REG_CPSR = 16


class MgbaOracle:
    def __init__(self, lib_path: str | None = None):
        self.lib_path = lib_path
        self.lib = None
        try:
            import mgba.core  # noqa: F401
            return
        except ImportError:
            pass
        if lib_path is None:
            candidates = [
                ctypes.util.find_library("mgba"),
                "/opt/local/lib/libmgba.dylib",
                "/usr/local/lib/libmgba.dylib",
                "/Applications/mGBA.app/Contents/Frameworks/libmgba.dylib",
            ]
            lib_path = next((cand for cand in candidates if cand and os.path.exists(cand)), None)
        if not lib_path or not os.path.exists(lib_path):
            raise RuntimeError(
                "Neither Python `mgba` module (in active venv) nor `libmgba.dylib` was found."
            )
        self.lib_path = lib_path
        self.lib = ctypes.CDLL(lib_path)

    def run_trace(
        self,
        rom_path: str,
        frames: int,
        inputs: list[tuple[int, int]],
        bisect_frame: int | None = None,
    ) -> list[dict]:
        try:
            import mgba.core
            import mgba.image
            import mgba.log
            mgba.log.silence()

            return self._run_via_python_bindings(
                mgba, rom_path, frames, inputs, bisect_frame
            )
        except ImportError:
            return self._run_via_c_harness(rom_path, frames, inputs, bisect_frame)

    def _run_via_python_bindings(
        self,
        mgba,
        rom_path: str,
        frames: int,
        inputs: list[tuple[int, int]],
        bisect_frame: int | None,
    ) -> list[dict]:
        core = mgba.core.load_path(rom_path)
        if core is None:
            raise RuntimeError(f"mGBA failed to load ROM: {rom_path}")

        cfg = mgba.core.Config()
        cfg["useBios"] = 0
        cfg["skipBios"] = 1
        cfg["idleOptimization"] = "ignore"
        img = mgba.image.Image(GBA_VIDEO_HORIZONTAL_PIXELS, GBA_VIDEO_VERTICAL_PIXELS)
        core.set_video_buffer(img)
        core.load_config(cfg)
        core.reset()

        def held_mask(f: int) -> int:
            mask = 0
            for sf, m in inputs:
                if sf <= f < sf + 4:
                    mask = m
            return mask

        def snap_state(prefix: dict) -> dict:
            cpu = core.cpu
            cpsr = cpu.cpsr.packed & 0xFFFFFFFF
            is_thumb = bool((cpsr >> 5) & 1)
            raw_regs = [cpu.gprs[i] & 0xFFFFFFFF for i in range(16)]
            raw_regs[15] = (raw_regs[15] - (2 if is_thumb else 4)) & 0xFFFFFFFF
            regs = [f"{r:08x}" for r in raw_regs]
            dispcnt = core._core.busRead16(core._core, 0x04000000)
            dispstat = core._core.busRead16(core._core, 0x04000004)
            ie = core._core.busRead16(core._core, 0x04000200)
            if_reg = core._core.busRead16(core._core, 0x04000202)
            ime = core._core.busRead16(core._core, 0x04000208)
            out = dict(prefix)
            out.update(
                {
                    "pc": regs[15],
                    "cpsr": f"{cpsr:08x}",
                    "dispcnt": f"{dispcnt:08x}",
                    "dispstat": f"{dispstat:08x}",
                    "ie": f"{ie:08x}",
                    "if": f"{if_reg:08x}",
                    "ime": f"{ime:08x}",
                    "regs": regs,
                }
            )
            return out

        records = []
        if bisect_frame is not None:
            for f in range(bisect_frame):
                core._core.setKeys(core._core, held_mask(f))
                core.run_frame()
            core._core.setKeys(core._core, held_mask(bisect_frame))
            for ly in range(228):
                target_ly = core._core.busRead16(core._core, 0x04000006)
                while core._core.busRead16(core._core, 0x04000006) == target_ly:
                    core.step()
                records.append(snap_state({"ly": ly}))
        else:
            for f in range(frames):
                core._core.setKeys(core._core, held_mask(f))
                core.run_frame()
                raw_pixels = bytearray(240 * 160 * 2)
                buf = img.buffer
                for i in range(240 * 160):
                    px = buf[i]
                    r5 = (px & 0xFF) >> 3
                    g5 = ((px >> 8) & 0xFF) >> 3
                    b5 = ((px >> 16) & 0xFF) >> 3
                    bgr555 = r5 | (g5 << 5) | (b5 << 10)
                    raw_pixels[i * 2] = bgr555 & 0xFF
                    raw_pixels[i * 2 + 1] = (bgr555 >> 8) & 0xFF
                vid_crc = f"{zlib.crc32(raw_pixels) & 0xFFFFFFFF:08x}"
                records.append(snap_state({"frame": f, "vid_crc32": vid_crc}))
        return records

    def _run_via_c_harness(
        self,
        rom_path: str,
        frames: int,
        inputs: list[tuple[int, int]],
        bisect_frame: int | None,
    ) -> list[dict]:
        cache_bin = Path(tempfile.gettempdir()) / "mgba_oracle_harness"
        c_src = Path(tempfile.gettempdir()) / "mgba_oracle_harness.c"
        if not cache_bin.exists():
            c_src.write_text(
                r"""
#include <mgba/core/core.h>
#include <mgba/core/config.h>
#include <mgba/gba/interface.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static uint32_t crc32_buf(const uint8_t* data, size_t len) {
    uint32_t crc = 0xFFFFFFFFu;
    for (size_t i = 0; i < len; i++) {
        crc ^= data[i];
        for (int k = 0; k < 8; k++)
            crc = (crc & 1) ? (0xEDB88320u ^ (crc >> 1)) : (crc >> 1);
    }
    return ~crc;
}

static void print_state(struct mCore* core, const char* prefix, FILE* out) {
    uint32_t regs[16], cpsr = 0;
    for (int i = 0; i < 16; i++) core->rawRead(core, i, 0, &regs[i]);
    core->rawRead(core, 16, 0, &cpsr);
    uint16_t dcnt  = core->busRead16(core, 0x04000000);
    uint16_t dstat = core->busRead16(core, 0x04000004);
    uint16_t ie    = core->busRead16(core, 0x04000200);
    uint16_t ifr   = core->busRead16(core, 0x04000202);
    uint16_t ime   = core->busRead16(core, 0x04000208);

    fprintf(out, "%s,\"pc\":\"%08x\",\"cpsr\":\"%08x\",\"dispcnt\":\"%08x\",\"dispstat\":\"%08x\",\"ie\":\"%08x\",\"if\":\"%08x\",\"ime\":\"%08x\",\"regs\":[",
            prefix, regs[15], cpsr, dcnt, dstat, ie, ifr, ime);
    for (int i = 0; i < 16; i++)
        fprintf(out, "%s\"%08x\"", i ? "," : "", regs[i]);
    fprintf(out, "]}");
}

int main(int argc, char** argv) {
    if (argc < 5) return 1;
    const char* rom = argv[1];
    int frames = atoi(argv[2]);
    int bisect = atoi(argv[3]);
    const char* out_path = argv[4];
    const char* inp_str = (argc > 5) ? argv[5] : "";

    int inp_frames[256];
    uint16_t inp_masks[256];
    int inp_cnt = 0;
    if (inp_str[0]) {
        char* copy = strdup(inp_str);
        for (char* tok = strtok(copy, ","); tok && inp_cnt < 256; tok = strtok(NULL, ",")) {
            int f; unsigned int m;
            if (sscanf(tok, "%d:%x", &f, &m) == 2) {
                inp_frames[inp_cnt] = f;
                inp_masks[inp_cnt] = (uint16_t)m;
                inp_cnt++;
            }
        }
        free(copy);
    }

    struct mCore* core = mCoreFind(rom);
    if (!core) return 2;
    core->init(core);
    mCoreInitConfig(core, NULL);
    mCoreConfigSetDefaultIntValue(&core->config, "useBios", 0);
    mCoreConfigSetDefaultIntValue(&core->config, "skipBios", 1);
    mCoreLoadConfig(core);
    mCoreLoadFile(core, rom);

    uint32_t* vbuf = calloc(240 * 160, sizeof(uint32_t));
    uint16_t* bgr555 = calloc(240 * 160, sizeof(uint16_t));
    core->setVideoBuffer(core, vbuf, 240);
    core->reset(core);

    FILE* out = fopen(out_path, "w");
    fprintf(out, "[\n");

    #define HELD_KEYS(F, MASK) do { \
        (MASK) = 0; \
        for (int k = 0; k < inp_cnt; k++) \
            if ((F) >= inp_frames[k] && (F) < inp_frames[k] + 4) (MASK) = inp_masks[k]; \
    } while (0)

    if (bisect >= 0) {
        for (int f = 0; f < bisect; f++) {
            uint16_t m; HELD_KEYS(f, m);
            core->setKeys(core, m);
            core->runFrame(core);
        }
        uint16_t m; HELD_KEYS(bisect, m);
        core->setKeys(core, m);
        for (int ly = 0; ly < 228; ly++) {
            int32_t target = core->currentVideoLine(core);
            while (core->currentVideoLine(core) == target) core->step(core);
            char pfx[128];
            snprintf(pfx, sizeof(pfx), "  {\"ly\":%d", ly);
            print_state(core, pfx, out);
            fprintf(out, "%s\n", ly < 227 ? "," : "");
        }
    } else {
        for (int f = 0; f < frames; f++) {
            uint16_t m; HELD_KEYS(f, m);
            core->setKeys(core, m);
            core->runFrame(core);
            for (int i = 0; i < 240 * 160; i++) {
                uint32_t p = vbuf[i];
                uint16_t r = (p & 0xFF) >> 3;
                uint16_t g = ((p >> 8) & 0xFF) >> 3;
                uint16_t b = ((p >> 16) & 0xFF) >> 3;
                bgr555[i] = r | (g << 5) | (b << 10);
            }
            uint32_t vcrc = crc32_buf((uint8_t*)bgr555, 240 * 160 * 2);
            char pfx[128];
            snprintf(pfx, sizeof(pfx), "  {\"frame\":%d,\"vid_crc32\":\"%08x\"", f, vcrc);
            print_state(core, pfx, out);
            fprintf(out, "%s\n", f < frames - 1 ? "," : "");
        }
    }

    fprintf(out, "]\n");
    fclose(out);
    core->deinit(core);
    free(vbuf);
    free(bgr555);
    return 0;
}
"""
            )
            lib_dir = str(Path(self.lib_path).parent)
            inc_dir = str(Path(self.lib_path).parent.parent / "include")
            subprocess.run(
                [
                    "clang",
                    "-O2",
                    str(c_src),
                    f"-I{inc_dir}",
                    f"-L{lib_dir}",
                    f"-Wl,-rpath,{lib_dir}",
                    "-lmgba",
                    "-o",
                    str(cache_bin),
                ],
                check=True,
            )

        out_json = tempfile.NamedTemporaryFile(suffix=".json", delete=False).name
        inp_str = ",".join(f"{f}:{m:x}" for f, m in inputs)
        subprocess.run(
            [
                str(cache_bin),
                rom_path,
                str(frames),
                str(bisect_frame if bisect_frame is not None else -1),
                out_json,
                inp_str,
            ],
            check=True,
        )
        with open(out_json, "r") as fp:
            data = json.load(fp)
        os.unlink(out_json)
        return data


def run_monadadvance_oracle(
    rom_path: str,
    frames: int,
    inputs: list[tuple[int, int]],
    bisect_frame: int | None = None,
) -> list[dict]:
    out_json = tempfile.NamedTemporaryFile(suffix=".json", delete=False).name
    env = os.environ.copy()
    env["ORACLE_ROM"] = os.path.abspath(rom_path)
    env["ORACLE_FRAMES"] = str(frames)
    env["ORACLE_OUT"] = out_json
    if inputs:
        env["ORACLE_INPUTS"] = ",".join(f"{f}:{m:x}" for f, m in inputs)
    if bisect_frame is not None:
        env["ORACLE_BISECT_FRAME"] = str(bisect_frame)

    subprocess.run(
        ["cabal", "run", "monadadvance-test"],
        env=env,
        stdout=subprocess.DEVNULL,
        check=True,
    )
    with open(out_json, "r") as fp:
        data = json.load(fp)
    os.unlink(out_json)
    return data


def compare_records(
    ma_recs: list[dict],
    mgba_recs: list[dict],
    key_field: str,
    check_video: bool = True,
) -> dict | None:
    for ma, ref in zip(ma_recs, mgba_recs):
        diffs = []
        for field in (("pc", "cpsr", "dispcnt", "ie", "if", "ime") if check_video else ("pc", "cpsr", "ie", "if", "ime")):
            if ma[field] != ref[field]:
                diffs.append(f"{field}: MA={ma[field]} vs mGBA={ref[field]}")
        for idx, (r_ma, r_ref) in enumerate(zip(ma["regs"], ref["regs"])):
            if r_ma != r_ref:
                diffs.append(f"R{idx}: MA={r_ma} vs mGBA={r_ref}")
        if check_video and "vid_crc32" in ma and "vid_crc32" in ref:
            if ma["vid_crc32"] != ref["vid_crc32"]:
                diffs.append(f"vid_crc32: MA={ma['vid_crc32']} vs mGBA={ref['vid_crc32']}")
        if diffs:
            return {
                key_field: ma[key_field],
                "diffs": diffs,
                "ma": ma,
                "mgba": ref,
            }
    return None


def parse_inputs_arg(raw: str | None) -> list[tuple[int, int]]:
    if not raw:
        return []
    out = []
    for part in raw.split(","):
        f_s, m_s = part.split(":")
        out.append((int(f_s), int(m_s, 16)))
    return out


def main():
    parser = argparse.ArgumentParser(description="mGBA vs MonadAdvance Differential Oracle")
    parser.add_argument("rom", help="Path to .gba ROM")
    parser.add_argument("--frames", type=int, default=180, help="Frames to trace")
    parser.add_argument(
        "--inputs",
        default="30:8,60:1,90:8,120:1",
        help="Comma-separated frame:hex_keymask pairs (e.g. 30:8,60:1)",
    )
    parser.add_argument("--libmgba", default=None, help="Path to libmgba.dylib")
    parser.add_argument("--ignore-video", action="store_true", help="Ignore video CRC mismatches")
    args = parser.parse_args()

    inputs = parse_inputs_arg(args.inputs)
    oracle = MgbaOracle(args.libmgba)

    print(f"[Oracle] Tracing {args.rom} for {args.frames} frames...")
    mgba_trace = oracle.run_trace(args.rom, args.frames, inputs)
    ma_trace = run_monadadvance_oracle(args.rom, args.frames, inputs)

    mismatch = compare_records(
        ma_trace, mgba_trace, key_field="frame", check_video=not args.ignore_video
    )
    if mismatch is None:
        print(f"PASS: 100% state & framebuffer match across all {args.frames} frames!")
        sys.exit(0)

    div_frame = mismatch["frame"]
    print(f"DIVERGENCE at Frame {div_frame}:")
    for d in mismatch["diffs"]:
        print(f"  - {d}")

    print(f"\n[Bisect] Zooming into Frame {div_frame} scanline-by-scanline (LY 0..227)...")
    mgba_lines = oracle.run_trace(args.rom, args.frames, inputs, bisect_frame=div_frame)
    ma_lines = run_monadadvance_oracle(args.rom, args.frames, inputs, bisect_frame=div_frame)

    line_mismatch = compare_records(ma_lines, mgba_lines, key_field="ly", check_video=False)
    if line_mismatch:
        print(f"EXACT SCANLINE DIVERGENCE at Frame {div_frame}, LY={line_mismatch['ly']}:")
        for d in line_mismatch["diffs"]:
            print(f"  - {d}")
    else:
        print("CPU/IO registers matched across all 228 scanlines; divergence is purely PPU pixel output.")
    sys.exit(1)


if __name__ == "__main__":
    main()
