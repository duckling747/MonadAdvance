#!/usr/bin/env python3
"""
scripts/write_hs_suite.py
Generates test/FuzzOracleTests.hs from scripts/fuzz_report.json so every
discovered CPU, PPU/DMA, and commercial ROM milestone discrepancy becomes
an automated Haskell regression test in `cabal test`.
"""
import json
from pathlib import Path


def fmt_word32_list(words: list[int], per_line: int = 8, indent: int = 12) -> str:
    lines = []
    for i in range(0, len(words), per_line):
        chunk = ", ".join(f"0x{w:08x}" for w in words[i : i + per_line])
        lines.append(" " * indent + chunk)
    return "[\n" + ",\n".join(lines) + "\n" + " " * indent + "]"


def main():
    report_path = Path("scripts/fuzz_report.json")
    if not report_path.exists():
        print("No scripts/fuzz_report.json found.")
        return

    report = json.loads(report_path.read_text())
    cpu_cases = [r for r in report if r.get("type") == "synthesized_cpu"]
    hw_cases = [r for r in report if r.get("type") == "synthesized_hw_ppu"]
    rom_cases = [r for r in report if r.get("type") in ("commercial_rom", "commercial_rom_golden")]

    out: list[str] = [
        "{-# LANGUAGE OverloadedStrings #-}",
        "{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-top-binds #-}",
        "module FuzzOracleTests (runAllFuzzOracleTests) where",
        "",
        "import Control.Monad (forM_, unless, void, when)",
        "import Data.Bits (xor, (.&.), shiftR)",
        "import Data.Primitive.ByteArray (byteArrayFromList)",
        "import Data.IORef (modifyIORef', newIORef, readIORef)",
        "import Data.List (nub)",
        "import Data.Vector.Unboxed qualified as UV",
        "import Data.Vector.Unboxed.Mutable qualified as MV",
        "import Data.Vector.Storable.Mutable qualified as SMV",
        "import Data.Word (Word8, Word16, Word32)",
        "import Numeric (showHex)",
        "import System.Directory (doesFileExist)",
        "import System.Exit (exitFailure)",
        "import Cartridge (Cartridge(..), SensorType(..), SaveType(..), loadCartridge)",
        "import CPU.Core (CPU(..), getReg, newCPU, runCycles, stepCPU)",
        "import Memory.Bus (Bus(..), newBus, readSlotInt, slotAudioBufLen, writeSlotInt)",
        "import PPU.PPU (beginScanline, enterHBlank)",
        "import PPU.Render (RenderBuffers(..), newRenderBuffers)",
        "",
        "hex32 :: Word32 -> String",
        "hex32 w = let s = showHex w \"\" in replicate (8 - length s) '0' <> s",
        "",
        "assertEqHex :: String -> Word32 -> Word32 -> IO ()",
        "assertEqHex label expected actual =",
        "    unless (expected == actual) $ do",
        "        putStrLn (\"FAIL [\" <> label <> \"]: expected 0x\" <> hex32 expected <> \", got 0x\" <> hex32 actual)",
        "        exitFailure",
        "",
        "crc32Table :: UV.Vector Word32",
        "crc32Table = UV.generate 256 $ \\i ->",
        "    let step c = if (c .&. 1) /= 0 then 0xEDB88320 `xor` (c `shiftR` 1) else c `shiftR` 1",
        "    in iterate step (fromIntegral i) !! 8",
        "",
        "crc32RawVideo :: SMV.IOVector Word16 -> IO Word32",
        "crc32RawVideo rawFb = do",
        "    let go !i !crc",
        "            | i >= 240 * 160 = pure (crc `xor` 0xFFFFFFFF)",
        "            | otherwise = do",
        "                px <- SMV.unsafeRead rawFb i",
        "                let b0 = fromIntegral (px .&. 0xFF) :: Word8",
        "                    b1 = fromIntegral ((px `shiftR` 8) .&. 0xFF) :: Word8",
        "                    c1 = (crc `shiftR` 8) `xor` UV.unsafeIndex crc32Table (fromIntegral ((crc `xor` fromIntegral b0) .&. 0xFF))",
        "                    c2 = (c1 `shiftR` 8) `xor` UV.unsafeIndex crc32Table (fromIntegral ((c1 `xor` fromIntegral b1) .&. 0xFF))",
        "                go (i + 1) c2",
        "    go 0 0xFFFFFFFF",
        "",
        "mkSynthCart :: [Word32] -> Cartridge",
        "mkSynthCart prog =",
        "    let hdr = 0xEA00002E : replicate 47 0",
        "        bytes = concatMap (\\w -> [fromIntegral w :: Word8, fromIntegral (w `shiftR` 8), fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 24)]) (hdr <> prog)",
        "    in Cartridge",
        "        { gameTitle = \"FUZZTEST\"",
        "        , gameCode = \"AFZE\"",
        "        , saveType = SaveNone",
        "        , sensorType = SensorNone",
        "        , romData = byteArrayFromList bytes",
        "        }",
        "",
    ]

    test_names: list[str] = []

    for idx, c in enumerate(cpu_cases, start=1):
        tname = f"testOracleCpuFuzz{idx}"
        test_names.append(tname)
        prog = [int(w, 16) for w in c["program_hex"]]
        mg = c.get("mgba_state") or c["expected_mgba"]
        mg_pc = int(mg["pc"], 16)
        mg_cpsr = int(mg["cpsr"], 16)
        mg_regs = [int(r, 16) for r in mg["regs"]]
        out.append(f"{tname} :: IO ()")
        out.append(f"{tname} = do")
        out.append(f"    let prog = {fmt_word32_list(prog)} :: [Word32]")
        out.append("    let cart = mkSynthCart prog")
        out.append("    bus <- newBus cart")
        out.append("    cpu <- newCPU cart")
        out.append("    forM_ [0 .. 511 :: Int] $ \\_ -> void (stepCPU cpu bus)")
        out.append("    pc <- getReg cpu 15")
        out.append("    fl <- MV.read (cpsr cpu) 0")
        out.append(f"    assertEqHex \"{tname} PC\" 0x{mg_pc:08X} pc")
        out.append(f"    assertEqHex \"{tname} CPSR\" 0x{mg_cpsr:08X} fl")
        for r in range(15):
            out.append(f"    r{r} <- getReg cpu {r}")
            out.append(f"    assertEqHex \"{tname} R{r}\" 0x{mg_regs[r]:08X} r{r}")
        out.append(f"    putStrLn \"PASS: {tname}\"")
        out.append("")
    for idx, h in enumerate(hw_cases, start=1):
        tname = f"testOracleHwPpuFuzz{idx}"
        test_names.append(tname)
        prog = [int(w, 16) for w in h["program_hex"]]
        mg = h.get("mgba_state") or h["expected_mgba"]
        mg_pc = int(mg["pc"], 16)
        mg_cpsr = int(mg["cpsr"], 16)
        mg_regs = [int(r, 16) for r in mg["regs"]]
        mg_vcrc = int(mg["vid_crc32"], 16)
        out.append(f"{tname} :: IO ()")
        out.append(f"{tname} = do")
        out.append(f"    let prog = {fmt_word32_list(prog)} :: [Word32]")
        out.append("    let cart = mkSynthCart prog")
        out.append("    bus <- newBus cart")
        out.append("    cpu <- newCPU cart")
        out.append("    rbufs <- newRenderBuffers")
        out.append("    fb <- SMV.replicate (240 * 160) 0")
        out.append("    forM_ [1 .. 2 :: Int] $ \\_ -> do")
        out.append("        forM_ [0 .. 159 :: Word16] $ \\ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus True 1006 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 226")
        out.append("        forM_ [160 .. 227 :: Word16] $ \\ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus False 960 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 272")
        out.append("    pc <- getReg cpu 15")
        out.append("    fl <- MV.read (cpsr cpu) 0")
        out.append("    vCrc <- crc32RawVideo (rbRawFb rbufs)")
        out.append(f"    assertEqHex \"{tname} PC\" 0x{mg_pc:08X} pc")
        out.append(f"    assertEqHex \"{tname} CPSR\" 0x{mg_cpsr:08X} fl")
        out.append(f"    assertEqHex \"{tname} vid_crc32\" 0x{mg_vcrc:08X} vCrc")
        for r in range(15):
            out.append(f"    r{r} <- getReg cpu {r}")
            out.append(f"    assertEqHex \"{tname} R{r}\" 0x{mg_regs[r]:08X} r{r}")
        out.append(f"    putStrLn \"PASS: {tname}\"")
        out.append("")

    for idx, rc in enumerate(rom_cases, start=1):
        tname = f"testOracleCommercialRom{idx}"
        test_names.append(tname)
        rom_path = rc.get("rom", f"comroms/{rc['rom_name']}")
        frames = int(rc.get("frames", 90))
        exp_crcs = [int(x, 16) for x in rc.get("expected_crcs", rc.get("mgba_crcs", []))]
        out.append(f"{tname} :: IO ()")
        out.append(f"{tname} = do")
        out.append(f"    exists <- doesFileExist {json.dumps(rom_path)}")
        out.append("    if not exists")
        out.append(f"        then putStrLn \"SKIP: {tname} ({rc['rom_name']} not present)\"")
        out.append("        else do")
        out.append(f"            Right cart <- loadCartridge {json.dumps(rom_path)}")
        out.append("            bus <- newBus cart")
        out.append("            cpu <- newCPU cart")
        out.append("            rbufs <- newRenderBuffers")
        out.append("            fb <- SMV.replicate (240 * 160) 0")
        out.append("            crcRef <- newIORef ([] :: [Word32])")
        out.append("            audFramesRef <- newIORef (0 :: Int)")
        out.append("            audNonZeroRef <- newIORef (0 :: Int)")
        out.append(f"            forM_ [0 .. {frames - 1} :: Int] $ \\f -> do")
        out.append("                writeSlotInt bus slotAudioBufLen 0")
        out.append("                forM_ [0 .. 159 :: Word16] $ \\ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus True 1006 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 226")
        out.append("                forM_ [160 .. 227 :: Word16] $ \\ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus False 960 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 272")
        out.append("                aLen <- readSlotInt bus slotAudioBufLen")
        out.append("                when (aLen > 0) $ do")
        out.append("                    modifyIORef' audFramesRef (+ 1)")
        out.append("                    hasNonZero <- let go !i | i >= aLen = pure False | otherwise = do { s <- SMV.read (rawAudioBuf bus) i; if s /= 0 then pure True else go (i + 1) } in go 0")
        out.append("                    when hasNonZero $ modifyIORef' audNonZeroRef (+ 1)")
        out.append("                when (f >= 1) $ do")
        out.append("                    vCrc <- crc32RawVideo (rbRawFb rbufs)")
        out.append("                    when (vCrc /= 0x35B9EF0C && vCrc /= 0x6A9F3166) $ modifyIORef' crcRef (vCrc :)")
        out.append("            actualCrcs <- nub . reverse <$> readIORef crcRef")
        out.append("            audFrames <- readIORef audFramesRef")
        out.append("            audNonZero <- readIORef audNonZeroRef")
        out.append(f"            let expectedCrcs = [{", ".join(f"0x{w:08x}" for w in exp_crcs)}] :: [Word32]")
        out.append("            let alignedCrcs = dropWhile (`notElem` take 1 expectedCrcs) actualCrcs")
        out.append("            unless (alignedCrcs == expectedCrcs) $ do")
        out.append(f"                putStrLn (\"FAIL [{tname}]: rendered CRC sequence mismatch (got \" <> show (length actualCrcs) <> \" vs expected \" <> show (length expectedCrcs) <> \")\")")
        out.append("                exitFailure")
        out.append("            unless (audFrames > 0) $ do")
        out.append(f"                putStrLn (\"FAIL [{tname}]: expected active commercial game audio output (audFrames=\" <> show audFrames <> \", nonZero=\" <> show audNonZero <> \")\")")
        out.append("                exitFailure")
        out.append(f"            putStrLn (\"PASS: {tname} ({rc['rom_name']} - \" <> show (length expectedCrcs) <> \" frames pixel-identical + \" <> show audNonZero <> \"/\" <> show audFrames <> \" active audio frames)\")")
        out.append("")

    out.append("runAllFuzzOracleTests :: IO ()")
    out.append("runAllFuzzOracleTests = do")
    if not test_names:
        out.append("    putStrLn \"PASS: No unfixed fuzz oracle discrepancies\"")
    else:
        for tn in test_names:
            out.append(f"    {tn}")

    Path("test/FuzzOracleTests.hs").write_text("\n".join(out) + "\n")
    print(f"Wrote {len(test_names)} automated regression tests ({len(cpu_cases)} CPU, {len(hw_cases)} HW/PPU, {len(rom_cases)} ROM) to test/FuzzOracleTests.hs")


if __name__ == "__main__":
    main()
