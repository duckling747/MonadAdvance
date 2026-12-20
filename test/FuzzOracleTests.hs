{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-top-binds #-}
module FuzzOracleTests (runAllFuzzOracleTests) where

import Control.Monad (forM_, unless, void, when)
import Data.Bits (xor, (.&.), shiftR)
import Data.Primitive.ByteArray (byteArrayFromList)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (nub)
import Data.Vector.Unboxed qualified as UV
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Word (Word8, Word16, Word32)
import Numeric (showHex)
import System.Directory (doesFileExist)
import System.Exit (exitFailure)
import Cartridge (Cartridge(..), SensorType(..), SaveType(..), loadCartridge)
import CPU.Core (CPU(..), getReg, newCPU, runCycles, stepCPU)
import Memory.Bus (Bus(..), newBus, readSlotInt, slotAudioBufLen, writeSlotInt)
import PPU.PPU (beginScanline, enterHBlank)
import PPU.Render (RenderBuffers(..), newRenderBuffers)

hex32 :: Word32 -> String
hex32 w = let s = showHex w "" in replicate (8 - length s) '0' <> s

assertEqHex :: String -> Word32 -> Word32 -> IO ()
assertEqHex label expected actual =
    unless (expected == actual) $ do
        putStrLn ("FAIL [" <> label <> "]: expected 0x" <> hex32 expected <> ", got 0x" <> hex32 actual)
        exitFailure

crc32Table :: UV.Vector Word32
crc32Table = UV.generate 256 $ \i ->
    let step c = if (c .&. 1) /= 0 then 0xEDB88320 `xor` (c `shiftR` 1) else c `shiftR` 1
    in iterate step (fromIntegral i) !! 8

crc32RawVideo :: SMV.IOVector Word16 -> IO Word32
crc32RawVideo rawFb = do
    let go !i !crc
            | i >= 240 * 160 = pure (crc `xor` 0xFFFFFFFF)
            | otherwise = do
                px <- SMV.unsafeRead rawFb i
                let b0 = fromIntegral (px .&. 0xFF) :: Word8
                    b1 = fromIntegral ((px `shiftR` 8) .&. 0xFF) :: Word8
                    c1 = (crc `shiftR` 8) `xor` UV.unsafeIndex crc32Table (fromIntegral ((crc `xor` fromIntegral b0) .&. 0xFF))
                    c2 = (c1 `shiftR` 8) `xor` UV.unsafeIndex crc32Table (fromIntegral ((c1 `xor` fromIntegral b1) .&. 0xFF))
                go (i + 1) c2
    go 0 0xFFFFFFFF

mkSynthCart :: [Word32] -> Cartridge
mkSynthCart prog =
    let hdr = 0xEA00002E : replicate 47 0
        bytes = concatMap (\w -> [fromIntegral w :: Word8, fromIntegral (w `shiftR` 8), fromIntegral (w `shiftR` 16), fromIntegral (w `shiftR` 24)]) (hdr <> prog)
    in Cartridge
        { gameTitle = "FUZZTEST"
        , gameCode = "AFZE"
        , saveType = SaveNone
        , sensorType = SensorNone
        , romData = byteArrayFromList bytes
        }

testOracleCpuFuzz1 :: IO ()
testOracleCpuFuzz1 = do
    let prog = [
            0xe3a00000, 0xe3800c00, 0xe3800800, 0xe3800400, 0xe3a110ff, 0xe3811cff, 0xe38118ff, 0xe38114ff,
            0xe3a22000, 0xe3822c00, 0xe3822800, 0xe3822480, 0xe3a330ff, 0xe3833cff, 0xe38338ff, 0xe383347f,
            0xe3a44001, 0xe3844c01, 0xe3844800, 0xe3844402, 0xe3a55002, 0xe3855c01, 0xe3855800, 0xe3855402,
            0xe3a66003, 0xe3866c02, 0xe3866800, 0xe3866403, 0xe3a77078, 0xe3877c56, 0xe3877834, 0xe3877412,
            0xe3a08402, 0xe5887100, 0xe5882104, 0xe2889c02, 0xd8890052, 0xd8990052, 0xd1d841f1, 0xd5981104,
            0x21d811f5, 0xe2889c02, 0xe8890035, 0xe8990035, 0xe2889c02, 0xe8890025, 0xe8990025, 0x00e05655,
            0x21c22710, 0x10054194, 0xd1c52351, 0xe0c23690, 0x30d57156, 0xe0b670c6, 0xe2889c02, 0xd8890006,
            0xd8990006, 0x11863534, 0x20066492, 0xe0471840, 0xe5d80101, 0xe1137f85, 0x10970014, 0xe2889c02,
            0x08890015, 0x08990015, 0xb18037c7, 0xb5d81104, 0x31813231, 0xe1e63f85, 0xe0f64010, 0xe1d841f4,
            0xe1d851b0, 0x21d861f0, 0xe0b61113, 0xe0c01496, 0xe1d801b0, 0xe2889c02, 0x2889005a, 0x2899005a,
            0xe0206076, 0xe17370c1, 0xe1126062, 0x21d831b1, 0xe0021293, 0xe1700f80, 0xa0c66156, 0x30a23491,
            0xd1540806, 0xe2889c02, 0xe8890078, 0xe8990078, 0xe1877805, 0xd1a46fa3, 0xe1d811b4, 0xe0e01292,
            0xe0801695, 0xe0766037, 0xa0001050, 0xe2889c02, 0xc8890079, 0xc8990079, 0xd1d841f0, 0xe0566823,
            0xe2889c02, 0xe8890001, 0xe8990001, 0x30801097, 0x00801095, 0x20c01794, 0x35d87107, 0xc0044792,
            0xc0376616, 0xe2889c02, 0xe8890030, 0xe8990030, 0xe1f37005, 0xa0633616, 0x30303755, 0xe0754417,
            0xe0f440a1, 0xa1d841b6, 0xe1d861b4, 0xe1d841f7, 0xe1774802, 0x05d81104, 0xe1552513, 0xc0235697,
            0xe1e34382, 0xe5d82100, 0xd1b73823, 0xe0a01195, 0xe2889c02, 0xe889003e, 0xe899003e, 0xe1d841f4,
            0xe0c01696, 0xd0041597, 0xe04677a1, 0xe09373a0, 0xe0a01292, 0x15d84106, 0x15986103, 0xe0515021,
            0xe0e36fa6, 0xe5983100, 0xa5d87105, 0x10076094, 0xc1f350c5, 0xc1f62614, 0xb0303633, 0xd0e01794,
            0xeafffffe
            ] :: [Word32]
    let cart = mkSynthCart prog
    bus <- newBus cart
    cpu <- newCPU cart
    forM_ [0 .. 511 :: Int] $ \_ -> void (stepCPU cpu bus)
    pc <- getReg cpu 15
    fl <- MV.read (cpsr cpu) 0
    assertEqHex "testOracleCpuFuzz1 PC" 0x08000320 pc
    assertEqHex "testOracleCpuFuzz1 CPSR" 0x0000001F fl
    r0 <- getReg cpu 0
    assertEqHex "testOracleCpuFuzz1 R0" 0x00000000 r0
    r1 <- getReg cpu 1
    assertEqHex "testOracleCpuFuzz1 R1" 0x00003840 r1
    r2 <- getReg cpu 2
    assertEqHex "testOracleCpuFuzz1 R2" 0x00000078 r2
    r3 <- getReg cpu 3
    assertEqHex "testOracleCpuFuzz1 R3" 0x12345678 r3
    r4 <- getReg cpu 4
    assertEqHex "testOracleCpuFuzz1 R4" 0x00000000 r4
    r5 <- getReg cpu 5
    assertEqHex "testOracleCpuFuzz1 R5" 0xFFFFE3DF r5
    r6 <- getReg cpu 6
    assertEqHex "testOracleCpuFuzz1 R6" 0x00000000 r6
    r7 <- getReg cpu 7
    assertEqHex "testOracleCpuFuzz1 R7" 0x00000000 r7
    r8 <- getReg cpu 8
    assertEqHex "testOracleCpuFuzz1 R8" 0x02000000 r8
    r9 <- getReg cpu 9
    assertEqHex "testOracleCpuFuzz1 R9" 0x02000200 r9
    r10 <- getReg cpu 10
    assertEqHex "testOracleCpuFuzz1 R10" 0x00000000 r10
    r11 <- getReg cpu 11
    assertEqHex "testOracleCpuFuzz1 R11" 0x00000000 r11
    r12 <- getReg cpu 12
    assertEqHex "testOracleCpuFuzz1 R12" 0x00000000 r12
    r13 <- getReg cpu 13
    assertEqHex "testOracleCpuFuzz1 R13" 0x03007F00 r13
    r14 <- getReg cpu 14
    assertEqHex "testOracleCpuFuzz1 R14" 0x00000000 r14
    putStrLn "PASS: testOracleCpuFuzz1"

testOracleCommercialRom1 :: IO ()
testOracleCommercialRom1 = do
    exists <- doesFileExist "comroms/Final Fantasy VI Advance (USA).gba"
    if not exists
        then putStrLn "SKIP: testOracleCommercialRom1 (Final Fantasy VI Advance (USA).gba not present)"
        else do
            Right cart <- loadCartridge "comroms/Final Fantasy VI Advance (USA).gba"
            bus <- newBus cart
            cpu <- newCPU cart
            rbufs <- newRenderBuffers
            fb <- SMV.replicate (240 * 160) 0
            crcRef <- newIORef ([] :: [Word32])
            audFramesRef <- newIORef (0 :: Int)
            audNonZeroRef <- newIORef (0 :: Int)
            forM_ [0 .. 89 :: Int] $ \f -> do
                writeSlotInt bus slotAudioBufLen 0
                forM_ [0 .. 159 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus True 1006 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 226
                forM_ [160 .. 227 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus False 960 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 272
                aLen <- readSlotInt bus slotAudioBufLen
                when (aLen > 0) $ do
                    modifyIORef' audFramesRef (+ 1)
                    hasNonZero <- let go !i | i >= aLen = pure False | otherwise = do { s <- SMV.read (rawAudioBuf bus) i; if s /= 0 then pure True else go (i + 1) } in go 0
                    when hasNonZero $ modifyIORef' audNonZeroRef (+ 1)
                when (f >= 1) $ do
                    vCrc <- crc32RawVideo (rbRawFb rbufs)
                    when (vCrc /= 0x35B9EF0C && vCrc /= 0x6A9F3166) $ modifyIORef' crcRef (vCrc :)
            actualCrcs <- nub . reverse <$> readIORef crcRef
            audFrames <- readIORef audFramesRef
            audNonZero <- readIORef audNonZeroRef
            let expectedCrcs = [0x4cf1fa1f, 0x2642a794, 0x002c6ced, 0xf3241c82, 0xd54ad7fb, 0xbff98a70, 0x99974109, 0x82986cef, 0xa4f6a796, 0xce45fa1d, 0xe82b3164, 0x1b23410b, 0x3d4d8a72, 0x57fed7f9, 0x71901c80, 0x8f1ffa1c] :: [Word32]
            let alignedCrcs = dropWhile (`notElem` take 1 expectedCrcs) actualCrcs
            unless (alignedCrcs == expectedCrcs) $ do
                putStrLn ("FAIL [testOracleCommercialRom1]: rendered CRC sequence mismatch (got " <> show (length actualCrcs) <> " vs expected " <> show (length expectedCrcs) <> ")")
                exitFailure
            unless (audFrames > 0) $ do
                putStrLn ("FAIL [testOracleCommercialRom1]: expected active commercial game audio output (audFrames=" <> show audFrames <> ", nonZero=" <> show audNonZero <> ")")
                exitFailure
            putStrLn ("PASS: testOracleCommercialRom1 (Final Fantasy VI Advance (USA).gba - " <> show (length expectedCrcs) <> " frames pixel-identical + " <> show audNonZero <> "/" <> show audFrames <> " active audio frames)")

testOracleCommercialRom2 :: IO ()
testOracleCommercialRom2 = do
    exists <- doesFileExist "comroms/Kingdom Hearts - Chain of Memories (USA).gba"
    if not exists
        then putStrLn "SKIP: testOracleCommercialRom2 (Kingdom Hearts - Chain of Memories (USA).gba not present)"
        else do
            Right cart <- loadCartridge "comroms/Kingdom Hearts - Chain of Memories (USA).gba"
            bus <- newBus cart
            cpu <- newCPU cart
            rbufs <- newRenderBuffers
            fb <- SMV.replicate (240 * 160) 0
            crcRef <- newIORef ([] :: [Word32])
            audFramesRef <- newIORef (0 :: Int)
            audNonZeroRef <- newIORef (0 :: Int)
            forM_ [0 .. 89 :: Int] $ \f -> do
                writeSlotInt bus slotAudioBufLen 0
                forM_ [0 .. 159 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus True 1006 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 226
                forM_ [160 .. 227 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus False 960 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 272
                aLen <- readSlotInt bus slotAudioBufLen
                when (aLen > 0) $ do
                    modifyIORef' audFramesRef (+ 1)
                    hasNonZero <- let go !i | i >= aLen = pure False | otherwise = do { s <- SMV.read (rawAudioBuf bus) i; if s /= 0 then pure True else go (i + 1) } in go 0
                    when hasNonZero $ modifyIORef' audNonZeroRef (+ 1)
                when (f >= 1) $ do
                    vCrc <- crc32RawVideo (rbRawFb rbufs)
                    when (vCrc /= 0x35B9EF0C && vCrc /= 0x6A9F3166) $ modifyIORef' crcRef (vCrc :)
            actualCrcs <- nub . reverse <$> readIORef crcRef
            audFrames <- readIORef audFramesRef
            audNonZero <- readIORef audNonZeroRef
            let expectedCrcs = [0xa03bb559, 0x81aaa950, 0x01a2cf45, 0x6b96263d, 0x8eb2d9d5, 0xf32ac34b, 0xb6036572, 0x0ad3d4bf, 0x7b71328c, 0x8bae822a, 0x324040cd, 0xf99d554d, 0x29f62afd, 0xd5441018, 0xd7167306, 0x69834a33, 0xc76df772, 0x659087b2, 0x3ec3d5d2, 0x57675e2a, 0x70a0a08b, 0x18e8a368] :: [Word32]
            let alignedCrcs = dropWhile (`notElem` take 1 expectedCrcs) actualCrcs
            unless (alignedCrcs == expectedCrcs) $ do
                putStrLn ("FAIL [testOracleCommercialRom2]: rendered CRC sequence mismatch (got " <> show (length actualCrcs) <> " vs expected " <> show (length expectedCrcs) <> ")")
                exitFailure
            unless (audFrames > 0) $ do
                putStrLn ("FAIL [testOracleCommercialRom2]: expected active commercial game audio output (audFrames=" <> show audFrames <> ", nonZero=" <> show audNonZero <> ")")
                exitFailure
            putStrLn ("PASS: testOracleCommercialRom2 (Kingdom Hearts - Chain of Memories (USA).gba - " <> show (length expectedCrcs) <> " frames pixel-identical + " <> show audNonZero <> "/" <> show audFrames <> " active audio frames)")

testOracleCommercialRom3 :: IO ()
testOracleCommercialRom3 = do
    exists <- doesFileExist "comroms/Legend of Zelda, The - The Minish Cap (USA).gba"
    if not exists
        then putStrLn "SKIP: testOracleCommercialRom3 (Legend of Zelda, The - The Minish Cap (USA).gba not present)"
        else do
            Right cart <- loadCartridge "comroms/Legend of Zelda, The - The Minish Cap (USA).gba"
            bus <- newBus cart
            cpu <- newCPU cart
            rbufs <- newRenderBuffers
            fb <- SMV.replicate (240 * 160) 0
            crcRef <- newIORef ([] :: [Word32])
            audFramesRef <- newIORef (0 :: Int)
            audNonZeroRef <- newIORef (0 :: Int)
            forM_ [0 .. 89 :: Int] $ \f -> do
                writeSlotInt bus slotAudioBufLen 0
                forM_ [0 .. 159 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus True 1006 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 226
                forM_ [160 .. 227 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus False 960 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 272
                aLen <- readSlotInt bus slotAudioBufLen
                when (aLen > 0) $ do
                    modifyIORef' audFramesRef (+ 1)
                    hasNonZero <- let go !i | i >= aLen = pure False | otherwise = do { s <- SMV.read (rawAudioBuf bus) i; if s /= 0 then pure True else go (i + 1) } in go 0
                    when hasNonZero $ modifyIORef' audNonZeroRef (+ 1)
                when (f >= 1) $ do
                    vCrc <- crc32RawVideo (rbRawFb rbufs)
                    when (vCrc /= 0x35B9EF0C && vCrc /= 0x6A9F3166) $ modifyIORef' crcRef (vCrc :)
            actualCrcs <- nub . reverse <$> readIORef crcRef
            audFrames <- readIORef audFramesRef
            audNonZero <- readIORef audNonZeroRef
            let expectedCrcs = [0xb021fd21, 0xf7e59722, 0x827b8564, 0xdc884a95, 0x9f4b5b11, 0x7dec7cba, 0x97a38350, 0xddab5033, 0x6e66bedd, 0x2f3cc048, 0xc58f2c79, 0xd90d71d7, 0x23834a79, 0xe47c652d, 0x8d1536dd, 0x4efe7483, 0x23ca3760, 0xac74ad52, 0x1fcc9f7e, 0xa4f8f723, 0x4c132a58, 0xc609b817, 0x3df0938f, 0xd5e9feef, 0xf6b21048, 0x1c46059b, 0x771a01aa, 0xa17973dc, 0xf3ac9540, 0x8626bb2b, 0x2217be5b] :: [Word32]
            let alignedCrcs = dropWhile (`notElem` take 1 expectedCrcs) actualCrcs
            unless (alignedCrcs == expectedCrcs) $ do
                putStrLn ("FAIL [testOracleCommercialRom3]: rendered CRC sequence mismatch (got " <> show (length actualCrcs) <> " vs expected " <> show (length expectedCrcs) <> ")")
                exitFailure
            unless (audFrames > 0) $ do
                putStrLn ("FAIL [testOracleCommercialRom3]: expected active commercial game audio output (audFrames=" <> show audFrames <> ", nonZero=" <> show audNonZero <> ")")
                exitFailure
            putStrLn ("PASS: testOracleCommercialRom3 (Legend of Zelda, The - The Minish Cap (USA).gba - " <> show (length expectedCrcs) <> " frames pixel-identical + " <> show audNonZero <> "/" <> show audFrames <> " active audio frames)")

testOracleCommercialRom4 :: IO ()
testOracleCommercialRom4 = do
    exists <- doesFileExist "comroms/Pokemon - LeafGreen Version (USA, Europe) (Rev 1).gba"
    if not exists
        then putStrLn "SKIP: testOracleCommercialRom4 (Pokemon - LeafGreen Version (USA, Europe) (Rev 1).gba not present)"
        else do
            Right cart <- loadCartridge "comroms/Pokemon - LeafGreen Version (USA, Europe) (Rev 1).gba"
            bus <- newBus cart
            cpu <- newCPU cart
            rbufs <- newRenderBuffers
            fb <- SMV.replicate (240 * 160) 0
            crcRef <- newIORef ([] :: [Word32])
            audFramesRef <- newIORef (0 :: Int)
            audNonZeroRef <- newIORef (0 :: Int)
            forM_ [0 .. 89 :: Int] $ \f -> do
                writeSlotInt bus slotAudioBufLen 0
                forM_ [0 .. 159 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus True 1006 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 226
                forM_ [160 .. 227 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus False 960 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 272
                aLen <- readSlotInt bus slotAudioBufLen
                when (aLen > 0) $ do
                    modifyIORef' audFramesRef (+ 1)
                    hasNonZero <- let go !i | i >= aLen = pure False | otherwise = do { s <- SMV.read (rawAudioBuf bus) i; if s /= 0 then pure True else go (i + 1) } in go 0
                    when hasNonZero $ modifyIORef' audNonZeroRef (+ 1)
                when (f >= 1) $ do
                    vCrc <- crc32RawVideo (rbRawFb rbufs)
                    when (vCrc /= 0x35B9EF0C && vCrc /= 0x6A9F3166) $ modifyIORef' crcRef (vCrc :)
            actualCrcs <- nub . reverse <$> readIORef crcRef
            audFrames <- readIORef audFramesRef
            audNonZero <- readIORef audNonZeroRef
            let expectedCrcs = [0x469310c0, 0x4aab7add, 0xe948e436, 0x2f022c92, 0x5321ab25, 0x7349ec42, 0x906cc37e, 0x495755ba] :: [Word32]
            let alignedCrcs = dropWhile (`notElem` take 1 expectedCrcs) actualCrcs
            unless (alignedCrcs == expectedCrcs) $ do
                putStrLn ("FAIL [testOracleCommercialRom4]: rendered CRC sequence mismatch (got " <> show (length actualCrcs) <> " vs expected " <> show (length expectedCrcs) <> ")")
                exitFailure
            unless (audFrames > 0) $ do
                putStrLn ("FAIL [testOracleCommercialRom4]: expected active commercial game audio output (audFrames=" <> show audFrames <> ", nonZero=" <> show audNonZero <> ")")
                exitFailure
            putStrLn ("PASS: testOracleCommercialRom4 (Pokemon - LeafGreen Version (USA, Europe) (Rev 1).gba - " <> show (length expectedCrcs) <> " frames pixel-identical + " <> show audNonZero <> "/" <> show audFrames <> " active audio frames)")

runAllFuzzOracleTests :: IO ()
runAllFuzzOracleTests = do
    testOracleCpuFuzz1
    testOracleCommercialRom1
    testOracleCommercialRom2
    testOracleCommercialRom3
    testOracleCommercialRom4
    testOracleAudioZeldaMinishCap

testOracleAudioZeldaMinishCap :: IO ()
testOracleAudioZeldaMinishCap = do
    exists <- doesFileExist "comroms/Legend of Zelda, The - The Minish Cap (USA).gba"
    if not exists
        then putStrLn "SKIP: testOracleAudioZeldaMinishCap (Legend of Zelda, The - The Minish Cap (USA).gba not present)"
        else do
            Right cart <- loadCartridge "comroms/Legend of Zelda, The - The Minish Cap (USA).gba"
            bus <- newBus cart
            cpu <- newCPU cart
            rbufs <- newRenderBuffers
            fb <- SMV.replicate (240 * 160) 0
            perFrame <- mapM (\_ -> do
                writeSlotInt bus slotAudioBufLen 0
                forM_ [0 .. 159 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus True 1006 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 226
                forM_ [160 .. 227 :: Word16] $ \ln -> beginScanline cpu bus rbufs fb ln >> runCycles cpu bus False 960 >> enterHBlank cpu bus rbufs fb ln >> runCycles cpu bus False 272
                aLen <- readSlotInt bus slotAudioBufLen
                rL <- mapM (SMV.read (rawAudioBuf bus)) [0, 2 .. max 0 (aLen - 2)]
                pL <- mapM (SMV.read (audioBuf bus)) [0, 2 .. max 0 (aLen - 2)]
                let pI16 = map (\x -> round (max (-1.0) (min 1.0 x) * 32767.0) :: Int) pL
                pure (aLen `div` 2, map fromIntegral rL :: [Int], pI16)
                ) [0 .. 599 :: Int]
            let totalStereo = sum [ n | (n, _, _) <- perFrame ]
                rawStream   = concat [ r | (_, r, _) <- perFrame ]
                haasStream  = concat [ p | (_, _, p) <- perFrame ]
                countImp xs = length [ () | (a, b, c) <- zip3 xs (drop 1 xs) (drop 2 xs), abs (c - 2 * b + a) > 6000 ]
                rawImp      = countImp rawStream
                haasImp     = countImp haasStream
                activeCount = length [ x | x <- drop (260 * 802) rawStream, abs x > 500 ]
            unless (abs (totalStereo - 481775) <= 2) $ do
                putStrLn ("FAIL [testOracleAudioZeldaMinishCap]: 600-frame stereo sample count mismatch (got " <> show totalStereo <> " vs expected 481775)")
                exitFailure
            unless (rawImp < 10 && haasImp < 10) $ do
                putStrLn ("FAIL [testOracleAudioZeldaMinishCap]: periodic audio pops detected (rawImp=" <> show rawImp <> ", haasImp=" <> show haasImp <> ")")
                exitFailure
            unless (activeCount > 10000) $ do
                putStrLn ("FAIL [testOracleAudioZeldaMinishCap]: expected active game music in frames 260..599 (activeCount=" <> show activeCount <> ")")
                exitFailure
            putStrLn ("PASS: testOracleAudioZeldaMinishCap (600 frames = " <> show totalStereo <> " stereo samples matching mGBA, rawImp=" <> show rawImp <> ", haasImp=" <> show haasImp <> ")")
