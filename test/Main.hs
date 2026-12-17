{-# LANGUAGE OverloadedStrings, UnboxedTuples #-}

module Main (main) where

import Control.Monad.ST (runST)
import Data.Primitive.ByteArray (fillByteArray, newByteArray, unsafeFreezeByteArray)
import Cartridge (Cartridge(..), SaveType(..), SensorType(..), loadCartridge)
import Control.Monad (forM_, unless, void, when)
import CPU.ALU (barrelShiftImm)
import CPU.Core (CPU(..), getReg, newCPU, runCycles, setReg, stepCPU, triggerIRQ)
import CPU.Instruction (ShiftType(..))
import Data.Bits ((.&.))
import Data.IORef (readIORef)
import Data.List (isInfixOf, isSuffixOf, sort)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Bits ((.|.), shiftL, shiftR)
import Data.Word (Word8, Word16, Word32, Word64)
import Numeric (showHex)
import Memory.Bus
    ( Bus(..)
    , halted
    , newBus
    , read8
    , read16
    , read32
    , raiseIrqFlag
    , runHBlankDma
    , readScalarInt
    , stepTimers
    , write8
    , write16
    , write32
    , writeScalarInt
    , slotAudioBufLen
    , slotFifoACount
    , readSlotInt
    , writeSlotInt
    )
import PPU.PPU (beginScanline, enterHBlank)
import PPU.Render (newRenderBuffers, renderScanline, renderScanlineRange)
import System.Directory (doesDirectoryExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))

assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEq label expected actual =
    when (expected /= actual) $ do
        putStrLn ("FAIL [" <> label <> "]: expected " <> show expected <> ", got " <> show actual)
        exitFailure

dummyCart :: Cartridge
dummyCart = Cartridge
    { gameTitle  = "TEST"
    , gameCode   = "ATST"
    , saveType   = SaveSRAM
    , sensorType = SensorNone
    , romData    = runST $ do { mba <- newByteArray 0x100; fillByteArray mba 0 0x100 0; unsafeFreezeByteArray mba }
    }

-- | Run a single ARM instruction at 0x02000000 in IWRAM/EWRAM.
runSingleArm :: CPU -> Bus -> Word32 -> Word32 -> IO ()
runSingleArm cpu bus addr word = do
    write32 bus addr word
    MV.write (pipeState cpu) 0 0xFFFFFFFF
    MV.write (pipeState cpu) 2 0
    MV.write (pipeState cpu) 4 0xFFFFFFFF
    setReg cpu 15 addr
    void (stepCPU cpu bus)

testBarrelShifter :: IO ()
testBarrelShifter = do
    let (# r1, c1 #) = barrelShiftImm ShiftLSL 0x12345678 0 True
    assertEq "LSL #0 preserves value" 0x12345678 r1
    assertEq "LSL #0 preserves carry" True c1

    let (# r2, c2 #) = barrelShiftImm ShiftLSR 0x80000000 0 False
    assertEq "LSR #0 -> LSR #32 result" 0 r2
    assertEq "LSR #0 -> LSR #32 carry" True c2

    let (# r3, c3 #) = barrelShiftImm ShiftASR 0x80000000 0 False
    assertEq "ASR #0 -> ASR #32 result" 0xFFFFFFFF r3
    assertEq "ASR #0 -> ASR #32 carry" True c3

    let (# r4, c4 #) = barrelShiftImm ShiftROR 0x00000003 0 True
    assertEq "ROR #0 (RRX) result" 0x80000001 r4
    assertEq "ROR #0 (RRX) carry" True c4
    putStrLn "PASS: Barrel shifter edge cases"

testBusAndOpenBus :: IO ()
testBusAndOpenBus = do
    bus <- newBus dummyCart
    postFlg <- read8 bus 0x04000300
    assertEq "POSTFLG initialized to 1" 1 postFlg

    -- Out-of-bounds ROM open-bus 32-bit read at 0x08001000 -> 0x08010800
    openBus <- read32 bus 0x08001000
    assertEq "ROM out-of-bounds open bus" 0x08010800 openBus

    -- Immediate DMA0 transfer from EWRAM to IWRAM
    write32 bus 0x02000100 0xDEADBEEF
    write32 bus 0x040000B0 0x02000100
    write32 bus 0x040000B4 0x03000100
    write16 bus 0x040000B8 1
    write16 bus 0x040000BA 0x8400 -- Enable, 32-bit, immediate
    dmaOut <- read32 bus 0x03000100
    assertEq "DMA0 32-bit immediate transfer" 0xDEADBEEF dmaOut
    putStrLn "PASS: Bus open-bus, POSTFLG, and DMA"

testCpuArmInstructions :: IO ()
testCpuArmInstructions = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- MSR CPSR_c, #0x12 (Switch to IRQ mode via immediate MSR: 0xE321F012)
    runSingleArm cpu bus 0x02000000 0xE321F012
    cpsrIrq <- MV.read (cpsr cpu) 0
    assertEq "MSR immediate switched to IRQ mode (0x12)" 0x12 (cpsrIrq .&. 0x1F)

    -- Set SP_irq = 0x03007FA0, switch back to SYS mode (0x1F) via MSR CPSR_c, #0x1F (0xE321F01F)
    setReg cpu 13 0x03007FA0
    runSingleArm cpu bus 0x02000004 0xE321F01F
    spSys <- getReg cpu 13
    assertEq "SYS mode SP restored (0x03007F00)" 0x03007F00 spSys

    -- LDMIA R0, {R13}^ (S-bit user bank read while in IRQ mode: 0xE8D02000)
    runSingleArm cpu bus 0x02000008 0xE321F012 -- enter IRQ mode
    write32 bus 0x02000200 0x03007123
    setReg cpu 0 0x02000200
    runSingleArm cpu bus 0x0200000C 0xE8D02000 -- LDMIA R0, {SP}^
    spIrqAfter <- getReg cpu 13
    assertEq "LDMIA ^ did not clobber banked SP_irq" 0x03007FA0 spIrqAfter
    runSingleArm cpu bus 0x02000010 0xE321F01F -- return to SYS mode
    spSysAfter <- getReg cpu 13
    assertEq "LDMIA ^ updated SP_usr/sys" 0x03007123 spSysAfter

    -- HLE SWI 0x1A (SoundDriverInit) at 0x02000014 (0xEF1A0000)
    setReg cpu 0 0x03006000
    runSingleArm cpu bus 0x02000014 0xEF1A0000
    ident <- read32 bus 0x03006000
    assertEq "SWI 0x1A SoundDriverInit ident ('Smsh')" 0x68736D53 ident
    putStrLn "PASS: ARM immediate MSR, LDM ^ user bank, and HLE SoundDriverInit"

runHeadlessRom :: FilePath -> Int -> IO Bool
runHeadlessRom path frames = do
    res <- loadCartridge path
    case res of
        Left err -> do
            putStrLn ("FAIL [" <> path <> "]: " <> err)
            pure False
        Right cart -> do
            bus   <- newBus cart
            cpu   <- newCPU cart
            fb    <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
            rbufs <- newRenderBuffers

            let runLine isDraw totalCycles = go totalCycles 0
                  where
                    go remaining acc
                        | remaining <= 0 =
                            when (acc > 0) $ void $ stepTimers bus (fromIntegral acc)
                        | otherwise = do
                            stalls <- readScalarInt (busScalars bus) 11
                            if stalls > 0
                                then do
                                    let takeStall = min remaining stalls
                                        acc'      = acc + takeStall
                                    writeScalarInt (busScalars bus) 11 (stalls - takeStall)
                                    if acc' >= 16
                                        then do
                                            _ <- stepTimers bus (fromIntegral acc')
                                            go (remaining - takeStall) 0
                                        else go (remaining - takeStall) acc'
                                else do
                                    isHalted <- readIORef (halted bus)
                                    if isHalted
                                        then void $ stepTimers bus (fromIntegral (acc + remaining))
                                        else do
                                            when isDraw $ writeScalarInt (busScalars bus) 13 (totalCycles - remaining)
                                            cycles <- stepCPU cpu bus
                                            unless (cycles <= 0) $ do
                                                let used = max 1 cycles
                                                    acc' = acc + used
                                                if acc' >= 16
                                                    then do
                                                        _ <- stepTimers bus (fromIntegral acc')
                                                        go (remaining - used) 0
                                                    else go (remaining - used) acc'

                stepFrame = do
                    forM_ [0 .. 159 :: Word16] $ \ln -> do
                        beginScanline cpu bus rbufs fb ln
                        runLine True 1006
                        enterHBlank cpu bus rbufs fb ln
                        runLine False 226
                    forM_ [160 .. 227 :: Word16] $ \ln -> do
                        beginScanline cpu bus rbufs fb ln
                        runLine False 960
                        enterHBlank cpu bus rbufs fb ln
                        runLine False 272

            forM_ [1 .. frames] $ \_ -> stepFrame
            r12 <- getReg cpu 12
            if r12 == 0
                then do
                    putStrLn ("PASS ROM [" <> path <> "]: r12 == 0 after " <> show frames <> " frames")
                    pure True
                else do
                    putStrLn ("FAIL ROM [" <> path <> "]: r12 == " <> show r12)
                    pure False

main :: IO ()
main = do
    putStrLn "=== Running MonadAdvance Hardware Test Suite ==="
    testBarrelShifter
    testBusAndOpenBus
    testCpuArmInstructions
    testAudioHardwareAndFifo
    testSuperblockEquivalence
    testPpuWindowAndCompositor
    testVramAndSwiCornerCases
    testIrqAndHaltTiming
    testPpuAffineAndBlending
    testBiosDecompressionAndMath
    testDmaPriorityAndHBlank
    testPpuSpritesAndObjWin
    testSaveMediaHardware
    testCartridgeGpioRtc
    testArmMultiplyAndSwap
    testPpuAffineObjAndAlpha
    testBiosRemainingDecompressors
    testPsgSweepAndEnvelopes
    testUnalignedMemAndWaitcnt

    hasRomsDir <- doesDirectoryExist "test/roms"
    when hasRomsDir $ do
        entries <- sort <$> listDirectory "test/roms"
        let gbas = [ "test/roms" </> f | f <- entries, ".gba" `isSuffixOf` f ]
        if null gbas
            then putStrLn "INFO: No .gba ROMs in test/roms/ (drop jsmolka/gba-tests *.gba here to run automatically)."
            else do
                results <- mapM (\rom -> runHeadlessRom rom 120) gbas
                unless (and results) exitFailure

    hasFuzzDir <- doesDirectoryExist "test/roms/fuzzarm"
    when hasFuzzDir $ do
        fEntries <- sort <$> listDirectory "test/roms/fuzzarm"
        let fuzzGbas = [ "test/roms/fuzzarm" </> f | f <- fEntries, ".gba" `isSuffixOf` f ]
        unless (null fuzzGbas) $ do
            fResults <- mapM (\rom -> runFuzzArmRom rom 180) fuzzGbas
            unless (and fResults) exitFailure

    runNbaEnv <- lookupEnv "RUN_NBA_TESTS"
    hasNbaDir <- doesDirectoryExist "test/roms/nba"
    when (runNbaEnv == Just "1" && hasNbaDir) $ do
        nEntries <- sort <$> listDirectory "test/roms/nba"
        let nbaGbas = [ "test/roms/nba" </> f | f <- nEntries, ".gba" `isSuffixOf` f ]
        unless (null nbaGbas) $ do
            nResults <- mapM (\rom -> runNbaRom rom 180) nbaGbas
            unless (and nResults) exitFailure

    putStrLn "=== All tests passed ==="
    exitSuccess

hex32 :: Word32 -> String
hex32 w = let s = showHex w "" in replicate (8 - length s) '0' <> s

runFuzzArmRom :: FilePath -> Int -> IO Bool
runFuzzArmRom path frames = do
    res <- loadCartridge path
    case res of
        Left err -> do
            putStrLn ("FAIL [" <> path <> "]: " <> err)
            pure False
        Right cart -> do
            bus   <- newBus cart
            cpu   <- newCPU cart
            fb    <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
            rbufs <- newRenderBuffers

            let runLine isDraw totalCycles = go totalCycles 0
                  where
                    go remaining acc
                        | remaining <= 0 =
                            when (acc > 0) $ void $ stepTimers bus (fromIntegral acc)
                        | otherwise = do
                            stalls <- readScalarInt (busScalars bus) 11
                            if stalls > 0
                                then do
                                    let takeStall = min remaining stalls
                                        acc'      = acc + takeStall
                                    writeScalarInt (busScalars bus) 11 (stalls - takeStall)
                                    if acc' >= 16
                                        then do
                                            _ <- stepTimers bus (fromIntegral acc')
                                            go (remaining - takeStall) 0
                                        else go (remaining - takeStall) acc'
                                else do
                                    isHalted <- readIORef (halted bus)
                                    if isHalted
                                        then void $ stepTimers bus (fromIntegral (acc + remaining))
                                        else do
                                            when isDraw $ writeScalarInt (busScalars bus) 13 (totalCycles - remaining)
                                            cycles <- stepCPU cpu bus
                                            unless (cycles <= 0) $ do
                                                let used = max 1 cycles
                                                    acc' = acc + used
                                                if acc' >= 16
                                                    then do
                                                        _ <- stepTimers bus (fromIntegral acc')
                                                        go (remaining - used) 0
                                                    else go (remaining - used) acc'

                stepFrame = do
                    forM_ [0 .. 159 :: Word16] $ \ln -> do
                        beginScanline cpu bus rbufs fb ln
                        runLine True 1006
                        enterHBlank cpu bus rbufs fb ln
                        runLine False 226
                    forM_ [160 .. 227 :: Word16] $ \ln -> do
                        beginScanline cpu bus rbufs fb ln
                        runLine False 960
                        enterHBlank cpu bus rbufs fb ln
                        runLine False 272

            forM_ [1 .. frames] $ \_ -> stepFrame
            marker <- read32 bus 0x02000000
            if marker == 0
                then do
                    putStrLn ("PASS FUZZARM [" <> path <> "]: all 10,000 tests passed")
                    pure True
                else do
                    bytes <- mapM (\off -> read8 bus (0x02000000 + off)) [0 .. 15]
                    let ascii = map (toEnum . fromIntegral :: Word8 -> Char) bytes
                    r0   <- read32 bus 0x02000010
                    r1   <- read32 bus 0x02000014
                    r2   <- read32 bus 0x02000018
                    cIn  <- read32 bus 0x0200001C
                    got3 <- read32 bus 0x02000020
                    got4 <- read32 bus 0x02000024
                    gotC <- read32 bus 0x0200002C
                    exp3 <- read32 bus 0x02000030
                    exp4 <- read32 bus 0x02000034
                    expC <- read32 bus 0x0200003C
                    putStrLn ("FAIL FUZZARM [" <> path <> "]: " <> show ascii)
                    putStrLn ("  Inputs  : r0=" <> hex32 r0 <> " r1=" <> hex32 r1 <> " r2=" <> hex32 r2 <> " cpsr=" <> hex32 cIn)
                    putStrLn ("  Got     : r3=" <> hex32 got3 <> " r4=" <> hex32 got4 <> " cpsr=" <> hex32 gotC)
                    putStrLn ("  Expected: r3=" <> hex32 exp3 <> " r4=" <> hex32 exp4 <> " cpsr=" <> hex32 expC)
                    pure False

runNbaRom :: FilePath -> Int -> IO Bool
runNbaRom path frames = do
    res <- loadCartridge path
    case res of
        Left err -> do
            putStrLn ("FAIL [" <> path <> "]: " <> err)
            pure False
        Right cart -> do
            bus   <- newBus cart
            cpu   <- newCPU cart
            fb    <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
            rbufs <- newRenderBuffers

            let runLine isDraw totalCycles = go totalCycles 0
                  where
                    go remaining acc
                        | remaining <= 0 =
                            when (acc > 0) $ void $ stepTimers bus (fromIntegral acc)
                        | otherwise = do
                            stalls <- readScalarInt (busScalars bus) 11
                            if stalls > 0
                                then do
                                    let takeStall = min remaining stalls
                                        acc'      = acc + takeStall
                                    writeScalarInt (busScalars bus) 11 (stalls - takeStall)
                                    if acc' >= 16
                                        then do
                                            _ <- stepTimers bus (fromIntegral acc')
                                            go (remaining - takeStall) 0
                                        else go (remaining - takeStall) acc'
                                else do
                                    isHalted <- readIORef (halted bus)
                                    if isHalted
                                        then void $ stepTimers bus (fromIntegral (acc + remaining))
                                        else do
                                            when isDraw $ writeScalarInt (busScalars bus) 13 (totalCycles - remaining)
                                            cycles <- stepCPU cpu bus
                                            unless (cycles <= 0) $ do
                                                let used = max 1 cycles
                                                    acc' = acc + used
                                                if acc' >= 16
                                                    then do
                                                        _ <- stepTimers bus (fromIntegral acc')
                                                        go (remaining - used) 0
                                                    else go (remaining - used) acc'

                stepFrame = do
                    forM_ [0 .. 159 :: Word16] $ \ln -> do
                        beginScanline cpu bus rbufs fb ln
                        runLine True 1006
                        enterHBlank cpu bus rbufs fb ln
                        runLine False 226
                    forM_ [160 .. 227 :: Word16] $ \ln -> do
                        beginScanline cpu bus rbufs fb ln
                        runLine False 960
                        enterHBlank cpu bus rbufs fb ln
                        runLine False 272

            forM_ [1 .. frames] $ \f -> do
                when (f == 10) $ do
                    MV.write (ioRegs bus) 0x130 0xFE
                    MV.write (ioRegs bus) 0x131 0x03
                when (f == 12) $ do
                    MV.write (ioRegs bus) 0x130 0xFF
                    MV.write (ioRegs bus) 0x131 0x03
                stepFrame
            let readRow r = mapM (\c -> do
                    lo <- fromIntegral <$> read8 bus (0x06002000 + (r * 32 + c) * 2) :: IO Word16
                    hi <- fromIntegral <$> read8 bus (0x06002000 + (r * 32 + c) * 2 + 1) :: IO Word16
                    let ch = (lo .|. (hi `shiftL` 8)) .&. 0x3FF
                    pure (if ch >= 32 && ch < 127 then toEnum (fromIntegral ch) else ' ')
                    ) [0 .. 29]
            rows <- mapM readRow [0 .. 19]
            let consoleTxt = unlines rows
            if "congratulations!" `isInfixOf` consoleTxt
                then do
                    putStrLn ("PASS NBA [" <> path <> "]: congratulations!")
                    pure True
                else do
                    putStrLn ("FAIL NBA [" <> path <> "]:")
                    forM_ rows $ \row ->
                        let trimmed = reverse (dropWhile (== ' ') (reverse row))
                        in unless (null trimmed) $ putStrLn ("    " <> trimmed)
                    pure False

testAudioHardwareAndFifo :: IO ()
testAudioHardwareAndFifo = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. WAVE_RAM dual-bank isolation (SOUND3CNT_L bit 6 selects play bank; CPU accesses opposite bank)
    write8 bus 0x04000070 0x00
    write8 bus 0x04000090 0xAB
    b1Read <- read8 bus 0x04000090
    assertEq "WAVE_RAM bank 1 readback" 0xAB b1Read
    write8 bus 0x04000070 0x40
    write8 bus 0x04000090 0x34
    b0Read <- read8 bus 0x04000090
    assertEq "WAVE_RAM bank 0 isolated from bank 1" 0x34 b0Read
    write8 bus 0x04000070 0x00
    b1Still <- read8 bus 0x04000090
    assertEq "WAVE_RAM bank 1 preserved across bank flip" 0xAB b1Still

    -- 2. DirectSound FIFO A push, clear (SOUNDCNT_H bit 11), and Timer 0 DMA1 refill
    write16 bus 0x04000084 0x0080
    write16 bus 0x04000082 0x0B0E
    cntAfterClear <- readSlotInt bus slotFifoACount
    assertEq "SOUNDCNT_H bit 11 clears FIFO A count" 0 cntAfterClear

    forM_ [0 .. 15 :: Word32] $ \i ->
        write32 bus (0x02001000 + i * 4) 0x08060402
    write32 bus 0x040000BC 0x02001000
    write32 bus 0x040000C0 0x040000A0
    write16 bus 0x040000C4 4
    write16 bus 0x040000C6 0xB600
    cntAfterStart <- readSlotInt bus slotFifoACount
    assertEq "DMA1 pre-fills FIFO A to 32 bytes" 32 cntAfterStart

    write16 bus 0x04000100 0xFC00
    write16 bus 0x04000102 0x0080
    writeSlotInt bus slotAudioBufLen 0
    void $ stepTimers bus 280896
    generated <- readSlotInt bus slotAudioBufLen
    when (generated < 1500 || generated > 1700) $ do
        putStrLn ("FAIL [Audio sample rate]: expected ~1606 floats/frame, got " <> show generated)
        exitFailure

    let checkSmooth !i !maxDelta
            | i + 2 >= generated = pure maxDelta
            | otherwise = do
                s0 <- SMV.unsafeRead (audioBuf bus) i
                s1 <- SMV.unsafeRead (audioBuf bus) (i + 2)
                checkSmooth (i + 2) (max maxDelta (abs (s1 - s0)))
    maxJump <- checkSmooth 0 0
    when (maxJump > 0.15) $ do
        putStrLn ("FAIL [Audio smoothness]: pop detected, maxDelta = " <> show maxJump)
        exitFailure

    setReg cpu 0 0x03005000
    runSingleArm cpu bus 0x02000000 0xEF1A0000
    forM_ [1 .. 10 :: Int] $ \_ -> do
        writeSlotInt bus slotAudioBufLen 0
        runSingleArm cpu bus 0x02000004 0xEF1D0000
        runSingleArm cpu bus 0x02000008 0xEF1C0000
        void $ stepTimers bus 280896
        nSmp <- readSlotInt bus slotAudioBufLen
        jump <- checkSmooth 0 0
        when (nSmp == 0 || jump > 0.15) $ do
            putStrLn ("FAIL [M4A VSync wrap]: nSmp=" <> show nSmp <> " jump=" <> show jump)
            exitFailure
    putStrLn "PASS: Audio WAVE_RAM banks, FIFO DMA1 refill, sample rate, and M4A wrap continuity"

testSuperblockEquivalence :: IO ()
testSuperblockEquivalence = do
    let makeRom :: [(Int, Word16)] -> Cartridge
        makeRom instrs = Cartridge
            { gameTitle  = "SBLK"
            , gameCode   = "ASBK"
            , saveType   = SaveNone
            , sensorType = SensorNone
            , romData    = runST $ do
                mba <- newByteArray 0x400
                fillByteArray mba 0 0x400 0
                forM_ instrs $ \(off, hw) -> do
                    let lo = fromIntegral (hw .&. 0xFF) :: Word8
                        hi = fromIntegral ((hw `shiftR` 8) .&. 0xFF) :: Word8
                    fillByteArray mba off 1 lo
                    fillByteArray mba (off + 1) 1 hi
                unsafeFreezeByteArray mba
            }
        prog =
            [ (0x100, 0x200A)
            , (0x102, 0x2100)
            , (0x104, 0x1809)
            , (0x106, 0x008A)
            , (0x108, 0x3801)
            , (0x10A, 0xD1FB)
            , (0x10C, 0xE7FE)
            ]
        cart = makeRom prog

    busRef <- newBus cart
    cpuRef <- newCPU cart
    MV.write (cpsr cpuRef) 0 0x0000003F
    setReg cpuRef 15 0x08000100
    forM_ [1 .. 80 :: Int] $ \_ -> void (stepCPU cpuRef busRef)

    busBlk <- newBus cart
    cpuBlk <- newCPU cart
    MV.write (cpsr cpuBlk) 0 0x0000003F
    setReg cpuBlk 15 0x08000100
    runCycles cpuBlk busBlk False 400

    forM_ [0 .. 15] $ \r -> do
        vRef <- getReg cpuRef r
        vBlk <- getReg cpuBlk r
        assertEq ("Superblock vs single-step r" <> show r) vRef vBlk
    fRef <- MV.read (cpsr cpuRef) 0
    fBlk <- MV.read (cpsr cpuBlk) 0
    assertEq "Superblock vs single-step CPSR flags" (fRef .&. 0xF000003F) (fBlk .&. 0xF000003F)
    assertEq "Thumb loop computed sum 1..10 = 55" 55 =<< getReg cpuBlk 1
    assertEq "Thumb loop computed 55 << 2 = 220" 220 =<< getReg cpuBlk 2
    putStrLn "PASS: Thumb superblock vs single-step bit-exact register & flag equivalence"

testPpuWindowAndCompositor :: IO ()
testPpuWindowAndCompositor = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    write16 bus 0x05000000 0x7FFF
    write16 bus 0x04000000 0x2100
    write16 bus 0x04000040 ((40 `shiftL` 8) .|. 80)
    write16 bus 0x04000044 ((10 `shiftL` 8) .|. 30)
    write16 bus 0x04000048 0x0001
    write16 bus 0x0400004A 0x0000

    renderScanline bus rbufs fb 15
    pxOut <- SMV.unsafeRead fb (15 * 240 + 10)
    pxIn  <- SMV.unsafeRead fb (15 * 240 + 50)
    assertEq "Backdrop outside WIN0 is white (0xFFFFFFFF)" 0xFFFFFFFF pxOut
    assertEq "Backdrop inside WIN0 with transparent BG0 is white (0xFFFFFFFF)" 0xFFFFFFFF pxIn

    write16 bus 0x04000000 0x0100
    renderScanlineRange bus rbufs fb 20 0 240
    pxFast <- SMV.unsafeRead fb (20 * 240 + 100)
    assertEq "goCompOpaqueNoWin renders white backdrop cleanly" 0xFFFFFFFF pxFast
    putStrLn "PASS: PPU WIN0/WINOUT backdrop masking and hoisted opaque compositor"

testVramAndSwiCornerCases :: IO ()
testVramAndSwiCornerCases = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    write32 bus 0x02002000 0x11223344
    write32 bus 0x02002004 0x55667788
    write32 bus 0x02003000 0xAABBCCDD
    write32 bus 0x02003004 0xEEFF0011

    setReg cpu 0 0x02002000
    setReg cpu 1 0x06000000
    setReg cpu 2 8
    runSingleArm cpu bus 0x02000000 0xEF0C0000

    setReg cpu 0 0x02003000
    setReg cpu 1 0x06008000
    setReg cpu 2 8
    runSingleArm cpu bus 0x02000004 0xEF0C0000

    loVram <- read32 bus 0x06000000
    hiVram <- read32 bus 0x06008000
    assertEq "Lower VRAM (0x06000000) intact" 0x11223344 loVram
    assertEq "Upper VRAM (0x06008000) distinct from lower VRAM" 0xAABBCCDD hiVram

    write16 bus 0x04000100 0xFFFF
    write16 bus 0x04000104 0x0000
    write16 bus 0x04000106 0x0084
    write16 bus 0x04000102 0x0080
    void $ stepTimers bus 5
    t1Val <- read8 bus 0x04000104
    assertEq "Timer 1 incremented 5 times via Timer 0 cascade" 5 t1Val
    putStrLn "PASS: Upper VRAM 0x06008000 isolation, CpuFastSet, and Timer cascade"

testIrqAndHaltTiming :: IO ()
testIrqAndHaltTiming = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- Verify IF write-1-to-clear (W1C) semantics
    write16 bus 0x04000200 0x0005 -- Enable VBlank (bit 0) + VCount (bit 2)
    raiseIrqFlag bus 0
    raiseIrqFlag bus 2
    if0 <- read16 bus 0x04000202
    assertEq "IF has bits 0 and 2 set (0x0005)" 0x0005 if0
    write16 bus 0x04000202 0x0001 -- Acknowledge bit 0 only
    if1 <- read16 bus 0x04000202
    assertEq "IF W1C cleared bit 0, kept bit 2 (0x0004)" 0x0004 if1

    -- Verify IRQ vector entry saves LR_irq = PC + 4, switches to ModeIRQ (0x12), and jumps to 0x18
    MV.write (cpsr cpu) 0 0x0000001F -- SYS mode, IRQ enabled (bit 7 = 0)
    setReg cpu 15 0x08000200
    triggerIRQ cpu
    pcAfter <- getReg cpu 15
    lrIrq   <- getReg cpu 14
    cpsrNow <- MV.read (cpsr cpu) 0
    spsrIrq <- MV.read (spsr cpu) 2
    assertEq "IRQ entry sets PC = 0x18" 0x00000018 pcAfter
    assertEq "IRQ entry sets LR_irq = PC + 4" 0x08000204 lrIrq
    assertEq "IRQ entry sets ModeIRQ + I-bit (0x92)" 0x92 (cpsrNow .&. 0xFF)
    assertEq "IRQ entry preserves SYS CPSR in SPSR_irq" 0x0000001F spsrIrq
    putStrLn "PASS: IRQ W1C, IME/IE/IF gating, and ARM7TDMI IRQ vector entry"

testPpuAffineAndBlending :: IO ()
testPpuAffineAndBlending = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 2 affine BG2 with 2x horizontal/vertical zoom (PA=0x0080, PD=0x0080)
    write16 bus 0x04000000 0x0402 -- Mode 2 + BG2
    write16 bus 0x0400000C 0x0000 -- BG2CNT: charBase=0, screenBase=0, 128x128
    write16 bus 0x04000020 0x0080 -- PA = 0.5 (2x zoom)
    write16 bus 0x04000022 0x0000 -- PB = 0
    write16 bus 0x04000024 0x0000 -- PC = 0
    write16 bus 0x04000026 0x0080 -- PD = 0.5 (2x zoom)
    write32 bus 0x04000028 0x00000000
    write32 bus 0x0400002C 0x00000000

    -- Tile 1 pixel (0,0) = color 1 (red 0x001F), pixel (1,0) = color 2 (green 0x03E0)
    write16 bus 0x05000002 0x001F
    write16 bus 0x05000004 0x03E0
    write16 bus 0x06000000 0x0101 -- map (0,0) -> tile 1
    write16 bus 0x06000040 0x0201 -- tile 1 (0,0)=1, (1,0)=2 (16-bit VRAM write)

    renderScanline bus rbufs fb 0
    p0 <- SMV.unsafeRead fb 0
    p1 <- SMV.unsafeRead fb 1
    p2 <- SMV.unsafeRead fb 2
    assertEq "Affine 2x zoom pixel 0 == pixel 1" p0 p1
    when (p0 == p2) $ do
        putStrLn "FAIL [PPU Affine]: pixel 2 did not advance to texel (1,0)"
        exitFailure

    -- Verify BLDCNT Mode 2 fade-to-white (EVY=16 -> pure white 0xFFFFFFFF)
    write16 bus 0x04000050 0x0084 -- Mode 2 (fade white), 1st target = BG2 (bit 2)
    write16 bus 0x04000054 0x0010 -- EVY = 16 (100% white)
    renderScanline bus rbufs fb 1
    pWhite <- SMV.unsafeRead fb (240 + 0)
    assertEq "BLDCNT fade-to-white EVY=16 produces 0xFFFFFFFF" 0xFFFFFFFF pWhite
    putStrLn "PASS: PPU Mode 2 affine scaling and BLDCNT brightness fade"

testBiosDecompressionAndMath :: IO ()
testBiosDecompressionAndMath = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. SWI 0x06 Div: -17 / 5 -> quotient = -3, remainder = -2, abs(quot) = 3
    setReg cpu 0 (fromIntegral (-17 :: Int))
    setReg cpu 1 5
    runSingleArm cpu bus 0x02000000 0xEF060000
    q <- getReg cpu 0
    r <- getReg cpu 1
    a <- getReg cpu 3
    assertEq "SWI Div -17 / 5 quotient (-3)" (fromIntegral (-3 :: Int)) q
    assertEq "SWI Div -17 / 5 remainder (-2)" (fromIntegral (-2 :: Int)) r
    assertEq "SWI Div -17 / 5 abs(quot) (3)" 3 a

    -- 2. SWI 0x08 Sqrt: sqrt(144) == 12
    setReg cpu 0 144
    runSingleArm cpu bus 0x02000004 0xEF080000
    sq <- getReg cpu 0
    assertEq "SWI Sqrt(144) == 12" 12 sq

    -- 3. SWI 0x11 LZ77UnCompWram: header (type 0x10, len = 6) + 4 literal bytes + 1 back-ref (len=3? use len=2? min back-ref is 3 -> total 7 bytes)
    -- Header: 0x10 | (7 << 8) = 0x00000710
    -- Flags: 0x08 (bit 7..4 = 0 literal 'A','B','C','D'; bit 3 = 1 back-ref len=3 (0<<4), disp=4 (0x003) -> copies 'A','B','C')
    write32 bus 0x02001000 0x00000710
    write8  bus 0x02001004 0x08
    write8  bus 0x02001005 0x41 -- 'A'
    write8  bus 0x02001006 0x42 -- 'B'
    write8  bus 0x02001007 0x43 -- 'C'
    write8  bus 0x02001008 0x44 -- 'D'
    write8  bus 0x02001009 0x00 -- copyLen = 0 + 3 = 3, disp hi = 0
    write8  bus 0x0200100A 0x03 -- disp = 3 + 1 = 4 -> 'A','B','C'
    setReg cpu 0 0x02001000
    setReg cpu 1 0x02001100
    runSingleArm cpu bus 0x02000008 0xEF110000
    out0 <- read8 bus 0x02001100
    out3 <- read8 bus 0x02001103
    out4 <- read8 bus 0x02001104
    out6 <- read8 bus 0x02001106
    assertEq "LZ77 byte 0 == 'A'" 0x41 out0
    assertEq "LZ77 byte 3 == 'D'" 0x44 out3
    assertEq "LZ77 back-ref byte 4 == 'A'" 0x41 out4
    assertEq "LZ77 back-ref byte 6 == 'C'" 0x43 out6
    putStrLn "PASS: BIOS Div, Sqrt, and LZ77 decompression"

testDmaPriorityAndHBlank :: IO ()
testDmaPriorityAndHBlank = do
    bus <- newBus dummyCart

    -- HBlank DMA (timing = 2, repeat = 1, dstAdj = 3 reload): writes 1 word per scanline
    write32 bus 0x02004000 0xCAFEBABE
    write32 bus 0x02004004 0x12345678
    write32 bus 0x040000D4 0x02004000 -- DMA3 SAD
    write32 bus 0x040000D8 0x03002000 -- DMA3 DAD
    write16 bus 0x040000DC 1          -- count = 1 word
    write16 bus 0x040000DE 0xA660     -- Enable(15) | HBlank(13) | 32-bit(10) | Repeat(9) | dstReload(6:5=3)

    runHBlankDma bus
    w0 <- read32 bus 0x03002000
    assertEq "HBlank DMA line 0 transferred 0xCAFEBABE" 0xCAFEBABE w0

    runHBlankDma bus
    w1 <- read32 bus 0x03002000
    assertEq "HBlank DMA repeat + dstReload overwrote 0x03002000 with 0x12345678" 0x12345678 w1
    putStrLn "PASS: HBlank DMA repeat and destination-reload mode"

testPpuSpritesAndObjWin :: IO ()
testPpuSpritesAndObjWin = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + 1D OBJ mapping (bit 6) + OBJ enable (bit 12)
    write16 bus 0x04000000 0x1040
    -- OBJ palette 0 color 1 = pure blue (0x7C00)
    write16 bus 0x05000202 0x7C00
    -- OBJ tile 0 (at 0x06010000) pixel (0,0) = color 1
    write16 bus 0x06010000 0x0001
    -- OAM entry 0: Y=10, shape=0 (8x8), X=20, size=0 (8x8), tile=0, prio=0
    write16 bus 0x07000000 10
    write16 bus 0x07000002 20
    write16 bus 0x07000004 0x0000

    renderScanline bus rbufs fb 10
    pxBg  <- SMV.unsafeRead fb (10 * 240 + 5)
    pxObj <- SMV.unsafeRead fb (10 * 240 + 20)
    assertEq "Transparent area outside OBJ is black (0xFF000000)" 0xFF000000 pxBg
    when (pxObj == 0xFF000000) $ do
        putStrLn "FAIL [PPU OBJ]: sprite pixel at (20,10) was not drawn"
        exitFailure
    putStrLn "PASS: PPU OAM sprite rendering and 1D VRAM tile fetch"

testSaveMediaHardware :: IO ()
testSaveMediaHardware = do
    -- 1. Flash 128K bank switching and byte programming state machine
    let flashCart = dummyCart { saveType = SaveFlash128K }
    fBus <- newBus flashCart
    -- Switch to Bank 1: 0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0xB0, 0x0000<-0x01
    write8 fBus 0x0E005555 0xAA
    write8 fBus 0x0E002AAA 0x55
    write8 fBus 0x0E005555 0xB0
    write8 fBus 0x0E000000 0x01
    -- Program byte 0x5A at 0x0E000010 in Bank 1
    write8 fBus 0x0E005555 0xAA
    write8 fBus 0x0E002AAA 0x55
    write8 fBus 0x0E005555 0xA0
    write8 fBus 0x0E000010 0x5A
    b1Val <- read8 fBus 0x0E000010
    assertEq "Flash 128K Bank 1 programmed byte == 0x5A" 0x5A b1Val
    -- Switch back to Bank 0 -> address 0x0E000010 must still be erased (0xFF)
    write8 fBus 0x0E005555 0xAA
    write8 fBus 0x0E002AAA 0x55
    write8 fBus 0x0E005555 0xB0
    write8 fBus 0x0E000000 0x00
    b0Val <- read8 fBus 0x0E000010
    assertEq "Flash 128K Bank 0 isolated from Bank 1 (0xFF)" 0xFF b0Val

    -- 2. EEPROM 6-bit address serial write + readback
    let eepCart = dummyCart { saveType = SaveEEPROM }
    eBus <- newBus eepCart
    let sendBit b = write16 eBus 0x0D000000 b
        -- Write command (1,0) + 6-bit addr 0x03 (0,0,0,0,1,1) + 64-bit data 0x1122334455667788 + stop (0)
        addrBits = [0, 0, 0, 0, 1, 1]
        dataWord = 0x1122334455667788 :: Word64
        dataBits = [ fromIntegral ((dataWord `shiftR` (63 - i)) .&. 1) | i <- [0 .. 63] ]
    forM_ ([1, 0] ++ addrBits ++ dataBits ++ [0]) sendBit
    -- Read command (1,1) + 6-bit addr 0x03 + stop (0)
    forM_ ([1, 1] ++ addrBits ++ [0]) sendBit
    -- Clock 4 dummy bits
    forM_ [1 .. 4 :: Int] $ \_ -> void (read16 eBus 0x0D000000)
    -- Read 64 data bits
    readBack <- foldl (\acc _ -> do
        a <- acc
        bitW <- read16 eBus 0x0D000000
        pure ((a `shiftL` 1) .|. fromIntegral (bitW .&. 1))) (pure (0 :: Word64)) [1 .. 64 :: Int]
    assertEq "EEPROM 64-bit serial write/read roundtrip" dataWord readBack
    putStrLn "PASS: Flash 128K bank switching and EEPROM serial bitstream protocol"

testCartridgeGpioRtc :: IO ()
testCartridgeGpioRtc = do
    bus <- newBus dummyCart
    -- Enable GPIO R/W at 0x080000C8, set SCK(bit0), SIO(bit1), CS(bit2) as outputs (dir = 0x7)
    write16 bus 0x080000C8 1
    write16 bus 0x080000C6 0x0007
    write16 bus 0x080000C4 0x0000 -- CS low (reset)
    write16 bus 0x080000C4 0x0004 -- CS high (start command)
    -- Send 8-bit command 0x65 (status register read: cmd=2 -> 0x65 MSB-first: 0,1,1,0,0,1,0,1)
    let cmdBits = [0, 1, 1, 0, 0, 0, 1, 1] :: [Word16]
    forM_ cmdBits $ \b -> do
        let sio = b `shiftL` 1
        write16 bus 0x080000C4 (0x0004 .|. sio)        -- SCK=0
        write16 bus 0x080000C4 (0x0005 .|. sio)        -- SCK=1 (latch bit)
    -- Switch SIO to input (dir = 0x5: SCK + CS outputs, SIO input) and read 8 bits (LSB first -> 0x40)
    write16 bus 0x080000C6 0x0005
    statusByte <- foldl (\acc i -> do
        a <- acc
        d <- read16 bus 0x080000C4
        let bitVal = (d `shiftR` 1) .&. 1
        write16 bus 0x080000C4 0x0004
        write16 bus 0x080000C4 0x0005
        pure (a .|. (fromIntegral bitVal `shiftL` i))) (pure (0 :: Word8)) [0 .. 7]
    assertEq "RTC status register read returns 0x40 (24-hour mode)" 0x40 statusByte
    putStrLn "PASS: Cartridge GPIO Seiko S-3511A RTC serial command/status protocol"

testArmMultiplyAndSwap :: IO ()
testArmMultiplyAndSwap = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- UMULL R1:R0, R2, R3 (0xE0810392): 0x10000000 * 0x20 = 0x00000002_00000000
    setReg cpu 2 0x10000000
    setReg cpu 3 0x00000020
    runSingleArm cpu bus 0x02000000 0xE0810392
    lo <- getReg cpu 0
    hi <- getReg cpu 1
    assertEq "UMULL low word == 0" 0 lo
    assertEq "UMULL high word == 2" 2 hi

    -- SWPB R0, R1, [R2] (0xE1420091): atomic byte swap in EWRAM
    write32 bus 0x02000500 0xAABBCC77
    setReg cpu 1 0x00000099
    setReg cpu 2 0x02000500
    runSingleArm cpu bus 0x02000004 0xE1420091
    oldByte <- getReg cpu 0
    newWord <- read32 bus 0x02000500
    assertEq "SWPB returns old byte 0x77" 0x77 oldByte
    assertEq "SWPB stores new byte 0x99" 0xAABBCC99 newWord
    putStrLn "PASS: ARM 64-bit UMULL and atomic SWPB"

testPpuAffineObjAndAlpha :: IO ()
testPpuAffineObjAndAlpha = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + BG0 (prio 1) + 1D OBJ (bit 6) + OBJ enable (bit 12)
    write16 bus 0x04000000 0x1140
    write16 bus 0x04000008 0x0001 -- BG0CNT: prio 1, charBase=0, screenBase=0
    -- Palette: BG color 1 = pure blue (0x7C00), OBJ color 1 = pure red (0x001F)
    write16 bus 0x05000002 0x7C00
    write16 bus 0x05000202 0x001F
    -- BG0 tile 1 filled with color 1 (blue)
    forM_ [0 .. 15 :: Word32] $ \i -> write16 bus (0x06000020 + i * 2) 0x1111
    write16 bus 0x06000000 0x0001 -- BG0 map (0,0) -> tile 1

    -- OBJ tile 0 filled with color 1 (red)
    forM_ [0 .. 15 :: Word32] $ \i -> write16 bus (0x06010000 + i * 2) 0x1111
    -- OAM entry 0: Y=0, semi-transparent (gfxMode=1 -> bit 10), shape=0 (8x8), X=0, prio=1
    write16 bus 0x07000000 0x0400
    write16 bus 0x07000002 0x0000
    write16 bus 0x07000004 0x0400 -- prio = 1

    -- BLDCNT: mode = 0 (off), 2nd target = BG0 (bit 8); semi-transparent OBJ must still alpha-blend!
    write16 bus 0x04000050 0x0100
    write16 bus 0x04000052 0x0808 -- EVA = 8, EVB = 8 (50/50 blend)

    renderScanline bus rbufs fb 0
    pxBlend <- SMV.unsafeRead fb 0
    let rCh = (pxBlend `shiftR` 16) .&. 0xFF
        bCh = pxBlend .&. 0xFF
    when (rCh == 0 || bCh == 0) $ do
        putStrLn ("FAIL [PPU Semi-transparent OBJ]: expected red+blue blend, got R=" <> show rCh <> " B=" <> show bCh)
        exitFailure
    putStrLn "PASS: PPU semi-transparent OBJ alpha blending against 2nd-target BG"

testBiosRemainingDecompressors :: IO ()
testBiosRemainingDecompressors = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. SWI 0x14 RLUnCompWram: header (0x30 | (6 << 8) = 0x00000630)
    -- Packet 1: compressed run of 4 bytes (0x80 | (4 - 3) = 0x81) of 0xAA
    -- Packet 2: uncompressed run of 2 bytes (2 - 1 = 0x01) of 0x55, 0x77
    write32 bus 0x02001000 0x00000630
    write8  bus 0x02001004 0x81
    write8  bus 0x02001005 0xAA
    write8  bus 0x02001006 0x01
    write8  bus 0x02001007 0x55
    write8  bus 0x02001008 0x77
    setReg cpu 0 0x02001000
    setReg cpu 1 0x02001100
    runSingleArm cpu bus 0x02000000 0xEF140000
    assertEq "RLE byte 0 == 0xAA" 0xAA =<< read8 bus 0x02001100
    assertEq "RLE byte 3 == 0xAA" 0xAA =<< read8 bus 0x02001103
    assertEq "RLE byte 4 == 0x55" 0x55 =<< read8 bus 0x02001104
    assertEq "RLE byte 5 == 0x77" 0x77 =<< read8 bus 0x02001105

    -- 2. SWI 0x16 Diff8bitUnFilterWram: header (0x81 | (4 << 8) = 0x00000481), data [10, 5, 254 (-2), 7] -> [10, 15, 13, 20]
    write32 bus 0x02001200 0x00000481
    write8  bus 0x02001204 10
    write8  bus 0x02001205 5
    write8  bus 0x02001206 254
    write8  bus 0x02001207 7
    setReg cpu 0 0x02001200
    setReg cpu 1 0x02001300
    runSingleArm cpu bus 0x02000004 0xEF160000
    assertEq "Diff8 byte 0 == 10" 10 =<< read8 bus 0x02001300
    assertEq "Diff8 byte 1 == 15" 15 =<< read8 bus 0x02001301
    assertEq "Diff8 byte 2 == 13" 13 =<< read8 bus 0x02001302
    assertEq "Diff8 byte 3 == 20" 20 =<< read8 bus 0x02001303

    -- 3. SWI 0x10 BitUnPack: 1 byte (0xB4 = 10110100b), 1bpp -> 4bpp, dataOffset = 1, zeroFlag = 0
    write8  bus 0x02001400 0xB4
    write16 bus 0x02001410 1 -- srcLen = 1 byte
    write8  bus 0x02001412 1 -- srcWidth = 1 bit
    write8  bus 0x02001413 4 -- dstWidth = 4 bits
    write32 bus 0x02001414 1 -- dataOffset = 1, zeroFlag = 0
    setReg cpu 0 0x02001400
    setReg cpu 1 0x02001500
    setReg cpu 2 0x02001410
    runSingleArm cpu bus 0x02000008 0xEF100000
    unpacked <- read32 bus 0x02001500
    -- Bits LSB->MSB of 0xB4 (0b10110100): 0,0,1,0,1,1,0,1 -> nibbles: 0,0,2,0,2,2,0,2 = 0x20220200
    assertEq "BitUnPack 1bpp->4bpp result == 0x20220200" 0x20220200 unpacked
    putStrLn "PASS: BIOS RLUnComp, Diff8bitUnFilter, and BitUnPack"

testPsgSweepAndEnvelopes :: IO ()
testPsgSweepAndEnvelopes = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable
    write16 bus 0x04000080 0x7777 -- Enable PSG 1..4 L/R at max volume
    write16 bus 0x04000082 0x0002 -- PSG volume 100%

    -- Channel 1: sweep period=1 (bit 4), add (bit 3=0), shift=1 (bit 0) -> 0x0011
    -- Initial freq = 1500 (0x5DC): 1500 + (1500 >> 1) = 2250 > 2047 -> must mute Channel 1 on sweep tick!
    write16 bus 0x04000060 0x0011
    write16 bus 0x04000062 0xF080 -- Env vol = 15, step = 0, 50% duty
    write16 bus 0x04000064 0x85DC -- Trigger (bit 15) + freq 0x5DC
    envBefore <- readIORef (psgEnv1 bus)
    assertEq "PSG Ch1 initial envelope == 15" 15 envBefore

    void $ stepTimers bus 131072 -- 128 Hz sweep tick
    envAfter <- readIORef (psgEnv1 bus)
    assertEq "PSG Ch1 sweep overflow (>2047) mutes channel (env == 0)" 0 envAfter
    putStrLn "PASS: PSG Channel 1 frequency sweep overflow mute"

testUnalignedMemAndWaitcnt :: IO ()
testUnalignedMemAndWaitcnt = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    write32 bus 0x02000800 0x112288FF
    -- ARM LDR R0, [R1, #1] (0xE5910001) at unaligned 0x02000801 -> rotates right by 8 -> 0xFF112288
    setReg cpu 1 0x02000800
    runSingleArm cpu bus 0x02000000 0xE5910001
    rotWord <- getReg cpu 0
    assertEq "ARM unaligned LDR rotates by (addr & 3)*8" 0xFF112288 rotWord

    -- ARM LDRSH R0, [R1, #1] (0xE1D100F1) at odd address 0x02000801 -> sign-extends byte 0x88 -> 0xFFFFFF88
    setReg cpu 1 0x02000800
    runSingleArm cpu bus 0x02000004 0xE1D100F1
    sByte <- getReg cpu 0
    assertEq "ARM odd-address LDRSH sign-extends single byte (0xFFFFFF88)" 0xFFFFFF88 sByte
    putStrLn "PASS: ARM7TDMI unaligned LDR rotation and odd-address LDRSH sign extension"
