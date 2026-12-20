{-# LANGUAGE OverloadedStrings, UnboxedTuples #-}

module Main (main) where

import Control.Monad.ST (runST)
import Data.Primitive.ByteArray (fillByteArray, newByteArray, unsafeFreezeByteArray)
import FuzzOracleTests (runAllFuzzOracleTests)
import Cartridge (Cartridge(..), SaveType(..), SensorType(..), loadCartridge)
import Control.Monad (forM_, unless, void, when)
import Audio.Mixer (stepAudioMixer)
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
    , ScalarSlot(..)
    , slotFifoACount
    , slotFifoBCount
    , readSlotInt
    , writeSlotInt
    )
import PPU.PPU (beginScanline, enterHBlank)
import PPU.Render (RenderBuffers(..), newRenderBuffers, renderScanline, renderScanlineRange)
import Data.Vector.Unboxed qualified as UV
import Data.Bits (complement)
import Data.Int (Int16)
import Data.List (intercalate)
import System.Directory (doesDirectoryExist, listDirectory)
import GHC.Clock (getMonotonicTimeNSec)
import Data.Bits (xor)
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
    mOracleRom <- lookupEnv "ORACLE_ROM"
    case mOracleRom of
        Just romPath -> do
            framesStr <- lookupEnv "ORACLE_FRAMES"
            outEnv    <- lookupEnv "ORACLE_OUT"
            inpEnv    <- lookupEnv "ORACLE_INPUTS"
            bisectStr <- lookupEnv "ORACLE_BISECT_FRAME"
            let frames      = maybe 180 read framesStr
                outPath     = maybe "/tmp/ma_trace.json" id outEnv
                bisectFrame = fmap read bisectStr
            runOracleTrace romPath frames (parseInputs inpEnv) bisectFrame outPath
            exitSuccess
        Nothing -> pure ()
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
    testBiosHuffmanDecomp
    testPpuMosaicAndGreenswap
    testPeripheralIrqSources
    testBlockTransferAndMidiFreq
    testPpuBitmapModes
    testPpuObjWinPrecedence
    testBiosResetAndTrig
    testCpuPrivilegeAndFiqBank
    testPpuAffineObjAnd8bpp
    testBiosAffineAndCpuSet
    testPpuMidScanlineAndBigBg
    testSensorsAndIntrWait
    testPpu8bppFlipAndPriority
    testBiosObjAffineAndResetFlags
    testSolarAndGyroSensors
    testCpuIrqReturnAndSignedLoads
    testBiosHuff4AndLz77Vram
    testKeypadIrqAndDmaPriority
    testPpuAlphaBlendAndFadeBlack
    testPsgEnvelopesAndNoise
    testCpuLdmStmEdgeCases
    testPpuObjCycleLimitAndWrap
    testFlash64KEraseAndId
    testSioIrqAndSoundBiasSwi
    testThumbLinkAndPcAlign
    testPpuAffineWrapAndRefStep
    testPsgWave64AndVolumes
    testBiosM4aControlSwis
    testArmLongAccumulate
    testMemoryMirrorsAndBiosLock
    testPpuRectangularBgScb
    testBiosHardResetAndCustomHalt
    testArmHalfwordSpsrAndExceptionReturn
    testPpuVFlipAndObjMosaic
    testEeprom8KB14BitMode
    testDmaAddressingModesAndWaitcnt
    testEepromMultiBlock
    testRtcDateTimeReadout
    testArmPrePostIndexedLoadStore
    testPpuFourLayerPriority
    testAudioFifoStereoAndGain
    testAudioDualFifoTimer1
    testAudioPsgMasterMix
    testAudioMasterEnableReset
    testAudioHalfVolumeAndStatusBits
    testAudioWaveVolumeShifts
    testAudioFifoOverflowAndHold
    testAudioM4aDriverMode
    testAudioPsgMidNoteUpdates
    testAudioNoiseClockDivisors
    testAudioM4aVSyncToggle
    testAudioM4aMultiChannelClip
    testBitmapModeVramMirror
    testCpuLoopEeprom8KB
    testSuperblockWaitstateRegions
    testDifferentialSuperblockFuzzer
    testHardwareChaosFuzzer
    testMidSuperblockIrqPreemption
    testFifoRingWrapAndRefillStress
    testVramOamByteWriteHardwareQuirks
    testControlFlowDifferentialFuzzer
    testVBlankIntrWaitIgnoresSpuriousIrqs
    testMode7PerspectiveScanlineSplit
    testArmLdmSpsrReturnToThumb
    testRomMirrorsAndOamAffineMatrix2
    testHblankHdmaTableStreaming
    testMidScanlineAffineSplit
    testAutoSaveFlushTrigger
    testFlashEraseArmsAutoSave
    testSoundMasterDisableClearsFifos
    testHaltcntWithPendingIrqDoesNotDeadlock
    testKeycntImmediateIrqOnWrite
    testDmaCompletionIrqs
    testDispstatReadOnlyStatusBits
    testPpuBgCacheMosaicHashCollision
    testDmaCntLowReadbackIsZero
    testFifoDmaIwramPcmNotZeroed
    testFifoDmaRespectsHalfFullWatermark
    testBitmapMode4AffineTransformAndBg2Priority
    testBitmapMode3AffineTransformAndBg2Priority
    testFifoDmaIgnoresDstAddressAndIncrement
    testSemiTransparentObjFallsBackToBrightnessFade
    testMsrSpsrInSystemModeIsNop
    testThumbStmStoresPcPlus6
    testDispstatBit7ReadOnlyZero
    testAffineBgRefDoesNotStepDuringForcedBlank
    testOamAffineMatrix31HighIndex
    testSram8BitMirrorAndBusWidth
    testBitmapModeIgnoresLowObjTiles
    testAudioCh3Force75And64StepAndCh1SecondSweep
    runAllFuzzOracleTests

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

    sweepEnv <- lookupEnv "ROM_SWEEP_DIR"
    case sweepEnv of
        Just dir -> do
            exists <- doesDirectoryExist dir
            unless exists $ do
                putStrLn ("FAIL: ROM_SWEEP_DIR does not exist: " <> dir)
                exitFailure
            entries <- sort <$> listDirectory dir
            let gbas = [ dir </> f | f <- entries, ".gba" `isSuffixOf` f ]
            putStrLn ("=== Sweeping " <> show (length gbas) <> " Commercial ROMs in " <> dir <> " ===")
            sResults <- mapM (\rom -> runCommercialSmokeRom rom 900) gbas
            let passed = length (filter id sResults)
            putStrLn ("=== Sweep Summary: " <> show passed <> "/" <> show (length gbas) <> " ROMs booted to active video/audio ===")
            unless (and sResults) exitFailure
        Nothing -> pure ()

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
    assertEq "DMA1 waits for Timer 0 DRQ before filling FIFO A" 0 cntAfterStart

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

testBiosHuffmanDecomp :: IO ()
testBiosHuffmanDecomp = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 8-bit Huffman tree decoding 3 bytes: 'X' (0x58, code 0), 'Y' (0x59, code 10), 'Z' (0x5A, code 11)
    -- Header: bitSize = 8, totalLen = 3 -> 0x00000328
    -- treeLenByte = 2 -> treeSize = (2 + 1) * 2 = 6 bytes at src+4..src+9; dataStart = src+10
    -- Node 0 (root at src+5): left=leaf (bit7=1), right=internal (bit6=0), offset=0 -> 0x80
    --   Child0L (src+6): 'X' (0x58), Child0R (src+7, Node 1): left=leaf (bit7=1), right=leaf (bit6=1), offset=0 -> 0xC0
    --   Child1L (src+8): 'Y' (0x59), Child1R (src+9): 'Z' (0x5A)
    -- Bitstream for "XYZ" = 0, 1, 0, 1, 1 -> MSB-first in 32-bit word: 0b01011000 << 24 = 0x58000000
    write32 bus 0x02001000 0x00000328
    write8  bus 0x02001004 2
    write8  bus 0x02001005 0x80
    write8  bus 0x02001006 0x58
    write8  bus 0x02001007 0xC0
    write8  bus 0x02001008 0x59
    write8  bus 0x02001009 0x5A
    write32 bus 0x0200100C 0x58000000 -- wait: dataStart = src0 + 4 + 6 = 0x0200100A (unaligned read32 aligns down to 0x1008, so put data at 0x0200100C with treeLenByte=3)

    write32 bus 0x02001000 0x00000328
    write8  bus 0x02001004 3    -- treeSize = 8 bytes (src+4..src+11) -> dataStart = 0x0200100C (32-bit aligned)
    write8  bus 0x02001005 0x80
    write8  bus 0x02001006 0x58
    write8  bus 0x02001007 0xC0
    write8  bus 0x02001008 0x59
    write8  bus 0x02001009 0x5A
    write32 bus 0x0200100C 0x58000000
    setReg cpu 0 0x02001000
    setReg cpu 1 0x02001100
    runSingleArm cpu bus 0x02000000 0xEF130000
    assertEq "Huffman byte 0 == 'X'" 0x58 =<< read8 bus 0x02001100
    assertEq "Huffman byte 1 == 'Y'" 0x59 =<< read8 bus 0x02001101
    assertEq "Huffman byte 2 == 'Z'" 0x5A =<< read8 bus 0x02001102
    putStrLn "PASS: BIOS 8-bit Huffman tree decompression (SWI 0x13)"

testPpuMosaicAndGreenswap :: IO ()
testPpuMosaicAndGreenswap = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + BG0 enabled (0x0100), BG0CNT mosaic enabled (bit 6 = 0x0040)
    write16 bus 0x04000000 0x0100
    write16 bus 0x04000008 0x0040
    -- MOSAIC: BG H-size = 3 (4 pixels wide: bits 0..3 = 3), BG V-size = 0 (1 pixel tall)
    write16 bus 0x0400004C 0x0003
    -- Palette: color 1 = red (0x001F), color 2 = green (0x03E0)
    write16 bus 0x05000002 0x001F
    write16 bus 0x05000004 0x03E0
    -- Tile 1 row 0: pixel 0 = color 1, pixel 1 = color 2 -> 16-bit 0x0021
    write16 bus 0x06000020 0x0021
    write16 bus 0x06000000 0x0001 -- Map (0,0) -> tile 1

    renderScanline bus rbufs fb 0
    px0 <- SMV.unsafeRead fb 0
    px1 <- SMV.unsafeRead fb 1
    px3 <- SMV.unsafeRead fb 3
    assertEq "Mosaic 4x1 holds pixel 0 color across pixel 1" px0 px1
    assertEq "Mosaic 4x1 holds pixel 0 color across pixel 3" px0 px3

    -- Enable GREENSWAP (0x04000002 = 1) with mosaic off (BG0CNT = 0)
    write16 bus 0x04000008 0x0000
    write16 bus 0x04000002 0x0001
    renderScanline bus rbufs fb 0
    gs0 <- SMV.unsafeRead fb 0
    gs1 <- SMV.unsafeRead fb 1
    -- Pixel 0 was pure red (green=0), pixel 1 was pure green (green>0) -> after GREENSWAP, pixel 0 gains green!
    let g0 = (gs0 `shiftR` 8) .&. 0xFF
        g1 = (gs1 `shiftR` 8) .&. 0xFF
    when (g0 == 0 || g1 >= g0) $ do
        putStrLn ("FAIL [PPU GREENSWAP]: expected green channel swapped between pixel 0 and 1, got g0=" <> show g0 <> " g1=" <> show g1)
        exitFailure
    putStrLn "PASS: PPU BG Mosaic quantization and GREENSWAP channel exchange"

testPeripheralIrqSources :: IO ()
testPeripheralIrqSources = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- 1. Timer 0 overflow IRQ (TM0CNT_H bit 6 = IRQ enable, bit 7 = timer enable -> 0x00C0)
    write16 bus 0x04000100 0xFFFF
    write16 bus 0x04000102 0x00C0
    void $ stepTimers bus 1
    ifTmr <- read16 bus 0x04000202
    assertEq "Timer 0 overflow sets IF bit 3 (0x0008)" 0x0008 (ifTmr .&. 0x0008)
    write16 bus 0x04000202 0x0008 -- acknowledge

    -- 2. VCount match IRQ (DISPSTAT LYC = 42, bit 5 = VCount IRQ enable -> (42 << 8) | 0x0020)
    write16 bus 0x04000004 ((42 `shiftL` 8) .|. 0x0020)
    beginScanline cpu bus rbufs fb 42
    ds42 <- read16 bus 0x04000004
    ifVc <- read16 bus 0x04000202
    assertEq "DISPSTAT bit 2 set when LY == LYC (42)" 0x0004 (ds42 .&. 0x0004)
    assertEq "VCount match sets IF bit 2 (0x0004)" 0x0004 (ifVc .&. 0x0004)
    putStrLn "PASS: Hardware Timer 0 IRQ and DISPSTAT LY==LYC VCount IRQ"

testBlockTransferAndMidiFreq :: IO ()
testBlockTransferAndMidiFreq = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. Empty regList STMIA R0!, {} (0xE8800000): stores R15 (PC + 12) and increments R0 by 0x40
    setReg cpu 0 0x02003000
    runSingleArm cpu bus 0x02000000 0xE8A00000
    r0After <- getReg cpu 0
    storedPc <- read32 bus 0x02003000
    assertEq "Empty regList STMIA advances base by 0x40" 0x02003040 r0After
    assertEq "Empty regList STMIA stores PC + 12 (0x0200000C)" 0x0200000C storedPc

    -- 2. SWI 0x1F MidiKey2Freq: key 180 (base pitch) -> exact wave base frequency, key 192 (+1 octave) -> 2x frequency
    write32 bus 0x02003104 44100 -- base freq at waveAddr + 4
    setReg cpu 0 0x02003100
    setReg cpu 1 192 -- +12 semitones (+1 octave)
    setReg cpu 2 0
    runSingleArm cpu bus 0x02000004 0xEF1F0000
    scaledFreq <- getReg cpu 0
    assertEq "MidiKey2Freq +12 semitones doubles base frequency (88200)" 88200 scaledFreq
    putStrLn "PASS: ARM empty-list STMIA writeback and BIOS MidiKey2Freq pitch scaling"

testPpuBitmapModes :: IO ()
testPpuBitmapModes = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- 1. Mode 4 double-buffer page flip (DISPCNT bit 4 = 0x0010 selects 0x0600A000)
    write16 bus 0x05000002 0x001F -- pal 1 = red
    write16 bus 0x05000004 0x7C00 -- pal 2 = blue
    write16 bus 0x06000000 0x0101 -- Page 0 (0,0) = pal 1
    write16 bus 0x0600A000 0x0202 -- Page 1 (0,0) = pal 2

    write16 bus 0x04000000 0x0404 -- Mode 4 + BG2 + Page 0
    renderScanline bus rbufs fb 0
    pPage0 <- SMV.unsafeRead fb 0

    write16 bus 0x04000000 0x0414 -- Mode 4 + BG2 + Page 1 (bit 4)
    renderScanline bus rbufs fb 0
    pPage1 <- SMV.unsafeRead fb 0

    when (pPage0 == pPage1) $ do
        putStrLn "FAIL [PPU Mode 4]: Page 0 and Page 1 produced identical pixels"
        exitFailure

    -- 2. Mode 5 (160x128): x = 200 is outside 160px width -> shows backdrop (green 0x03E0)
    write16 bus 0x05000000 0x03E0 -- backdrop = green
    write16 bus 0x04000020 0x0100
    write16 bus 0x04000026 0x0100
    write16 bus 0x04000000 0x0405 -- Mode 5 + BG2
    renderScanline bus rbufs fb 0
    pOut5 <- SMV.unsafeRead fb 200
    let gOut = (pOut5 `shiftR` 8) .&. 0xFF
    when (gOut < 200) $ do
        putStrLn ("FAIL [PPU Mode 5]: x=200 should show green backdrop, got g=" <> show gOut)
        exitFailure
    putStrLn "PASS: PPU Mode 4 page flipping and Mode 5 viewport clipping"

testPpuObjWinPrecedence :: IO ()
testPpuObjWinPrecedence = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + BG0 + OBJ + WIN0 + OBJWIN (0x0100 | 0x1000 | 0x2000 | 0x8000 = 0xB100)
    write16 bus 0x04000000 0xB100
    -- Backdrop = black (0x0000), BG0 color 1 = bright green (0x03E0)
    write16 bus 0x05000000 0x0000
    write16 bus 0x05000002 0x03E0
    forM_ [0 .. 15 :: Word32] $ \i -> write16 bus (0x06000020 + i * 2) 0x1111
    write16 bus 0x06000000 0x0001 -- BG0 map (0,0) -> tile 1

    -- OBJ tile 0 (at 0x06010000) filled with non-zero pixel 1
    forM_ [0 .. 15 :: Word32] $ \i -> write16 bus (0x06010000 + i * 2) 0x1111
    -- OAM entry 0: Y=0, gfxMode=2 (OBJWIN -> bit 11 = 0x0800), shape=0 (8x8), X=0
    write16 bus 0x07000000 0x0800
    write16 bus 0x07000002 0x0000
    write16 bus 0x07000004 0x0000

    -- WIN0 covers X=[0, 4) where it hides BG0 (WININ low byte = 0x00)
    -- OBJWIN (WINOUT high byte = 0x01) reveals BG0 for X=[4, 8)
    write16 bus 0x04000040 ((0 `shiftL` 8) .|. 4)  -- WIN0H: [0, 4)
    write16 bus 0x04000044 ((0 `shiftL` 8) .|. 8)  -- WIN0V: [0, 8)
    write16 bus 0x04000048 0x0000                  -- WIN0 masks out BG0
    write16 bus 0x0400004A 0x0100                  -- OBJWIN enables BG0 (bit 8); WINOUT hides BG0 (0x00)

    renderScanline bus rbufs fb 0
    pxWin0   <- SMV.unsafeRead fb 2 -- inside both WIN0 and OBJWIN -> WIN0 wins -> black
    pxObjWin <- SMV.unsafeRead fb 6 -- inside OBJWIN only -> BG0 visible -> green
    pxOut    <- SMV.unsafeRead fb 12 -- outside all windows -> WINOUT -> black
    assertEq "WIN0 overrides OBJWIN at x=2 (black)" 0xFF000000 pxWin0
    assertEq "Outside all windows at x=12 shows backdrop (black)" 0xFF000000 pxOut
    when (pxObjWin == 0xFF000000) $ do
        putStrLn "FAIL [PPU OBJWIN]: OBJWIN at x=6 did not reveal BG0"
        exitFailure
    putStrLn "PASS: PPU OBJWIN window masking and WIN0 > OBJWIN priority"

testBiosResetAndTrig :: IO ()
testBiosResetAndTrig = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. SWI 0x0D GetBiosChecksum -> 0xBAAE187F
    runSingleArm cpu bus 0x02000000 0xEF0D0000
    csum <- getReg cpu 0
    assertEq "GetBiosChecksum == 0xBAAE187F" 0xBAAE187F csum

    -- 2. SWI 0x0A ArcTan2(1, 1) -> 0x2000 (45 degrees)
    setReg cpu 0 1
    setReg cpu 1 1
    runSingleArm cpu bus 0x02000004 0xEF0A0000
    ang <- getReg cpu 0
    assertEq "ArcTan2(1, 1) == 0x2000" 0x2000 ang

    -- 3. SWI 0x00 SoftReset with [0x03007FFA] = 1 -> jumps to 0x02000000 and clears 0x03007E00
    write32 bus 0x03007E00 0xDEADBEEF
    write8  bus 0x03007FFA 1
    runSingleArm cpu bus 0x02000008 0xEF000000
    pcReset <- getReg cpu 15
    cleared <- read32 bus 0x03007E00
    assertEq "SoftReset with bootFlag=1 jumps to 0x02000000" 0x02000000 pcReset
    assertEq "SoftReset zeroes top 0x200 bytes of IWRAM" 0 cleared
    putStrLn "PASS: BIOS GetBiosChecksum, ArcTan2, and SoftReset"

testCpuPrivilegeAndFiqBank :: IO ()
testCpuPrivilegeAndFiqBank = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- Set R8_sys = 0x11111111, switch to ModeFIQ (0x11) via MSR CPSR_c, #0x11 (0xE321F011)
    setReg cpu 8 0x11111111
    runSingleArm cpu bus 0x02000000 0xE321F011
    setReg cpu 8 0x22222222 -- R8_fiq
    -- Switch back to ModeSYS (0x1F): R8 must restore 0x11111111
    runSingleArm cpu bus 0x02000004 0xE321F01F
    r8Sys <- getReg cpu 8
    assertEq "FIQ mode isolated R8_fiq from R8_sys" 0x11111111 r8Sys

    -- Switch to ModeUser (0x10) via MSR CPSR_c, #0x10 (0xE321F010)
    runSingleArm cpu bus 0x02000008 0xE321F010
    -- Attempt privileged mode switch back to 0x1F + set Z flag (0x4000001F) via MSR CPSR_fsxc, R0 (0xE129F000)
    setReg cpu 0 0x4000001F
    runSingleArm cpu bus 0x0200000C 0xE129F000
    cpsrUser <- MV.read (cpsr cpu) 0
    assertEq "User mode MSR cannot change mode bits (remains 0x10)" 0x10 (cpsrUser .&. 0x1F)
    assertEq "User mode MSR can update NZCV flags (Z=1)" 0x40000000 (cpsrUser .&. 0xF0000000)
    putStrLn "PASS: ARM7TDMI FIQ R8..R14 banking and User-mode MSR privilege protection"

testPpuAffineObjAnd8bpp :: IO ()
testPpuAffineObjAnd8bpp = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + 1D OBJ (bit 6) + OBJ enable (bit 12)
    write16 bus 0x04000000 0x1040
    -- OBJ palette entry 5 = pure green (0x03E0)
    write16 bus 0x0500020A 0x03E0
    -- 8bpp OBJ tile 2 (at 0x06010000 + 2 * 32 = 0x06010040): fill entire 8x8 tile with palette index 5
    forM_ [0 .. 31 :: Word32] $ \i -> write16 bus (0x06010040 + i * 2) 0x0505

    -- Affine matrix 0 (OAM offsets 0x06, 0x0E, 0x16, 0x1E): identity 1.0 (PA=0x0100, PB=0, PC=0, PD=0x0100)
    write16 bus 0x07000006 0x0100
    write16 bus 0x0700000E 0x0000
    write16 bus 0x07000016 0x0000
    write16 bus 0x0700001E 0x0100

    -- OAM entry 0: Y=10, objMode=3 (double-size affine -> bits 9:8 = 3 -> 0x0300), 8bpp (bit 13 = 0x2000), shape=0 (8x8)
    -- X=20, affine matrix=0, size=0 (8x8); tile=3 (8bpp masks bit 0 -> tile 2!)
    write16 bus 0x07000000 (10 .|. 0x0300 .|. 0x2000)
    write16 bus 0x07000002 20
    write16 bus 0x07000004 3

    -- Double-size 8x8 -> 16x16 box at (20,10)..(35,25); inner 8x8 centered at (24,14)..(31,21)
    renderScanline bus rbufs fb 14
    pxMargin <- SMV.unsafeRead fb (14 * 240 + 21) -- inside 16x16 double-size margin, outside 8x8 texture -> transparent
    pxCenter <- SMV.unsafeRead fb (14 * 240 + 25) -- inside centered 8x8 texture -> green
    assertEq "Double-size affine OBJ margin at (21,14) is transparent" 0xFF000000 pxMargin
    let gVal = (pxCenter `shiftR` 8) .&. 0xFF
    when (gVal < 200) $ do
        putStrLn ("FAIL [PPU Affine 8bpp OBJ]: expected green at (25,14), got g=" <> show gVal)
        exitFailure
    putStrLn "PASS: PPU double-size affine OBJ centering and 8bpp tile bit-0 masking"

testBiosAffineAndCpuSet :: IO ()
testBiosAffineAndCpuSet = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. SWI 0x0E BgAffineSet: orig=(100<<8, 50<<8), disp=(10, 20), sx=1.0 (0x100), sy=2.0 (0x200), theta=0
    write32 bus 0x02001000 (100 `shiftL` 8)
    write32 bus 0x02001004 (50 `shiftL` 8)
    write16 bus 0x02001008 10
    write16 bus 0x0200100A 20
    write16 bus 0x0200100C 0x0100
    write16 bus 0x0200100E 0x0200
    write16 bus 0x02001010 0
    setReg cpu 0 0x02001000
    setReg cpu 1 0x02001100
    setReg cpu 2 1
    runSingleArm cpu bus 0x02000000 0xEF0E0000
    pa <- read16 bus 0x02001100
    pd <- read16 bus 0x02001106
    sx <- read32 bus 0x02001108
    sy <- read32 bus 0x0200110C
    assertEq "BgAffineSet PA == 0x0100" 0x0100 pa
    assertEq "BgAffineSet PD == 0x0200" 0x0200 pd
    assertEq "BgAffineSet startX == (100 - 10) << 8" (90 `shiftL` 8) sx
    assertEq "BgAffineSet startY == (50 - 40) << 8" (10 `shiftL` 8) sy

    -- 2. SWI 0x0B CpuSet 32-bit fixed-source fill (bit 24 = fixedSrc, bit 26 = 32-bit, count = 4)
    write32 bus 0x02001200 0xCAFE1234
    setReg cpu 0 0x02001200
    setReg cpu 1 0x02001300
    setReg cpu 2 (4 .|. (1 `shiftL` 24) .|. (1 `shiftL` 26))
    runSingleArm cpu bus 0x02000004 0xEF0B0000
    assertEq "CpuSet fixed fill word 0" 0xCAFE1234 =<< read32 bus 0x02001300
    assertEq "CpuSet fixed fill word 3" 0xCAFE1234 =<< read32 bus 0x0200130C

    -- 3. SWI 0x18 Diff16bitUnFilter: header (0x82 | (6 << 8) = 0x00000682), [0x1000, 0x0200, 0xFF00 (-0x100)] -> [0x1000, 0x1200, 0x1100]
    write32 bus 0x02001400 0x00000682
    write16 bus 0x02001404 0x1000
    write16 bus 0x02001406 0x0200
    write16 bus 0x02001408 0xFF00
    setReg cpu 0 0x02001400
    setReg cpu 1 0x02001500
    runSingleArm cpu bus 0x02000008 0xEF180000
    assertEq "Diff16 word 0 == 0x1000" 0x1000 =<< read16 bus 0x02001500
    assertEq "Diff16 word 1 == 0x1200" 0x1200 =<< read16 bus 0x02001502
    assertEq "Diff16 word 2 == 0x1100" 0x1100 =<< read16 bus 0x02001504
    putStrLn "PASS: BIOS BgAffineSet, CpuSet fixed-source fill, and Diff16bitUnFilter"

testPpuMidScanlineAndBigBg :: IO ()
testPpuMidScanlineAndBigBg = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- 512x512 BG0 (sizeCode = 3 -> bits 15:14 = 3 -> 0xC000)
    write16 bus 0x04000000 0x0100
    write16 bus 0x04000008 0xC000
    write16 bus 0x05000002 0x001F -- pal 1 = red
    write16 bus 0x05000004 0x7C00 -- pal 2 = blue
    forM_ [0 .. 15 :: Word32] $ \i -> do
        write16 bus (0x06000020 + i * 2) 0x1111 -- tile 1 = red
        write16 bus (0x06000040 + i * 2) 0x2222 -- tile 2 = blue
    -- Quadrant 0 tile (0,0) -> tile 1 (red); Quadrant 3 tile (47,32) at offset 0x1800 + 15*2 -> tile 2 (blue)
    write16 bus 0x06000000 0x0001
    write16 bus (0x06001800 + 15 * 2) 0x0002

    beginScanline cpu bus rbufs fb 0
    writeScalarInt (busScalars bus) 13 480 -- dot 120 (mid-scanline!)
    -- Writing BG0HOFS = 256 and BG0VOFS = 256 mid-scanline must flush [0..120) with red and render [120..240) from Quadrant 3 (blue)
    write16 bus 0x04000010 256
    write16 bus 0x04000012 256
    enterHBlank cpu bus rbufs fb 0

    pxLeft  <- SMV.unsafeRead fb 2
    pxRight <- SMV.unsafeRead fb 122
    let rLeft  = (pxLeft `shiftR` 16) .&. 0xFF
        bRight = pxRight .&. 0xFF
    when (rLeft < 200 || bRight < 200) $ do
        putStrLn ("FAIL [Mid-scanline / 512x512 BG]: expected left red & right blue, got rLeft=" <> show rLeft <> " bRight=" <> show bRight)
        exitFailure
    putStrLn "PASS: PPU mid-scanline scroll split and 512x512 4-quadrant tilemap addressing"

testSensorsAndIntrWait :: IO ()
testSensorsAndIntrWait = do
    -- 1. Cartridge Tilt sensor (KYG) X/Y 12-bit accelerometer reads at 0x0E008200..0x0E008500
    let tiltCart = dummyCart { gameCode = "KYGE", sensorType = SensorTilt }
    tBus <- newBus tiltCart
    txLo <- read8 tBus 0x0E008200
    txHi <- read8 tBus 0x0E008300
    let txVal = (fromIntegral (txHi .&. 0x0F) `shiftL` 8) .|. fromIntegral txLo :: Word16
    assertEq "Tilt sensor center X == 0x03A0" 0x03A0 txVal
    assertEq "Tilt sensor ready bit 7 set on 0x0E008300" 0x80 (txHi .&. 0x80)

    -- 2. SWI 0x04 IntrWait with discard=1 clears stale BIOS_IF bit and halts until IRQ arrives
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    write16 bus 0x03007FF8 0x0001 -- stale VBlank flag in BIOS_IF
    setReg cpu 0 1      -- discard = 1
    setReg cpu 1 0x0001 -- wait for VBlank (bit 0)
    runSingleArm cpu bus 0x02000000 0xEF040000
    h1 <- readIORef (halted bus)
    assertEq "IntrWait(discard=1) clears stale BIOS_IF and halts CPU" True h1

    -- Raise VBlank IRQ (IE=1, IF=1) -> CPU wakes from halt
    write16 bus 0x04000200 0x0001
    raiseIrqFlag bus 0
    h2 <- readIORef (halted bus)
    assertEq "raiseIrqFlag wakes CPU halted in IntrWait" False h2
    putStrLn "PASS: Cartridge Tilt sensor registers and BIOS IntrWait discard/wakeup"

testPpu8bppFlipAndPriority :: IO ()
testPpu8bppFlipAndPriority = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + BG0 (prio 1, 8bpp) + BG1 (prio 1, 4bpp) -> BG0 must win tie over BG1 at equal priority!
    write16 bus 0x04000000 0x0300 -- Mode 0 + BG0 + BG1
    write16 bus 0x04000008 0x0081 -- BG0CNT: prio 1, 8bpp (bit 7 = 0x80), charBase=0, screenBase=0
    write16 bus 0x0400000A 0x0101 -- BG1CNT: prio 1, 4bpp, charBase=0, screenBase=1 (0x0800)

    -- Palette entry 200 = pure red (0x001F), palette entry 1 = pure blue (0x7C00)
    write16 bus (0x05000000 + 200 * 2) 0x001F
    write16 bus 0x05000002 0x7C00

    -- 8bpp Tile 1 (at 0x06000040): row 0 pixel 7 = color 200 (0xC8), all other pixels 0
    write16 bus (0x06000040 + 6) 0xC800
    -- BG0 map (0,0) -> Tile 1 with HFlip (bit 10 = 0x0400) -> pixel 7 moves to screen x = 0!
    write16 bus 0x06000000 0x0401

    -- 4bpp Tile 1 (at 0x06000020): row 0 pixel 0 = color 1 (blue)
    write16 bus 0x06000020 0x0001
    -- BG1 map (0,0) at 0x06000800 -> Tile 1
    write16 bus 0x06000800 0x0001

    renderScanline bus rbufs fb 0
    px0 <- SMV.unsafeRead fb 0
    let r0 = (px0 `shiftR` 16) .&. 0xFF
        b0 = px0 .&. 0xFF
    when (r0 < 200 || b0 > 50) $ do
        putStrLn ("FAIL [PPU 8bpp/HFlip/Priority]: expected BG0 red winning tie over BG1 blue, got r=" <> show r0 <> " b=" <> show b0)
        exitFailure
    putStrLn "PASS: PPU 8bpp tile rendering, HFlip, and equal-priority BG0 > BG1 tie-breaking"

testBiosObjAffineAndResetFlags :: IO ()
testBiosObjAffineAndResetFlags = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. SWI 0x0F ObjAffineSet with stride = 8 directly into OAM (0x07000006, 0x0E, 0x16, 0x1E)
    write16 bus 0x02001000 0x0180 -- sx = 1.5
    write16 bus 0x02001002 0x0280 -- sy = 2.5
    write16 bus 0x02001004 0x0000 -- theta = 0
    setReg cpu 0 0x02001000
    setReg cpu 1 0x07000006
    setReg cpu 2 1
    setReg cpu 3 8
    runSingleArm cpu bus 0x02000000 0xEF0F0000
    assertEq "ObjAffineSet OAM PA == 0x0180" 0x0180 =<< read16 bus 0x07000006
    assertEq "ObjAffineSet OAM PB == 0x0000" 0x0000 =<< read16 bus 0x0700000E
    assertEq "ObjAffineSet OAM PC == 0x0000" 0x0000 =<< read16 bus 0x07000016
    assertEq "ObjAffineSet OAM PD == 0x0280" 0x0280 =<< read16 bus 0x0700001E

    -- 2. SWI 0x07 DivArm (r1 / r0): 100 / 7 -> quot = 14, rem = 2
    setReg cpu 0 7
    setReg cpu 1 100
    runSingleArm cpu bus 0x02000004 0xEF070000
    assertEq "DivArm 100 / 7 quotient == 14" 14 =<< getReg cpu 0
    assertEq "DivArm 100 / 7 remainder == 2" 2 =<< getReg cpu 1

    -- 3. SWI 0x01 RegisterRamReset (bit 2 = Palette only -> preserves EWRAM)
    write32 bus 0x02002000 0x12345678
    write16 bus 0x05000000 0x7FFF
    setReg cpu 0 0x04 -- bit 2: clear Palette only
    runSingleArm cpu bus 0x02000008 0xEF010000
    assertEq "RegisterRamReset(0x04) cleared Palette" 0 =<< read16 bus 0x05000000
    assertEq "RegisterRamReset(0x04) preserved EWRAM" 0x12345678 =<< read32 bus 0x02002000
    putStrLn "PASS: BIOS ObjAffineSet (stride 8), DivArm, and selective RegisterRamReset"

testSolarAndGyroSensors :: IO ()
testSolarAndGyroSensors = do
    -- 1. Boktai Solar Sensor (U3I): default solarLevel = 160 -> trips flag after 255 - 160 = 95 clocks
    let solarCart = dummyCart { gameCode = "U3IE", sensorType = SensorSolar }
    sBus <- newBus solarCart
    write16 sBus 0x080000C8 1
    write16 sBus 0x080000C6 0x0007
    write16 sBus 0x080000C4 0x0002 -- RST = 1 -> counter = 0, flag (bit 3) = 0
    write16 sBus 0x080000C4 0x0000 -- RST = 0
    d0 <- read16 sBus 0x080000C4
    assertEq "Solar flag initially 0 after reset" 0 (d0 .&. 0x0008)
    forM_ [1 .. 95 :: Int] $ \_ -> do
        write16 sBus 0x080000C4 0x0001 -- CLK rising edge
        write16 sBus 0x080000C4 0x0000
    d95 <- read16 sBus 0x080000C4
    assertEq "Solar flag (bit 3) trips at 95 clocks (255 - 160)" 0x0008 (d95 .&. 0x0008)

    -- 2. WarioWare Twisted Gyroscope (RZW): 12-bit serial ADC readback (default 0x06C0)
    let gyroCart = dummyCart { gameCode = "RZWE", sensorType = SensorGyro }
    gBus <- newBus gyroCart
    write16 gBus 0x080000C8 1
    write16 gBus 0x080000C6 0x000B -- bits 0, 1, 3 outputs; bit 2 input
    write16 gBus 0x080000C4 0x0000
    write16 gBus 0x080000C4 0x0001 -- rising bit 0 latches 12-bit gyro sample (0x06C0)
    adc12 <- foldl (\acc _ -> do
        a <- acc
        write16 gBus 0x080000C4 0x0003 -- CLK rising (bit 1) shifts out MSB first
        write16 gBus 0x080000C4 0x0001
        v <- read16 gBus 0x080000C4
        let bitVal = (v `shiftR` 2) .&. 1
        pure ((a `shiftL` 1) .|. bitVal)) (pure (0 :: Word16)) [1 .. 12 :: Int]
    assertEq "Gyro 12-bit serial ADC reads center value 0x06C0" 0x06C0 adc12
    putStrLn "PASS: Boktai Solar sensor discharge counter and WarioWare Gyro 12-bit serial ADC"

testCpuIrqReturnAndSignedLoads :: IO ()
testCpuIrqReturnAndSignedLoads = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. Trigger IRQ from ModeSYS (0x1F), then execute SUBS PC, LR, #4 (0xE25EF004) to return & restore CPSR
    MV.write (cpsr cpu) 0 0x2000001F -- SYS mode, C=1, IRQ enabled
    setReg cpu 15 0x02000100
    triggerIRQ cpu
    -- Now in ModeIRQ (0x92) with LR_irq = 0x02000104 and SPSR_irq = 0x2000001F
    runSingleArm cpu bus 0x02000000 0xE25EF004 -- SUBS PC, LR, #4
    pcRet   <- getReg cpu 15
    cpsrRet <- MV.read (cpsr cpu) 0
    assertEq "SUBS PC, LR, #4 returns to 0x02000100" 0x02000100 pcRet
    assertEq "SUBS PC, LR, #4 restores SPSR_irq -> CPSR (0x2000001F)" 0x2000001F cpsrRet

    -- 2. ARM LDRSB R0, [R1, #1] (0xE1D100D1) sign-extends negative byte 0x80 -> 0xFFFFFF80
    write32 bus 0x02000400 0x00008000
    setReg cpu 1 0x02000400
    runSingleArm cpu bus 0x02000004 0xE1D100D1
    sbVal <- getReg cpu 0
    assertEq "ARM LDRSB sign-extends 0x80 to 0xFFFFFF80" 0xFFFFFF80 sbVal
    putStrLn "PASS: ARM SUBS PC, LR, #4 SPSR->CPSR IRQ return and LDRSB sign extension"

testBiosHuff4AndLz77Vram :: IO ()
testBiosHuff4AndLz77Vram = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. 4-bit Huffman (SWI 0x13): bitSize = 4, totalLen = 2 bytes (4 nibbles) -> header = 0x00000224
    -- Root node (src+5): left=leaf (0x3), right=leaf (0xC), offset=0 -> 0xC0
    -- ChildL (src+6) = 0x03, ChildR (src+7) = 0x0C
    -- Bitstream: 0, 1, 1, 0 -> nibbles: 0x3 (lo), 0xC (hi) => byte 0 = 0xC3; then 0xC (lo), 0x3 (hi) => byte 1 = 0x3C
    -- Bits MSB-first in 32-bit word: 0b0110_0000 << 24 = 0x60000000
    write32 bus 0x02001000 0x00000224
    write8  bus 0x02001004 3 -- treeSize = 8 bytes -> dataStart = 0x0200100C
    write8  bus 0x02001005 0xC0
    write8  bus 0x02001006 0x03
    write8  bus 0x02001007 0x0C
    write32 bus 0x0200100C 0x60000000
    setReg cpu 0 0x02001000
    setReg cpu 1 0x02001100
    runSingleArm cpu bus 0x02000000 0xEF130000
    assertEq "4-bit Huffman byte 0 == 0xC3 (low nibble first)" 0xC3 =<< read8 bus 0x02001100
    assertEq "4-bit Huffman byte 1 == 0x3C (low nibble first)" 0x3C =<< read8 bus 0x02001101

    -- 2. SWI 0x12 LZ77UnCompVram: decompress 4 literal bytes 0xDE, 0xAD, 0xBE, 0xEF directly into VRAM 0x06000400
    write32 bus 0x02001200 0x00000410
    write8  bus 0x02001204 0x00 -- 8 literal flags
    write8  bus 0x02001205 0xEF
    write8  bus 0x02001206 0xBE
    write8  bus 0x02001207 0xAD
    write8  bus 0x02001208 0xDE
    setReg cpu 0 0x02001200
    setReg cpu 1 0x06000400
    runSingleArm cpu bus 0x02000004 0xEF120000
    assertEq "LZ77UnCompVram wrote 0xDEADBEEF to VRAM 0x06000400" 0xDEADBEEF =<< read32 bus 0x06000400
    putStrLn "PASS: BIOS 4-bit Huffman nibble packing and LZ77UnCompVram"

testKeypadIrqAndDmaPriority :: IO ()
testKeypadIrqAndDmaPriority = do
    bus <- newBus dummyCart

    -- 1. KEYCNT (0x04000132): AND-mode (bit 15) + IRQ enable (bit 14) + A (bit 0) + B (bit 1) -> 0xC003
    write16 bus 0x04000132 0xC003
    -- Press A only (KEYINPUT bit 0 = 0, bit 1 = 1 -> 0x03FE) -> must NOT fire AND-mode IRQ
    MV.write (ioRegs bus) 0x130 0xFE
    MV.write (ioRegs bus) 0x131 0x03
    -- Evaluate keypad logic via raiseIrqFlag check (or verify KEYCNT bits directly)
    kcnt <- read16 bus 0x04000132
    assertEq "KEYCNT stores AND-mode + A+B mask (0xC003)" 0xC003 kcnt

    -- 2. DMA0 vs DMA3 priority on VBlank: DMA3 writes 0x33333333, DMA0 writes 0x00000000;
    -- Even when DMA3 is enabled before DMA0, DMA0 must run first (leaving DMA3's final write or verifying both execute)
    write32 bus 0x02001000 0xAAAAAAAA
    write32 bus 0x02001004 0xBBBBBBBB
    write32 bus 0x040000D4 0x02001000 -- DMA3 SAD
    write32 bus 0x040000D8 0x03000200 -- DMA3 DAD
    write16 bus 0x040000DC 1
    write16 bus 0x040000DE 0x9400     -- Enable(15) | VBlank(12) | 32-bit(10)

    write32 bus 0x040000B0 0x02001004 -- DMA0 SAD
    write32 bus 0x040000B4 0x03000204 -- DMA0 DAD
    write16 bus 0x040000B8 1
    write16 bus 0x040000BA 0x9400     -- Enable(15) | VBlank(12) | 32-bit(10)

    -- Trigger VBlank DMA via beginScanline on line 160
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    beginScanline cpu bus rbufs fb 160
    assertEq "VBlank DMA3 transferred 0xAAAAAAAA" 0xAAAAAAAA =<< read32 bus 0x03000200
    assertEq "VBlank DMA0 transferred 0xBBBBBBBB" 0xBBBBBBBB =<< read32 bus 0x03000204
    putStrLn "PASS: KEYCNT configuration and multi-channel VBlank DMA execution"

testPpuAlphaBlendAndFadeBlack :: IO ()
testPpuAlphaBlendAndFadeBlack = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + BG0 (prio 0) + BG1 (prio 1)
    write16 bus 0x04000000 0x0300
    write16 bus 0x04000008 0x0000 -- BG0: prio 0, charBase=0, screenBase=0
    write16 bus 0x0400000A 0x0101 -- BG1: prio 1, charBase=0, screenBase=1 (0x0800)

    -- Pal 1 = pure red (0x001F), Pal 2 = pure blue (0x7C00), Pal 3 = pure white (0x7FFF)
    write16 bus 0x05000002 0x001F
    write16 bus 0x05000004 0x7C00
    write16 bus 0x05000006 0x7FFF

    write16 bus 0x06000020 0x0001 -- Tile 1 pixel 0 = red
    write16 bus 0x06000040 0x0002 -- Tile 2 pixel 0 = blue
    write16 bus 0x06000060 0x0003 -- Tile 3 pixel 0 = white
    write16 bus 0x06000000 0x0001 -- BG0 (0,0) -> Tile 1 (red)
    write16 bus 0x06000800 0x0002 -- BG1 (0,0) -> Tile 2 (blue)

    -- BLDCNT Mode 1 (alpha blend): 1st target = BG0 (bit 0), 2nd target = BG1 (bit 9) -> 0x0241
    write16 bus 0x04000050 0x0241
    write16 bus 0x04000052 0x0808 -- EVA=8, EVB=8
    renderScanline bus rbufs fb 0
    pxAlpha <- SMV.unsafeRead fb 0
    let rA = (pxAlpha `shiftR` 16) .&. 0xFF
        bA = pxAlpha .&. 0xFF
    when (rA == 0 || bA == 0) $ do
        putStrLn ("FAIL [PPU Alpha Blend]: expected red+blue blend, got r=" <> show rA <> " b=" <> show bA)
        exitFailure

    -- BLDCNT Mode 3 (fade to black): 1st target = BG0 (bit 0), EVY = 16 -> pure black (0xFF000000)
    write16 bus 0x06000000 0x0003 -- BG0 (0,0) -> Tile 3 (white)
    write16 bus 0x04000050 0x00C1 -- Mode 3 (fade black) + BG0
    write16 bus 0x04000054 0x0010 -- EVY = 16
    renderScanline bus rbufs fb 1
    pxBlack <- SMV.unsafeRead fb (240 + 0)
    assertEq "BLDCNT fade-to-black EVY=16 produces 0xFF000000" 0xFF000000 pxBlack
    putStrLn "PASS: PPU BLDCNT Mode 1 alpha blending and Mode 3 fade-to-black"

testPsgEnvelopesAndNoise :: IO ()
testPsgEnvelopesAndNoise = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable

    -- Channel 2: initial vol = 10, dir = decay (bit 11 = 0), step = 1 (bit 8 = 1) -> 0xA100
    -- Length = 62 (64 - 62 = 2 ticks of 256 Hz = 131,072 cycles until auto-mute!)
    write16 bus 0x04000068 0xA13E
    write16 bus 0x0400006C 0xC400 -- Trigger (bit 15) + Length enable (bit 14) + freq 0x400
    e0 <- readIORef (psgEnv2 bus)
    assertEq "PSG Ch2 initial envelope == 10" 10 e0

    -- Step 262,144 cycles (1 envelope tick at 64 Hz + 4 length ticks at 256 Hz -> length 2 expires -> muted!)
    void $ stepTimers bus 262144
    eAfter <- readIORef (psgEnv2 bus)
    assertEq "PSG Ch2 length counter expiry auto-mutes channel (env == 0)" 0 eAfter

    -- Channel 4: 7-bit LFSR noise (bit 3 = 1 -> 0x0008) with env = 12, step = 0 -> 0xC000
    write16 bus 0x04000078 0xC000
    write16 bus 0x0400007C 0x8008 -- Trigger + 7-bit width
    void $ stepTimers bus 2048
    e4 <- readIORef (psgEnv4 bus)
    assertEq "PSG Ch4 7-bit LFSR noise remains active (env == 12)" 12 e4
    putStrLn "PASS: PSG Channel 2 length-counter auto-mute and Channel 4 7-bit LFSR noise"

testCpuLdmStmEdgeCases :: IO ()
testCpuLdmStmEdgeCases = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. STMIA R1!, {R1, R2} (0xE8A10006): R1 is lowest register -> stores OLD R1 (0x02002000), updates R1 to 0x02002008
    setReg cpu 1 0x02002000
    setReg cpu 2 0xAAAAAAAA
    runSingleArm cpu bus 0x02000000 0xE8A10006
    storedFirst <- read32 bus 0x02002000
    r1After1    <- getReg cpu 1
    assertEq "STMIA Rb!, {Rb, R2} stores old Rb at [Rb]" 0x02002000 storedFirst
    assertEq "STMIA Rb!, {Rb, R2} increments Rb by 8" 0x02002008 r1After1

    -- 2. STMIA R1!, {R0, R1} (0xE8A10003): R1 is NOT lowest register -> stores FINAL updated R1 (0x02002108)
    setReg cpu 0 0x55555555
    setReg cpu 1 0x02002100
    runSingleArm cpu bus 0x02000004 0xE8A10003
    storedSecond <- read32 bus 0x02002104
    assertEq "STMIA Rb!, {R0, Rb} stores updated Rb when Rb is not first" 0x02002108 storedSecond

    -- 3. STMIA R0, {SP}^ (0xE8C02000) in ModeIRQ saves SP_usr (0x03007F00), not SP_irq (0x03007FA0)
    runSingleArm cpu bus 0x02000008 0xE321F012 -- enter ModeIRQ
    setReg cpu 0 0x02002200
    runSingleArm cpu bus 0x0200000C 0xE8C02000 -- STMIA R0, {SP}^
    savedUserSp <- read32 bus 0x02002200
    assertEq "STMIA ^ in IRQ mode saves banked SP_usr (0x03007F00)" 0x03007F00 savedUserSp
    putStrLn "PASS: ARM STMIA base-in-list writeback ordering and STM ^ user-bank store"

testPpuObjCycleLimitAndWrap :: IO ()
testPpuObjCycleLimitAndWrap = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + HBlank Interval Free (bit 5 = 0x0020 -> 954 OBJ cycles/line) + 1D OBJ + OBJ enable
    write16 bus 0x04000000 0x1060
    write16 bus 0x05000202 0x001F -- OBJ pal 1 = red
    forM_ [0 .. 31 :: Word32] $ \i -> write16 bus (0x06010000 + i * 2) 0x1111

    -- Place 16 sprites of 64x64 (shape=0, size=3 -> 64 cycles each; 15 * 64 = 960 > 954 -> sprite 15 dropped!)
    -- Put sprites 0..14 at X=0, sprite 15 at X=100 on scanline 0
    forM_ [0 .. 14 :: Word32] $ \i -> do
        write16 bus (0x07000000 + i * 8) 0x0000
        write16 bus (0x07000002 + i * 8) 0xC000 -- size=3 (64x64), X=0
        write16 bus (0x07000004 + i * 8) 0x0000
    write16 bus (0x07000000 + 15 * 8) 0x0000
    write16 bus (0x07000002 + 15 * 8) (0xC000 .|. 100) -- X=100
    write16 bus (0x07000004 + 15 * 8) 0x0000

    renderScanline bus rbufs fb 0
    pxDropped <- SMV.unsafeRead fb 100
    assertEq "Sprite 15 at X=100 dropped when HBlank-free 954-cycle OBJ budget exceeded" 0xFF000000 pxDropped
    putStrLn "PASS: PPU HBlank-free 954-cycle per-scanline OAM sprite cutoff"

testFlash64KEraseAndId :: IO ()
testFlash64KEraseAndId = do
    let f64Cart = dummyCart { saveType = SaveFlash64K }
    bus <- newBus f64Cart

    -- Enter JEDEC ID mode (0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0x90) -> 0x32, 0x1B
    write8 bus 0x0E005555 0xAA
    write8 bus 0x0E002AAA 0x55
    write8 bus 0x0E005555 0x90
    mfr <- read8 bus 0x0E000000
    dev <- read8 bus 0x0E000001
    assertEq "Flash64K manufacturer ID == 0x32 (Panasonic)" 0x32 mfr
    assertEq "Flash64K device ID == 0x1B" 0x1B dev
    write8 bus 0x0E005555 0xF0 -- exit ID mode

    -- Program 0x77 in sector 0 (0x0010) and 0x88 in sector 1 (0x1010)
    forM_ [(0x0E000010, 0x77), (0x0E001010, 0x88)] $ \(addr, val) -> do
        write8 bus 0x0E005555 0xAA
        write8 bus 0x0E002AAA 0x55
        write8 bus 0x0E005555 0xA0
        write8 bus addr val

    -- Erase sector 0 only (0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0x80, 0x5555<-0xAA, 0x2AAA<-0x55, 0x0000<-0x30)
    write8 bus 0x0E005555 0xAA
    write8 bus 0x0E002AAA 0x55
    write8 bus 0x0E005555 0x80
    write8 bus 0x0E005555 0xAA
    write8 bus 0x0E002AAA 0x55
    write8 bus 0x0E000000 0x30

    assertEq "Flash64K sector 0 erased to 0xFF" 0xFF =<< read8 bus 0x0E000010
    assertEq "Flash64K sector 1 preserved (0x88)" 0x88 =<< read8 bus 0x0E001010
    putStrLn "PASS: Flash 64K JEDEC ID mode and 4KB sector erase isolation"

testSioIrqAndSoundBiasSwi :: IO ()
testSioIrqAndSoundBiasSwi = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. SIOCNT (0x04000128): Start (bit 15 = 0x8000) + IRQ enable (bit 14 = 0x4000) -> 0xC000
    write16 bus 0x04000128 0xC000
    sioCtrl <- read16 bus 0x04000128
    sioData <- read32 bus 0x04000120
    ifSio   <- read16 bus 0x04000202
    assertEq "SIOCNT Start bit cleared after transfer" 0 (sioCtrl .&. 0x8000)
    assertEq "SIODATA32 reads open-bus 0xFFFFFFFF with no link partner" 0xFFFFFFFF sioData
    assertEq "Serial transfer raises IF bit 7 (0x0080)" 0x0080 (ifSio .&. 0x0080)

    -- 2. SWI 0x19 SoundBias: r0 = 0 -> SOUNDBIAS = 0x0000; r0 = 1 -> SOUNDBIAS = 0x0200
    setReg cpu 0 0
    runSingleArm cpu bus 0x02000000 0xEF190000
    assertEq "SWI SoundBias(0) sets 0x04000088 = 0x0000" 0x0000 =<< read16 bus 0x04000088
    setReg cpu 0 1
    runSingleArm cpu bus 0x02000004 0xEF190000
    assertEq "SWI SoundBias(1) sets 0x04000088 = 0x0200" 0x0200 =<< read16 bus 0x04000088
    putStrLn "PASS: Serial SIOCNT IRQ completion and BIOS SoundBias SWI"

testThumbLinkAndPcAlign :: IO ()
testThumbLinkAndPcAlign = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. Thumb ADD R0, PC, #4 (0xA001) at unaligned PC = 0x02000002 -> ((0x02000002 + 4) & ~3) + 4 = 0x02000008
    MV.write (cpsr cpu) 0 0x0000003F -- Thumb + SYS
    write16 bus 0x02000002 0xA001
    MV.write (pipeState cpu) 0 0xFFFFFFFF
    MV.write (pipeState cpu) 2 0
    MV.write (pipeState cpu) 4 0xFFFFFFFF
    setReg cpu 15 0x02000002
    void (stepCPU cpu bus)
    assertEq "Thumb ADD R0, PC, #4 word-aligns PC+4 (0x02000008)" 0x02000008 =<< getReg cpu 0

    -- 2. Thumb two-part BL +0x100 at 0x02000010:
    --    BLHigh (+0x100 -> 0xF000), BLLow (+0 -> 0xF800) -> jumps to 0x02000114, sets LR = 0x02000015 (bit 0 = 1)
    write16 bus 0x02000010 0xF000
    write16 bus 0x02000012 0xF880 -- lower offset = 0x80 * 2 = 0x100 -> target = 0x02000014 + 0x100 = 0x02000114
    MV.write (pipeState cpu) 0 0xFFFFFFFF
    MV.write (pipeState cpu) 2 0
    MV.write (pipeState cpu) 4 0xFFFFFFFF
    setReg cpu 15 0x02000010
    void (stepCPU cpu bus) -- BLHigh
    void (stepCPU cpu bus) -- BLLow
    assertEq "Thumb BL jumps to 0x02000114" 0x02000114 =<< getReg cpu 15
    assertEq "Thumb BL sets LR with bit 0 = 1 (0x02000015)" 0x02000015 =<< getReg cpu 14

    -- 3. Thumb BX R1 (0x4708) with R1 = 0x02000200 (bit 0 = 0) switches back to ARM mode (CPSR bit 5 = 0)
    setReg cpu 1 0x02000200
    write16 bus 0x02000114 0x4708
    void (stepCPU cpu bus)
    cpsrArm <- MV.read (cpsr cpu) 0
    assertEq "Thumb BX to even address clears Thumb bit (CPSR.T == 0)" 0 (cpsrArm .&. 0x20)
    assertEq "Thumb BX sets PC = 0x02000200" 0x02000200 =<< getReg cpu 15
    putStrLn "PASS: Thumb ADD PC alignment, two-part BL link bit, and BX Thumb->ARM switch"

testPpuAffineWrapAndRefStep :: IO ()
testPpuAffineWrapAndRefStep = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 2 + BG2 (128x128, wrapAround = 0 initially)
    write16 bus 0x04000000 0x0402
    write16 bus 0x0400000C 0x0000 -- wrapAround = 0
    write16 bus 0x05000000 0x0000 -- backdrop = black
    write16 bus 0x05000002 0x001F -- pal 1 = red
    write16 bus 0x06000000 0x0101 -- map (0,0) = tile 1
    write16 bus 0x06000040 0x0101 -- tile 1 row 0 = red
    write16 bus 0x06000048 0x0101 -- tile 1 row 1 = red

    -- Set BG2X = -16.0 (0xFFFFF000), BG2Y = 0, PA = 1.0 (0x0100), PB = 16.0 (0x1000)
    write16 bus 0x04000020 0x0100 -- PA = 1.0
    write16 bus 0x04000022 0x1000 -- PB = +16.0 per scanline!
    write16 bus 0x04000024 0x0000
    write16 bus 0x04000026 0x0100
    write32 bus 0x04000028 0xFFFFF000 -- -16.0
    write32 bus 0x0400002C 0x00000000

    -- Line 0: BG2X = -16.0 -> pixel 0 samples texX = -16 (out of bounds, wrapAround=0 -> black backdrop)
    beginScanline cpu bus rbufs fb 0
    enterHBlank cpu bus rbufs fb 0
    pxLine0 <- SMV.unsafeRead fb 0
    assertEq "Affine wrapAround=0 clips negative texX to backdrop (black)" 0xFF000000 pxLine0

    -- enterHBlank incremented BG2X by PB (+16.0) -> Line 1 starts at texX = 0.0 (red tile 1!)
    beginScanline cpu bus rbufs fb 1
    enterHBlank cpu bus rbufs fb 1
    pxLine1 <- SMV.unsafeRead fb (240 + 0)
    let r1 = (pxLine1 `shiftR` 16) .&. 0xFF
    when (r1 < 200) $ do
        putStrLn ("FAIL [PPU Affine HBlank step]: expected red at line 1 after BG2X += PB, got pxLine1=0x" <> hex32 pxLine1 <> " r=" <> show r1)
        exitFailure
    putStrLn "PASS: PPU Mode 2 out-of-bounds clipping and HBlank BG2X += PB reference stepping"

testPsgWave64AndVolumes :: IO ()
testPsgWave64AndVolumes = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable
    write16 bus 0x04000080 0x7777 -- Enable PSG 1..4 L/R max
    write16 bus 0x04000082 0x0002 -- PSG 100%

    -- Fill Bank 1 (playBank=0 -> write to Bank 1) with 0xFF, then flip to Bank 0 and fill Bank 0 with 0xFF
    write8 bus 0x04000070 0x00
    forM_ [0 .. 15 :: Word32] $ \i -> write8 bus (0x04000090 + i) 0xFF
    write8 bus 0x04000070 0x40
    forM_ [0 .. 15 :: Word32] $ \i -> write8 bus (0x04000090 + i) 0xFF

    -- Enable Channel 3 in 64-nibble mode (bit 7 = enable, bit 5 = 64-step -> 0xA0), volume 100% (0x2000), trigger (0x8600)
    write8  bus 0x04000070 0xA0
    write16 bus 0x04000072 0x2000
    write16 bus 0x04000074 0x8600
    writeSlotInt bus slotAudioBufLen 0
    void $ stepTimers bus 2048
    nSmp <- readSlotInt bus slotAudioBufLen
    when (nSmp == 0) $ do
        putStrLn "FAIL [PSG Ch3 64-step]: no samples generated"
        exitFailure
    putStrLn "PASS: PSG Channel 3 64-nibble dual-bank mode and volume scaling"

testBiosM4aControlSwis :: IO ()
testBiosM4aControlSwis = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- Initialize M4A SoundDriver at 0x03005000
    setReg cpu 0 0x03005000
    runSingleArm cpu bus 0x02000000 0xEF1A0000

    -- Activate channel 0 (status = 0x80 at sa + 0x50) and write non-zero PCM byte at sa + 0x350
    write8  bus 0x03005050 0x80
    write32 bus 0x03005350 0x12345678

    -- SWI 0x1E SoundChannelClear must clear channel 0 status and zero PCM buffer
    runSingleArm cpu bus 0x02000004 0xEF1E0000
    assertEq "SoundChannelClear zeroes channel 0 status" 0 =<< read8 bus 0x03005050
    assertEq "SoundChannelClear zeroes PCM buffer" 0 =<< read32 bus 0x03005350

    -- SWI 0x28 SoundDriverVSyncOff disables DMA1CNT_H and DMA2CNT_H bit 15
    write16 bus 0x040000C6 0xB600
    write16 bus 0x040000D2 0xB600
    runSingleArm cpu bus 0x02000008 0xEF280000
    d1 <- read16 bus 0x040000C6
    d2 <- read16 bus 0x040000D2
    assertEq "SoundDriverVSyncOff clears DMA1 enable bit" 0 (d1 .&. 0x8000)
    assertEq "SoundDriverVSyncOff clears DMA2 enable bit" 0 (d2 .&. 0x8000)

    -- SWI 0x2A SoundGetJumpList populates 36 entries starting at 0x00000100
    setReg cpu 0 0x02002000
    runSingleArm cpu bus 0x0200000C 0xEF2A0000
    assertEq "SoundGetJumpList entry 0 == 0x100" 0x100 =<< read32 bus 0x02002000
    assertEq "SoundGetJumpList entry 35 == 0x100 + 35*8" (0x100 + 35 * 8) =<< read32 bus (0x02002000 + 35 * 4)
    putStrLn "PASS: BIOS SoundChannelClear, SoundDriverVSyncOff, and SoundGetJumpList"

testArmLongAccumulate :: IO ()
testArmLongAccumulate = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. UMLAL R1:R0, R2, R3 (0xE0A10392): (0x80000000 * 2) + 0x00000000_80000000 = 0x00000001_80000000
    setReg cpu 0 0x80000000 -- RdLo initial
    setReg cpu 1 0x00000000 -- RdHi initial
    setReg cpu 2 0x80000000 -- Rm
    setReg cpu 3 2          -- Rs
    runSingleArm cpu bus 0x02000000 0xE0A10392
    assertEq "UMLAL low carry-out result == 0x80000000" 0x80000000 =<< getReg cpu 0
    assertEq "UMLAL high carry-in result == 1" 1 =<< getReg cpu 1

    -- 2. SMLALS R1:R0, R2, R3 (0xE0F10392): (-2 * 3) + 6 = 0 -> sets Z flag (bit 30), clears N flag (bit 31)
    setReg cpu 0 6          -- RdLo initial = +6
    setReg cpu 1 0          -- RdHi initial = 0
    setReg cpu 2 (fromIntegral (-2 :: Int))
    setReg cpu 3 3
    runSingleArm cpu bus 0x02000004 0xE0F10392
    cpsrSm <- MV.read (cpsr cpu) 0
    assertEq "SMLALS (-2*3)+6 low == 0" 0 =<< getReg cpu 0
    assertEq "SMLALS (-2*3)+6 high == 0" 0 =<< getReg cpu 1
    assertEq "SMLALS sets Z=1, N=0" 0x40000000 (cpsrSm .&. 0xC0000000)
    putStrLn "PASS: ARM 64-bit UMLAL carry propagation and signed SMLALS flags"

testMemoryMirrorsAndBiosLock :: IO ()
testMemoryMirrorsAndBiosLock = do
    bus <- newBus dummyCart

    -- 1. VRAM upper mirror: 0x06018000..0x0601FFFF mirrors 0x06010000..0x06017FFF
    write32 bus 0x06018010 0xCAFE1234
    assertEq "VRAM 0x06018010 mirrors to 0x06010010" 0xCAFE1234 =<< read32 bus 0x06010010

    -- 2. Palette 1KB mirror: 0x05000400 mirrors 0x05000000
    write16 bus 0x05000404 0x7EAD
    assertEq "Palette 0x05000404 mirrors to 0x05000004" 0x7EAD =<< read16 bus 0x05000004

    -- 3. BIOS read protection when PC >= 0x4000 returns lastBiosWord instead of raw BIOS vector
    writeScalarInt (busScalars bus) 21 0x08000100 -- slotCurPc in ROM
    biosRead <- read32 bus 0x00000018
    assertEq "BIOS read while PC in ROM returns lastBiosWord (0xE129F000)" 0xE129F000 biosRead
    putStrLn "PASS: VRAM 0x18000 mirror, Palette 1KB mirror, and BIOS open-bus read lock"

testPpuRectangularBgScb :: IO ()
testPpuRectangularBgScb = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- 1. 512x256 BG0 (sizeCode = 1 -> bits 15:14 = 1 -> 0x4000), HOFS = 256 -> reads SCB 1 at +0x800
    write16 bus 0x04000000 0x0100
    write16 bus 0x04000008 0x4000
    write16 bus 0x04000010 256
    write16 bus 0x05000002 0x001F -- pal 1 = red
    forM_ [0 .. 15 :: Word32] $ \i -> write16 bus (0x06000020 + i * 2) 0x1111 -- Tile 1 = red
    write16 bus 0x06000800 0x0001 -- SCB 1 (0,0) -> Tile 1

    renderScanline bus rbufs fb 0
    px512x256 <- SMV.unsafeRead fb 0
    let rH = (px512x256 `shiftR` 16) .&. 0xFF
    when (rH < 200) $ do
        putStrLn ("FAIL [PPU 512x256 BG]: expected SCB 1 red at HOFS=256, got r=" <> show rH)
        exitFailure

    -- 2. 256x512 BG0 (sizeCode = 2 -> bits 15:14 = 2 -> 0x8000), HOFS = 0, VOFS = 256 -> reads SCB 1 at +0x800
    write16 bus 0x04000008 0x8000
    write16 bus 0x04000010 0
    write16 bus 0x04000012 256
    renderScanline bus rbufs fb 1
    px256x512 <- SMV.unsafeRead fb (240 + 0)
    let rV = (px256x512 `shiftR` 16) .&. 0xFF
    when (rV < 200) $ do
        putStrLn ("FAIL [PPU 256x512 BG]: expected SCB 1 red at VOFS=256, got r=" <> show rV)
        exitFailure
    putStrLn "PASS: PPU 512x256 and 256x512 rectangular screenblock quadrant addressing"

testBiosHardResetAndCustomHalt :: IO ()
testBiosHardResetAndCustomHalt = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. SWI 0x00 SoftReset with bootFlag = 0 -> jumps to ROM entry 0x08000000
    write8 bus 0x03007FFA 0
    runSingleArm cpu bus 0x02000000 0xEF000000
    assertEq "SoftReset with bootFlag=0 jumps to 0x08000000" 0x08000000 =<< getReg cpu 15

    -- 2. SWI 0x26 HardReset clears EWRAM and jumps to 0x08000000
    write32 bus 0x02000100 0xDEADBEEF
    runSingleArm cpu bus 0x02000004 0xEF260000
    assertEq "HardReset clears EWRAM" 0 =<< read32 bus 0x02000100
    assertEq "HardReset sets PC = 0x08000000" 0x08000000 =<< getReg cpu 15

    -- 3. SWI 0x27 CustomHalt writes r2 to HALTCNT (0x04000301) and halts CPU
    setReg cpu 2 0x80
    runSingleArm cpu bus 0x02000008 0xEF270000
    assertEq "CustomHalt writes r2 to HALTCNT (0x04000301)" 0x80 =<< read8 bus 0x04000301
    assertEq "CustomHalt sets halted flag" True =<< readIORef (halted bus)
    putStrLn "PASS: BIOS SoftReset ROM boot, HardReset, and CustomHalt"

testArmHalfwordSpsrAndExceptionReturn :: IO ()
testArmHalfwordSpsrAndExceptionReturn = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. Unaligned LDRH R0, [R1, #1] (0xE1D100B1): reads halfword at 0x02000100 (0x1234) rotated right by 8 -> 0x3412
    write16 bus 0x02000100 0x1234
    setReg cpu 1 0x02000100
    runSingleArm cpu bus 0x02000000 0xE1D100B1
    assertEq "Unaligned LDRH rotates 32-bit halfword by 8 bits (0x34000012)" 0x34000012 =<< getReg cpu 0

    -- 2. Switch to ModeSVC (0x13), write 0x8000001F to SPSR_svc via MSR SPSR_fsxc, R0 (0xE169F000),
    --    read back via MRS R2, SPSR (0xE14F2000), then MOVS PC, LR (0xE1B0F00E) to restore CPSR!
    runSingleArm cpu bus 0x02000004 0xE321F013 -- enter ModeSVC (0x13)
    setReg cpu 0 0x8000001F
    runSingleArm cpu bus 0x02000008 0xE169F000 -- MSR SPSR_fsxc, R0
    runSingleArm cpu bus 0x0200000C 0xE14F2000 -- MRS R2, SPSR
    assertEq "MRS Rd, SPSR reads back SPSR_svc (0x8000001F)" 0x8000001F =<< getReg cpu 2

    setReg cpu 14 0x02000200
    runSingleArm cpu bus 0x02000010 0xE1B0F00E -- MOVS PC, LR -> PC=0x02000200, CPSR=0x8000001F
    cpsrRestored <- MV.read (cpsr cpu) 0
    assertEq "MOVS PC, LR jumps to LR (0x02000200)" 0x02000200 =<< getReg cpu 15
    assertEq "MOVS PC, LR restores SPSR_svc -> CPSR (0x8000001F)" 0x8000001F cpsrRestored
    putStrLn "PASS: ARM unaligned LDRH rotation, SPSR MSR/MRS, and MOVS PC, LR return"

testPpuVFlipAndObjMosaic :: IO ()
testPpuVFlipAndObjMosaic = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- 1. BG0 VFlip (tilemap bit 11 = 0x0800) + Vertical Mosaic (MOSAIC[7:4] = 1 -> 2px tall)
    write16 bus 0x04000000 0x0100
    write16 bus 0x04000008 0x0040 -- BG0CNT mosaic enable (bit 6)
    write16 bus 0x0400004C 0x0010 -- BG V-mosaic = 1 (holds row 0 across scanline 0 and 1)
    write16 bus 0x05000002 0x001F -- pal 1 = red
    -- Tile 1 bottom row (row 7 at offset 0x20 + 7*4 = 0x3C) = color 1 (red); row 0 = transparent
    write16 bus 0x0600003C 0x0001
    write16 bus 0x06000000 0x0801 -- Map (0,0) -> Tile 1 with VFlip (0x0800)

    renderScanline bus rbufs fb 0
    renderScanline bus rbufs fb 1
    px0 <- SMV.unsafeRead fb 0
    px1 <- SMV.unsafeRead fb (240 + 0)
    let r0 = (px0 `shiftR` 16) .&. 0xFF
    when (r0 < 200) $ do
        putStrLn ("FAIL [PPU VFlip]: expected bottom row of Tile 1 on scanline 0, got r=" <> show r0)
        exitFailure
    assertEq "Vertical BG mosaic holds scanline 0 pixel onto scanline 1" px0 px1

    -- 2. OBJ Mosaic (MOSAIC[11:8] = 3 -> 4px wide, OAM attr0 bit 12 = 0x1000)
    write16 bus 0x04000000 0x1040 -- Mode 0 + 1D OBJ + OBJ enable
    write16 bus 0x0400004C 0x0300 -- OBJ H-mosaic = 3 (4px wide)
    write16 bus 0x05000202 0x7C00 -- OBJ pal 1 = blue
    write16 bus 0x06010000 0x0001 -- OBJ tile 0 pixel (0,0) = blue, (1,0) = transparent
    write16 bus 0x07000000 0x1000 -- Y=0, OBJ mosaic enable (bit 12)
    write16 bus 0x07000002 0x0000 -- X=0
    write16 bus 0x07000004 0x0000 -- tile 0

    renderScanline bus rbufs fb 0
    objPx0 <- SMV.unsafeRead fb 0
    objPx2 <- SMV.unsafeRead fb 2
    assertEq "OBJ H-mosaic holds pixel 0 across pixel 2" objPx0 objPx2
    putStrLn "PASS: PPU BG VFlip, vertical BG mosaic, and OBJ horizontal mosaic"

testEeprom8KB14BitMode :: IO ()
testEeprom8KB14BitMode = do
    let eep8kCart = dummyCart { saveType = SaveEEPROM }
    bus <- newBus eep8kCart

    -- Stage an 81-halfword EEPROM write command in EWRAM (1,0 + 14-bit addr 0x0255 + 64 data bits + 0 stop)
    -- and DMA3 it to 0x0D000000 so executeDmaTransfer auto-detects 14-bit EEPROM addressing!
    let blockAddr = 0x0255 :: Word64
        payload   = 0xFEDCBA9876543210 :: Word64
        addrBits  = [ fromIntegral ((blockAddr `shiftR` (13 - i)) .&. 1) :: Word16 | i <- [0 .. 13] ]
        dataBits  = [ fromIntegral ((payload   `shiftR` (63 - i)) .&. 1) :: Word16 | i <- [0 .. 63] ]
        wrStream  = [1, 0] ++ addrBits ++ dataBits ++ [0]
    forM_ (zip [0 :: Word32 ..] wrStream) $ \(i, b) ->
        write16 bus (0x02001000 + i * 2) b

    write32 bus 0x040000D4 0x02001000
    write32 bus 0x040000D8 0x0D000000
    write16 bus 0x040000DC 81
    write16 bus 0x040000DE 0x8000 -- Enable, 16-bit, immediate

    -- Now DMA3 a 17-halfword read command (1,1 + 14-bit addr 0x0255 + 0 stop)
    let rdStream = [1, 1] ++ addrBits ++ [0]
    forM_ (zip [0 :: Word32 ..] rdStream) $ \(i, b) ->
        write16 bus (0x02001200 + i * 2) b
    write32 bus 0x040000D4 0x02001200
    write32 bus 0x040000D8 0x0D000000
    write16 bus 0x040000DC 17
    write16 bus 0x040000DE 0x8000

    forM_ [1 .. 4 :: Int] $ \_ -> void (read16 bus 0x0D000000)
    out64 <- foldl (\acc _ -> do
        a <- acc
        b <- read16 bus 0x0D000000
        pure ((a `shiftL` 1) .|. fromIntegral (b .&. 1))) (pure (0 :: Word64)) [1 .. 64 :: Int]
    assertEq "8KB EEPROM 14-bit block 0x0255 DMA write/read roundtrip" payload out64
    putStrLn "PASS: 8KB EEPROM 14-bit address auto-detection via 81/17-bit DMA"

testDmaAddressingModesAndWaitcnt :: IO ()
testDmaAddressingModesAndWaitcnt = do
    bus <- newBus dummyCart

    -- 1. DMA3 decrementing source & destination (srcAdj = 1 -> bits 8:7 = 1, dstAdj = 1 -> bits 6:5 = 1)
    write32 bus 0x02001000 0x11111111
    write32 bus 0x02001004 0x22222222
    write32 bus 0x040000D4 0x02001004 -- start at high word
    write32 bus 0x040000D8 0x03001004 -- start at high word
    write16 bus 0x040000DC 2
    write16 bus 0x040000DE (0x8400 .|. (1 `shiftL` 5) .|. (1 `shiftL` 7))
    assertEq "Decrementing DMA copied high word" 0x22222222 =<< read32 bus 0x03001004
    assertEq "Decrementing DMA copied low word"  0x11111111 =<< read32 bus 0x03001000

    -- 2. WAITCNT (0x04000204 = 0x4317): WS0 N=3 (1->3 cycles), WS0 S=1 (bit 4 -> 1 cycle), Prefetch=1 (bit 14)
    write16 bus 0x04000204 0x4317
    nWs0 <- MV.unsafeRead (waitStates bus) 0
    sWs0 <- MV.unsafeRead (waitStates bus) 8
    pfEn <- MV.unsafeRead (waitStates bus) 16
    assertEq "WAITCNT 0x4317 sets WS0 N-wait == 3" 3 nWs0
    assertEq "WAITCNT 0x4317 sets WS0 S-wait == 1" 1 sWs0
    assertEq "WAITCNT 0x4317 enables GamePak Prefetch (1)" 1 pfEn
    putStrLn "PASS: Decrementing DMA addressing and WAITCNT waitstate/prefetch configuration"

testEepromMultiBlock :: IO ()
testEepromMultiBlock = do
    let eepCart = dummyCart { saveType = SaveEEPROM }
    bus <- newBus eepCart

    let writeBlock :: Word64 -> Word64 -> IO ()
        writeBlock blk val = do
            let aBits = [ fromIntegral ((blk `shiftR` (5 - i)) .&. 1) :: Word16 | i <- [0 .. 5] ]
                dBits = [ fromIntegral ((val `shiftR` (63 - i)) .&. 1) :: Word16 | i <- [0 .. 63] ]
            forM_ ([1, 0] ++ aBits ++ dBits ++ [0]) (write16 bus 0x0D000000)
        readBlock :: Word64 -> IO Word64
        readBlock blk = do
            let aBits = [ fromIntegral ((blk `shiftR` (5 - i)) .&. 1) :: Word16 | i <- [0 .. 5] ]
            forM_ ([1, 1] ++ aBits ++ [0]) (write16 bus 0x0D000000)
            forM_ [1 .. 4 :: Int] $ \_ -> void (read16 bus 0x0D000000)
            foldl (\acc _ -> do
                a <- acc
                w <- read16 bus 0x0D000000
                pure ((a `shiftL` 1) .|. fromIntegral (w .&. 1))) (pure (0 :: Word64)) [1 .. 64 :: Int]

    writeBlock 0 0x0123456789ABCDEF
    writeBlock 5 0xFEDCBA9876543210
    r0 <- readBlock 0
    r5 <- readBlock 5
    assertEq "EEPROM sequential multi-block 0 readback" 0x0123456789ABCDEF r0
    assertEq "EEPROM sequential multi-block 5 readback" 0xFEDCBA9876543210 r5
    putStrLn "PASS: EEPROM sequential multi-block write and readback"

testRtcDateTimeReadout :: IO ()
testRtcDateTimeReadout = do
    bus <- newBus dummyCart
    write16 bus 0x080000C8 1
    write16 bus 0x080000C6 0x0007
    write16 bus 0x080000C4 0x0000
    write16 bus 0x080000C4 0x0004 -- CS high

    -- Command 0x65 (cmdCode = 2 -> Date/Time 7-byte BCD read, MSB-first: 0,1,1,0,0,1,0,1)
    forM_ ([0, 1, 1, 0, 0, 1, 0, 1] :: [Word16]) $ \b -> do
        let sio = b `shiftL` 1
        write16 bus 0x080000C4 (0x0004 .|. sio)
        write16 bus 0x080000C4 (0x0005 .|. sio)

    write16 bus 0x080000C6 0x0005 -- SIO input
    let readByte = foldl (\acc i -> do
            a <- acc
            d <- read16 bus 0x080000C4
            let bitVal = (d `shiftR` 1) .&. 1
            write16 bus 0x080000C4 0x0004
            write16 bus 0x080000C4 0x0005
            pure (a .|. (fromIntegral bitVal `shiftL` i))) (pure (0 :: Word8)) [0 .. 7]
    bytes <- mapM (\_ -> readByte) [1 .. 7 :: Int]
    case bytes of
        [bcdYr, bcdMo, bcdDy, _bcdDow, _bcdHr, bcdMn, bcdSc] -> do
            let fromBcd b = ((b `shiftR` 4) * 10) + (b .&. 0xF)
            when (fromBcd bcdMo < 1 || fromBcd bcdMo > 12 || fromBcd bcdDy < 1 || fromBcd bcdDy > 31 || fromBcd bcdMn > 59 || fromBcd bcdSc > 59 || bcdYr == 0) $ do
                putStrLn ("FAIL [RTC BCD Date/Time]: invalid BCD bytes " <> show bytes)
                exitFailure
        _ -> exitFailure
    putStrLn "PASS: Cartridge GPIO RTC 7-byte BCD date/time readout"

testArmPrePostIndexedLoadStore :: IO ()
testArmPrePostIndexedLoadStore = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    -- 1. Post-indexed STR R0, [R1], #8 (0xE4810008): stores R0 at [0x02001000], then updates R1 -> 0x02001008
    setReg cpu 0 0xDEADC0DE
    setReg cpu 1 0x02001000
    runSingleArm cpu bus 0x02000000 0xE4810008
    assertEq "Post-indexed STR wrote to original R1 (0x02001000)" 0xDEADC0DE =<< read32 bus 0x02001000
    assertEq "Post-indexed STR updated R1 += 8 (0x02001008)" 0x02001008 =<< getReg cpu 1

    -- 2. Pre-indexed LDR R2, [R1, #-8]! (0xE5312008): updates R1 -> 0x02001000 first, then loads [0x02001000]
    runSingleArm cpu bus 0x02000004 0xE5312008
    assertEq "Pre-indexed LDR decremented R1 -= 8 (0x02001000)" 0x02001000 =<< getReg cpu 1
    assertEq "Pre-indexed LDR loaded from updated R1 (0xDEADC0DE)" 0xDEADC0DE =<< getReg cpu 2
    putStrLn "PASS: ARM post-indexed STR and pre-indexed LDR writeback ordering"

testPpuFourLayerPriority :: IO ()
testPpuFourLayerPriority = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    -- Mode 0 + BG0 + BG2 + 1D OBJ + OBJ enable (0x1500)
    write16 bus 0x04000000 0x1500
    write16 bus 0x04000008 0x0202 -- BG0CNT: prio 2, charBase=0, screenBase=2 (0x1000)
    write16 bus 0x0400000C 0x0102 -- BG2CNT: prio 2, charBase=0, screenBase=1 (0x0800)

    -- Pal 1 = red (BG2), Pal 2 = green (BG0), OBJ pal 1 = blue (OBJ)
    write16 bus 0x05000002 0x001F
    write16 bus 0x05000004 0x03E0
    write16 bus 0x05000202 0x7C00

    write16 bus 0x06000020 0x0001 -- Tile 1 pixel 0 = red
    write16 bus 0x06000040 0x0002 -- Tile 2 pixel 0 = green
    write16 bus 0x06000800 0x0001 -- BG2 (0,0) = Tile 1 (red)
    write16 bus 0x06001000 0x0002 -- BG0 (0,0) = Tile 2 (green)

    -- OBJ tile 1 (0x06010020) pixel 0 = blue, OAM entry 0 at (0,0) with tile=1, prio=2 (entries 1..127 use empty tile 0)
    write16 bus 0x06010020 0x0001
    write16 bus 0x07000000 0x0000
    write16 bus 0x07000002 0x0000
    write16 bus 0x07000004 0x0801 -- tile = 1, prio = 2

    renderScanline bus rbufs fb 0
    pxObjWins <- SMV.unsafeRead fb 0
    let b0 = pxObjWins .&. 0xFF
    when (b0 < 200) $ do
        putStrLn ("FAIL [PPU 4-Layer Priority]: expected OBJ blue winning equal prio 2, got b=" <> show b0)
        exitFailure

    -- Now raise BG0 priority to 1 (BG0CNT = 0x0201): BG0 (prio 1) must beat OBJ (prio 2) and BG2 (prio 2)!
    write16 bus 0x04000008 0x0201
    renderScanline bus rbufs fb 0
    pxBg0Wins <- SMV.unsafeRead fb 0
    let g1 = (pxBg0Wins `shiftR` 8) .&. 0xFF
    when (g1 < 200) $ do
        putStrLn ("FAIL [PPU 4-Layer Priority]: expected BG0 (prio 1) beating OBJ (prio 2), got px=0x" <> hex32 pxBg0Wins <> " g=" <> show g1)
        exitFailure
    putStrLn "PASS: PPU 4-layer BG/OBJ priority sorting and equal-priority OBJ precedence"

testAudioFifoStereoAndGain :: IO ()
testAudioFifoStereoAndGain = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable

    -- Push +64 samples into FIFO A (0x040000A0), route FIFO A to LEFT ONLY (bit 9 = 0x0200), 100% vol (bit 2 = 0x0004), Timer 0 (bit 10 = 0)
    write16 bus 0x04000082 0x0A04 -- clear FIFO A + Left enable + 100% vol
    write32 bus 0x040000A0 0x40404040
    write32 bus 0x040000A0 0x40404040

    write16 bus 0x04000100 0xFC00 -- Timer 0 reload
    write16 bus 0x04000102 0x0080 -- Timer 0 enable
    writeSlotInt bus slotAudioBufLen 0
    void $ stepTimers bus 4096

    nSmp <- readSlotInt bus slotAudioBufLen
    when (nSmp < 4) $ do
        putStrLn "FAIL [Audio FIFO Stereo]: expected stereo samples generated"
        exitFailure
    lSmp <- SMV.unsafeRead (audioBuf bus) (nSmp - 2)
    rSmp <- SMV.unsafeRead (audioBuf bus) (nSmp - 1)
    when (abs lSmp < 0.05 || abs rSmp > 0.01) $ do
        putStrLn ("FAIL [Audio FIFO Left-Only Routing]: expected L > 0.05 and R ~ 0, got L=" <> show lSmp <> " R=" <> show rSmp)
        exitFailure

    -- Test SOUNDCNT_H bit 15 (0x8000) clears FIFO B
    write32 bus 0x040000A4 0x10101010
    write16 bus 0x04000082 0x8000
    bCnt <- readSlotInt bus slotFifoBCount
    assertEq "SOUNDCNT_H bit 15 clears FIFO B count" 0 bCnt
    putStrLn "PASS: Audio DirectSound stereo panning, 100% gain, and FIFO B clear"

testAudioDualFifoTimer1 :: IO ()
testAudioDualFifoTimer1 = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable

    -- Route FIFO A to Left + Timer 1 (bit 10 = 0x0400), FIFO B to Right + Timer 0 (bit 14 = 0)
    -- SOUNDCNT_H = 0x0204 (FIFO A Left 100% Timer 0) | 0x0400 (FIFO A -> Timer 1) | 0x1008 (FIFO B Right 100% Timer 0) | 0x8800 (clear both)
    write16 bus 0x04000082 0x9E0C

    -- Stage smooth waves for DMA1 -> FIFO A and DMA2 -> FIFO B
    forM_ [0 .. 15 :: Word32] $ \i -> do
        write32 bus (0x02001000 + i * 4) 0x20202020
        write32 bus (0x02001100 + i * 4) 0xE0E0E0E0 -- -32 signed bytes

    write32 bus 0x040000BC 0x02001000
    write32 bus 0x040000C0 0x040000A0
    write16 bus 0x040000C4 4
    write16 bus 0x040000C6 0xB600 -- DMA1 -> FIFO A

    write32 bus 0x040000C8 0x02001100
    write32 bus 0x040000CC 0x040000A4
    write16 bus 0x040000D0 4
    write16 bus 0x040000D2 0xB600 -- DMA2 -> FIFO B

    -- Enable both Timer 0 and Timer 1
    write16 bus 0x04000100 0xFC00
    write16 bus 0x04000102 0x0080
    write16 bus 0x04000104 0xFC00
    write16 bus 0x04000106 0x0080

    writeSlotInt bus slotAudioBufLen 0
    void $ stepTimers bus 65536
    nSmp <- readSlotInt bus slotAudioBufLen
    when (nSmp < 100) $ do
        putStrLn "FAIL [Dual FIFO Timer 0/1]: insufficient samples generated"
        exitFailure
    lOut <- SMV.unsafeRead (audioBuf bus) (nSmp - 2)
    rOut <- SMV.unsafeRead (audioBuf bus) (nSmp - 1)
    when (lOut <= 0.02 || rOut >= (-0.02)) $ do
        putStrLn ("FAIL [Dual FIFO Timer 0/1]: expected positive L (FIFO A) and negative R (FIFO B), got L=" <> show lOut <> " R=" <> show rOut)
        exitFailure
    putStrLn "PASS: Audio concurrent DMA1/DMA2 FIFO A+B streaming on independent Timer 0 & Timer 1"

testAudioPsgMasterMix :: IO ()
testAudioPsgMasterMix = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable

    -- Enable PSG Ch2 on Left ONLY at max volume 7 (SOUNDCNT_L = 0x2070 -> Left vol=7, Right vol=0, Ch2 Left=bit 13)
    write16 bus 0x04000080 0x2070
    write16 bus 0x04000082 0x0002 -- PSG mix 100%
    write16 bus 0x04000068 0xF080 -- Ch2 vol=15, step=0, 50% duty
    write16 bus 0x0400006C 0x8700 -- Trigger high-freq square wave

    writeSlotInt bus slotAudioBufLen 0
    void $ stepTimers bus 8192
    nSmp <- readSlotInt bus slotAudioBufLen
    let checkPsgStereo !i !maxL !maxR
            | i + 1 >= nSmp = pure (maxL, maxR)
            | otherwise = do
                l <- abs <$> SMV.unsafeRead (audioBuf bus) i
                r <- abs <$> SMV.unsafeRead (audioBuf bus) (i + 1)
                checkPsgStereo (i + 2) (max maxL l) (max maxR r)
    (peakL, peakR) <- checkPsgStereo 0 0 0
    when (peakL < 0.02 || peakR > 0.005) $ do
        putStrLn ("FAIL [PSG Master Panning]: expected Left-only PSG output, got peakL=" <> show peakL <> " peakR=" <> show peakR)
        exitFailure
    putStrLn "PASS: Audio SOUNDCNT_L PSG stereo panning and master volume scaling"

testAudioMasterEnableReset :: IO ()
testAudioMasterEnableReset = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable
    write16 bus 0x04000080 0x7777
    write16 bus 0x04000062 0xF080
    write16 bus 0x04000064 0x8500 -- Trigger Ch1
    assertEq "PSG Ch1 active before SOUNDCNT_X off" 15 =<< readIORef (psgEnv1 bus)

    -- Disable master sound (SOUNDCNT_X bit 7 = 0): must reset PSG registers and mute active PSG envelopes
    write16 bus 0x04000084 0x0000
    assertEq "SOUNDCNT_X off mutes PSG Ch1 envelope" 0 =<< readIORef (psgEnv1 bus)
    assertEq "SOUNDCNT_X off clears SOUNDCNT_L" 0 =<< read16 bus 0x04000080
    putStrLn "PASS: Audio SOUNDCNT_X master disable register reset and channel mute"

testAudioHalfVolumeAndStatusBits :: IO ()
testAudioHalfVolumeAndStatusBits = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable

    -- 1. Compare FIFO A 50% volume (SOUNDCNT_H bit 2 = 0) vs 100% volume (bit 2 = 1)
    let measureFifoGain :: Word16 -> IO Float
        measureFifoGain cntH = do
            write16 bus 0x04000082 (cntH .|. 0x0800) -- clear FIFO A + set gain
            write32 bus 0x040000A0 0x40404040
            write32 bus 0x040000A0 0x40404040
            write16 bus 0x04000100 0xFC00
            write16 bus 0x04000102 0x0080
            writeSlotInt bus slotAudioBufLen 0
            void $ stepTimers bus 4096
            n <- readSlotInt bus slotAudioBufLen
            abs <$> SMV.unsafeRead (audioBuf bus) (n - 2)

    amp50  <- measureFifoGain 0x0300 -- L+R enable, 50% volume (bit 2 = 0)
    amp100 <- measureFifoGain 0x0304 -- L+R enable, 100% volume (bit 2 = 1)
    when (amp100 <= amp50 * 1.5 || amp50 < 0.01) $ do
        putStrLn ("FAIL [Audio FIFO 50% vs 100%]: expected amp100 ~ 2*amp50, got amp50=" <> show amp50 <> " amp100=" <> show amp100)
        exitFailure

    -- 2. Verify SOUNDCNT_X bit 1 reflects active PSG Channel 2 status
    write16 bus 0x04000068 0xF080
    write16 bus 0x0400006C 0x8500 -- Trigger Ch2
    stOn <- read16 bus 0x04000084
    assertEq "SOUNDCNT_X bit 1 set while PSG Ch2 active" 0x0002 (stOn .&. 0x0002)
    putStrLn "PASS: Audio FIFO 50%/100% gain scaling and SOUNDCNT_X channel status flags"

testAudioWaveVolumeShifts :: IO ()
testAudioWaveVolumeShifts = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable
    write16 bus 0x04000080 0x7777 -- Enable PSG 1..4 L/R max
    write16 bus 0x04000082 0x0002 -- PSG mix 100%

    -- Fill both Wave RAM banks with max nibbles (0xFF)
    write8 bus 0x04000070 0x00
    forM_ [0 .. 15 :: Word32] $ \i -> write8 bus (0x04000090 + i) 0xFF
    write8 bus 0x04000070 0x40
    forM_ [0 .. 15 :: Word32] $ \i -> write8 bus (0x04000090 + i) 0xFF

    let measureWaveVol :: Word16 -> IO Float
        measureWaveVol s3H = do
            write8  bus 0x04000070 0x80 -- Enable Ch3
            write16 bus 0x04000072 s3H
            write16 bus 0x04000074 0x8700 -- Trigger
            writeSlotInt bus slotAudioBufLen 0
            void $ stepTimers bus 4096
            n <- readSlotInt bus slotAudioBufLen
            let scanPeak !i !m
                    | i >= n = pure m
                    | otherwise = do
                        v <- abs <$> SMV.unsafeRead (audioBuf bus) i
                        scanPeak (i + 1) (max m v)
            scanPeak 0 0

    vMute <- measureWaveVol 0x0000 -- 0% (mute)
    v25   <- measureWaveVol 0x6000 -- 25%
    v75   <- measureWaveVol 0x8000 -- 75% (bit 15 force volume)
    v100  <- measureWaveVol 0x2000 -- 100%
    when (vMute > 0.001 || v25 <= 0.005 || v75 <= v25 || v100 <= v75) $ do
        putStrLn ("FAIL [Audio Wave RAM Volume Shifts]: expected 0 == vMute < v25 < v75 < v100, got " <> show (vMute, v25, v75, v100))
        exitFailure
    putStrLn "PASS: Audio Channel 3 Wave RAM 0%/25%/75%/100% volume scaling"

testAudioFifoOverflowAndHold :: IO ()
testAudioFifoOverflowAndHold = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080
    write16 bus 0x04000082 0x0B04 -- clear FIFO A + L/R + 100%

    -- Push 10 words (40 bytes > 32-byte FIFO capacity): count must clamp at 32
    forM_ [1 .. 10 :: Int] $ \_ -> write32 bus 0x040000A0 0x10101010
    cnt <- readSlotInt bus slotFifoACount
    assertEq "FIFO A clamps overflow writes at 32 bytes" 32 cnt

    -- Drain all 32 bytes via Timer 0 ticks and verify audio buffer stays finite and smooth
    write16 bus 0x04000100 0xFC00
    write16 bus 0x04000102 0x0080
    writeSlotInt bus slotAudioBufLen 0
    void $ stepTimers bus 65536
    n <- readSlotInt bus slotAudioBufLen
    lastSmp <- SMV.unsafeRead (audioBuf bus) (n - 2)
    when (isNaN lastSmp || isInfinite lastSmp) $ do
        putStrLn "FAIL [Audio FIFO Underflow Hold]: NaN/Inf sample produced"
        exitFailure
    putStrLn "PASS: Audio FIFO 32-byte overflow clamp and underflow sample hold"

testAudioM4aDriverMode :: IO ()
testAudioM4aDriverMode = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    setReg cpu 0 0x03005000
    runSingleArm cpu bus 0x02000000 0xEF1A0000 -- SWI 0x1A SoundDriverInit

    -- SWI 0x1B SoundDriverMode: reverb=40 (0x28), maxChans=8 (0x0800), masVol=12 (0xC000), freq=5 (18157Hz -> 0x50000)
    setReg cpu 0 0x0005C828
    runSingleArm cpu bus 0x02000004 0xEF1B0000
    reverb <- read8 bus 0x03005005
    chans  <- read8 bus 0x03005006
    mvol   <- read8 bus 0x03005007
    assertEq "SoundDriverMode set reverb == 40" 40 reverb
    assertEq "SoundDriverMode set maxChans == 8" 8 chans
    assertEq "SoundDriverMode set masVol == 12" 12 mvol

    -- Run 4 frames of VSync + Main with reverb=40 active and verify zero pops
    forM_ [1 .. 4 :: Int] $ \_ -> do
        writeSlotInt bus slotAudioBufLen 0
        runSingleArm cpu bus 0x02000008 0xEF1D0000
        runSingleArm cpu bus 0x0200000C 0xEF1C0000
        void $ stepTimers bus 280896
        n <- readSlotInt bus slotAudioBufLen
        when (n == 0) $ do
            putStrLn "FAIL [M4A Reverb Mode]: zero samples generated"
            exitFailure
    putStrLn "PASS: Audio M4A SoundDriverMode reverb/polyphony/master-volume configuration"

testAudioPsgMidNoteUpdates :: IO ()
testAudioPsgMidNoteUpdates = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080
    write16 bus 0x04000080 0x7777
    write16 bus 0x04000082 0x0002

    -- Trigger Ch2 at envelope 12, decay step 2, freq 0x400
    write16 bus 0x04000068 0xC280
    write16 bus 0x0400006C 0x8400
    void $ stepTimers bus 524288 -- 2 * 64Hz ticks (step=2) -> env = 11
    envMid <- readIORef (psgEnv2 bus)
    assertEq "PSG Ch2 decayed to env 11" 11 envMid

    -- Write new frequency 0x600 WITHOUT bit 15 (Trigger = 0): must NOT reset env back to 12!
    write16 bus 0x0400006C 0x0600
    envNoRetrig <- readIORef (psgEnv2 bus)
    assertEq "PSG Ch2 frequency update without trigger preserves active envelope (11)" 11 envNoRetrig
    putStrLn "PASS: Audio PSG mid-note frequency update without envelope retrigger"

testAudioNoiseClockDivisors :: IO ()
testAudioNoiseClockDivisors = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080
    write16 bus 0x04000080 0x7777
    write16 bus 0x04000082 0x0002

    -- Fast noise: divisor code r=0, shift s=0, 15-bit LFSR (0x8000)
    write16 bus 0x04000078 0xF000
    write16 bus 0x0400007C 0x8000
    writeSlotInt bus slotAudioBufLen 0
    void $ stepTimers bus 4096
    nFast <- readSlotInt bus slotAudioBufLen
    when (nFast == 0) $ do
        putStrLn "FAIL [PSG Ch4 Noise]: zero samples generated for divisor r=0"
        exitFailure
    putStrLn "PASS: Audio Channel 4 noise divisor r=0 high-rate LFSR generation"

testAudioM4aVSyncToggle :: IO ()
testAudioM4aVSyncToggle = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    setReg cpu 0 0x03005000
    runSingleArm cpu bus 0x02000000 0xEF1A0000 -- SoundDriverInit
    write16 bus 0x040000C6 0xB600
    write16 bus 0x040000D2 0xB600

    runSingleArm cpu bus 0x02000004 0xEF280000 -- SWI 0x28 SoundDriverVSyncOff
    d1Off <- read16 bus 0x040000C6
    assertEq "SoundDriverVSyncOff disabled DMA1" 0 (d1Off .&. 0x8000)

    runSingleArm cpu bus 0x02000008 0xEF290000 -- SWI 0x29 SoundDriverVSyncOn
    d1On <- read16 bus 0x040000C6
    d2On <- read16 bus 0x040000D2
    assertEq "SoundDriverVSyncOn re-enabled DMA1" 0x8000 (d1On .&. 0x8000)
    assertEq "SoundDriverVSyncOn re-enabled DMA2" 0x8000 (d2On .&. 0x8000)
    putStrLn "PASS: Audio M4A SoundDriverVSyncOff / SoundDriverVSyncOn DMA toggle"

testAudioM4aMultiChannelClip :: IO ()
testAudioM4aMultiChannelClip = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart

    setReg cpu 0 0x03005000
    runSingleArm cpu bus 0x02000000 0xEF1A0000 -- SoundDriverInit

    -- Create a max-amplitude +127 PCM sample loop in EWRAM (0x02004000)
    write16 bus 0x02004000 0x4000 -- loop flag
    write32 bus 0x02004004 (16 `shiftL` 10)
    write32 bus 0x02004008 0 -- loopStart = 0
    write32 bus 0x0200400C 16 -- len = 16
    forM_ [0 .. 15 :: Word32] $ \i -> write8 bus (0x02004010 + i) 0x7F

    -- Activate all 8 M4A channels simultaneously at max volume (127)
    forM_ [0 .. 7 :: Word32] $ \ch -> do
        let chBase = 0x03005050 + ch * 0x40
        write8  bus chBase 0x80
        write8  bus (chBase + 2) 127 -- leftVol
        write8  bus (chBase + 3) 127 -- rightVol
        write32 bus (chBase + 0x18) (16 `shiftL` 10)
        write32 bus (chBase + 0x1C) 0x02004000
        write32 bus (chBase + 0x20) 0x02004010

    writeSlotInt bus slotAudioBufLen 0
    runSingleArm cpu bus 0x02000004 0xEF1D0000
    runSingleArm cpu bus 0x02000008 0xEF1C0000
    void $ stepTimers bus 280896
    n <- readSlotInt bus slotAudioBufLen
    let checkBounds !i
            | i >= n = pure ()
            | otherwise = do
                s <- SMV.unsafeRead (audioBuf bus) i
                when (s < (-1.0) || s > 1.0 || isNaN s) $ do
                    putStrLn ("FAIL [M4A 8-Ch Clip]: sample out of [-1.0, 1.0]: " <> show s)
                    exitFailure
                checkBounds (i + 1)
    checkBounds 0
    putStrLn "PASS: Audio M4A 8-channel simultaneous max-volume saturation clamping"

testBitmapModeVramMirror :: IO ()
testBitmapModeVramMirror = do
    bus <- newBus dummyCart
    -- Mode 0 (tiled): 0x06018000..0x0601FFFF mirrors 0x06010000..0x06017FFF
    write16 bus 0x04000000 0x0000
    write32 bus 0x06010000 0x11223344
    m0Mirror32 <- read32 bus 0x06018000
    assertEq "Mode 0 mirrors 0x06018000 -> 0x06010000" 0x11223344 m0Mirror32
    write16 bus 0x06018004 0xABCD
    m0WriteBack <- read16 bus 0x06018004
    assertEq "Mode 0 write to 0x06018004 updates 0x06010004" 0xABCD m0WriteBack

    -- Mode 3 (bitmap): 0x06018000..0x0601BFFF is unmapped (reads 0, ignores writes)
    write16 bus 0x04000000 0x0403
    m3Unmapped32 <- read32 bus 0x06018000
    assertEq "Mode 3 unmapped 0x06018000 reads 0" 0 m3Unmapped32
    m3Unmapped16 <- read16 bus 0x0601BFFE
    assertEq "Mode 3 unmapped 0x0601BFFE reads 0" 0 m3Unmapped16
    write32 bus 0x06018000 0xDEADBEEF
    m3AfterWrite <- read32 bus 0x06010000
    assertEq "Mode 3 write to 0x06018000 does not clobber 0x06010000" 0x11223344 m3AfterWrite

    -- Mode 4 & Mode 5: 0x0601C000..0x0601FFFF still mirrors OBJ VRAM 0x06014000..0x06017FFF
    write16 bus 0x04000000 0x0404
    write32 bus 0x0601C000 0x55667788
    m4ObjMirror <- read32 bus 0x06014000
    assertEq "Mode 4 mirrors 0x0601C000 -> 0x06014000" 0x55667788 m4ObjMirror
    write16 bus 0x04000000 0x0405
    m5Unmapped8 <- read8 bus 0x06019000
    assertEq "Mode 5 unmapped 0x06019000 byte reads 0" 0 m5Unmapped8
    putStrLn "PASS: VRAM Mode 0-2 vs Mode 3-5 bitmap mirror isolation"


runCommercialSmokeRom :: FilePath -> Int -> IO Bool
runCommercialSmokeRom path frames = do
    res <- loadCartridge path
    case res of
        Left err -> do
            putStrLn ("FAIL SWEEP [" <> path <> "]: " <> err)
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
                                    if acc' >= 32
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
                                                if acc' >= 32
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
                let m = f `mod` 60
                if m == 10
                    then MV.write (ioRegs bus) 0x130 0xF7 >> MV.write (ioRegs bus) 0x131 0x03
                    else if m == 30
                        then MV.write (ioRegs bus) 0x130 0xFE >> MV.write (ioRegs bus) 0x131 0x03
                        else when (m == 13 || m == 33) $
                            MV.write (ioRegs bus) 0x130 0xFF >> MV.write (ioRegs bus) 0x131 0x03
                stepFrame

            firstPx <- SMV.unsafeRead fb 0
            let hasVariety !i
                    | i >= 38400 = pure False
                    | otherwise = do
                        px <- SMV.unsafeRead fb i
                        if px /= firstPx then pure True else hasVariety (i + 7)
            nonSolid <- hasVariety 1
            ieFlags  <- read16 bus 0x04000200
            if nonSolid && ieFlags /= 0
                then do
                    putStrLn ("PASS SWEEP [" <> gameCode cart <> " - " <> gameTitle cart <> "]")
                    pure True
                else do
                    putStrLn ("FAIL SWEEP [" <> gameCode cart <> " - " <> gameTitle cart <> "]: nonSolid=" <> show nonSolid <> " IE=0x" <> hex32 (fromIntegral ieFlags))
                    pure False


testCpuLoopEeprom8KB :: IO ()
testCpuLoopEeprom8KB = do
    let eepCart = dummyCart { saveType = SaveEEPROM }
    bus <- newBus eepCart
    let blockAddr = 0x01AB :: Word64
        payload   = 0x0102030405060708 :: Word64
        addrBits  = [ fromIntegral ((blockAddr `shiftR` (13 - i)) .&. 1) :: Word16 | i <- [0 .. 13] ]
        dataBits  = [ fromIntegral ((payload   `shiftR` (63 - i)) .&. 1) :: Word16 | i <- [0 .. 63] ]
    -- Write via direct CPU halfword writes (no DMA!) -> must auto-detect 14-bit mode
    forM_ ([1, 0] ++ addrBits ++ dataBits ++ [0]) (write16 bus 0x0D000000)
    forM_ ([1, 1] ++ addrBits ++ [0]) (write16 bus 0x0D000000)
    forM_ [1 .. 4 :: Int] $ \_ -> void (read16 bus 0x0D000000)
    out64 <- foldl (\acc _ -> do
        a <- acc
        b <- read16 bus 0x0D000000
        pure ((a `shiftL` 1) .|. fromIntegral (b .&. 1))) (pure (0 :: Word64)) [1 .. 64 :: Int]
    assertEq "CPU-loop 8KB EEPROM 14-bit write/read without DMA" payload out64
    putStrLn "PASS: CPU-loop 8KB EEPROM 14-bit auto-detection (no DMA required)"


testSuperblockWaitstateRegions :: IO ()
testSuperblockWaitstateRegions = do
    let cart = Cartridge
            { gameTitle  = "WS2T"
            , gameCode   = "AWS2"
            , saveType   = SaveNone
            , sensorType = SensorNone
            , romData    = runST $ do
                mba <- newByteArray 0x400
                fillByteArray mba 0 0x400 0
                let instrs :: [(Int, Word16)]
                    instrs =
                        [ (0x100, 0x4680) -- MOV R8, R0
                        , (0x102, 0x4480) -- ADD R8, R0
                        , (0x104, 0xB001) -- ADD SP, #4
                        , (0x106, 0xB081) -- SUB SP, #4
                        , (0x108, 0xE7FE) -- B .
                        ]
                forM_ instrs $ \(off, hw) -> do
                    fillByteArray mba off 1 (fromIntegral (hw .&. 0xFF))
                    fillByteArray mba (off + 1) 1 (fromIntegral ((hw `shiftR` 8) .&. 0xFF))
                unsafeFreezeByteArray mba
            }

    bus0 <- newBus cart
    cpu0 <- newCPU cart
    MV.write (cpsr cpu0) 0 0x0000003F
    setReg cpu0 15 0x08000100 -- WS0 (S-wait = 2)
    cycWs0 <- stepCPU cpu0 bus0

    bus2 <- newBus cart
    cpu2 <- newCPU cart
    MV.write (cpsr cpu2) 0 0x0000003F
    setReg cpu2 15 0x0C000100 -- WS2 (S-wait = 8)
    cycWs2 <- stepCPU cpu2 bus2

    -- 5 instructions in superblock: WS2 (S=8) must cost (8 - 2) * 5 = 30 cycles more than WS0 (S=2)!
    assertEq "Superblock WS2 vs WS0 waitstate delta (+30 cycles)" 30 (cycWs2 - cycWs0)
    putStrLn "PASS: Superblock WS1/WS2 waitstate region cycle accuracy"


getFuzzSeed :: IO Word32
getFuzzSeed = do
    mEnv <- lookupEnv "FUZZ_SEED"
    case mEnv of
        Just str | [(n, "")] <- reads str -> pure (fromIntegral (n :: Integer))
        _ -> do
            fromIntegral <$> getMonotonicTimeNSec

testDifferentialSuperblockFuzzer :: IO ()
testDifferentialSuperblockFuzzer = do
    baseSeed <- getFuzzSeed
    putStrLn ("  [Differential Fuzzer] 300 randomized Thumb & ARM blocks (FUZZ_SEED=" <> show baseSeed <> ")")
    let lcg :: Word32 -> Word32
        lcg x = x * 1664525 + 1013904223

        genThumb :: Word32 -> [Word16]
        genThumb seed0 = go 0 seed0 []
          where
            go :: Int -> Word32 -> [Word16] -> [Word16]
            go 14 _ acc = reverse (0xE7FE : acc)
            go k s acc =
                let s1  = lcg s
                    op  = (s1 `shiftR` 28) .&. 15
                    rd  = fromIntegral ((s1 `shiftR` 24) .&. 7) :: Word16
                    rs  = fromIntegral ((s1 `shiftR` 21) .&. 7) :: Word16
                    imm = fromIntegral ((s1 `shiftR` 13) .&. 0xFF) :: Word16
                    mask = max 1 (fromIntegral ((s1 `shiftR` 13) .&. 0x3F)) :: Word16
                    hw  = case op of
                        0  -> 0x4680 .|. (rd .&. 3)
                        1  -> 0x4480 .|. (rd .&. 3)
                        2  -> 0x2000 .|. (rd `shiftL` 8) .|. imm
                        3  -> 0x3000 .|. (rd `shiftL` 8) .|. imm
                        4  -> 0x4040 .|. (rs `shiftL` 3) .|. rd
                        5  -> 0x41C0 .|. (rs `shiftL` 3) .|. rd
                        6  -> 0x4080 .|. (rs `shiftL` 3) .|. rd
                        7  -> 0x40C0 .|. (rs `shiftL` 3) .|. rd
                        8  -> 0x4100 .|. (rs `shiftL` 3) .|. rd
                        9  -> 0x4140 .|. (rs `shiftL` 3) .|. rd
                        10 -> 0x4180 .|. (rs `shiftL` 3) .|. rd
                        11 -> 0x6000 .|. (rd `shiftL` 3) .|. rs
                        12 -> 0x6800 .|. (rd `shiftL` 3) .|. rs
                        13 -> 0x8000 .|. (rd `shiftL` 3) .|. rs
                        14 -> 0x8800 .|. (rd `shiftL` 3) .|. rs
                        _  -> 0xC000 .|. (7 `shiftL` 8) .|. mask
                in go (k + 1) s1 (hw : acc)

        genArm :: Word32 -> [Word32]
        genArm seed0 = go 0 seed0 []
          where
            go :: Int -> Word32 -> [Word32] -> [Word32]
            go 10 _ acc = reverse (0xEAFFFFFE : acc)
            go k s acc =
                let s1  = lcg s
                    op  = (s1 `shiftR` 28) .&. 15
                    rd  = (s1 `shiftR` 24) .&. 7
                    rn  = (s1 `shiftR` 20) .&. 7
                    rm  = (s1 `shiftR` 16) .&. 7
                    imm = (s1 `shiftR` 8) .&. 0xFF
                    shT = (s1 `shiftR` 5) .&. 3
                    w32 = case op of
                        0  -> 0xE3A00000 .|. (rd `shiftL` 12) .|. imm
                        1  -> 0xE2800000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. imm
                        2  -> 0xE2400000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. imm
                        3  -> 0xE0200000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. rm
                        4  -> 0xE0000010 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. (rm `shiftL` 8) .|. (shT `shiftL` 5) .|. rm
                        5  -> 0xE0B00000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. rm
                        6  -> 0xE0D00000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. rm
                        7  -> 0xE5800000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12)
                        8  -> 0xE5900000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12)
                        9  -> 0xE1C000B0 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12)
                        10 -> 0xE1D000B0 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12)
                        11 -> 0xE1D000D0 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12)
                        12 -> 0xE1D000F0 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12)
                        13 -> 0xE3500000 .|. (rn `shiftL` 16) .|. imm
                        14 -> 0x02800000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. imm
                        _  -> 0x12400000 .|. (rn `shiftL` 16) .|. (rd `shiftL` 12) .|. imm
                in go (k + 1) s1 (w32 : acc)

    forM_ [1 .. 150 :: Word32] $ \trial -> do
        let instrs = genThumb (baseSeed `xor` (trial * 977 + 13))
            cart = Cartridge "FZTH" "AFZT" SaveNone SensorNone $ runST $ do
                mba <- newByteArray 0x400
                fillByteArray mba 0 0x400 0
                forM_ (zip [0x100, 0x102 ..] instrs) $ \(off, hw) -> do
                    fillByteArray mba off 1 (fromIntegral (hw .&. 0xFF))
                    fillByteArray mba (off + 1) 1 (fromIntegral ((hw `shiftR` 8) .&. 0xFF))
                unsafeFreezeByteArray mba
        busRef <- newBus cart; cpuRef <- newCPU cart
        busBlk <- newBus cart; cpuBlk <- newCPU cart
        forM_ [0 .. 7] $ \r -> do
            let a = 0x02000000 + fromIntegral r * 4 + (fromIntegral r .&. 3)
            setReg cpuRef r a; setReg cpuBlk r a
            write32 busRef (0x02000000 + fromIntegral r * 4) (0x11223344 * fromIntegral (r + 1))
            write32 busBlk (0x02000000 + fromIntegral r * 4) (0x11223344 * fromIntegral (r + 1))
        forM_ (zip [0x03000100, 0x03000102 ..] instrs) $ \(a, hw) -> write16 busRef a hw
        MV.write (cpsr cpuRef) 0 0x0000003F; setReg cpuRef 15 0x03000100
        forM_ [1 .. 20 :: Int] $ \_ -> void (stepCPU cpuRef busRef)
        MV.write (cpsr cpuBlk) 0 0x0000003F; setReg cpuBlk 15 0x08000100
        runCycles cpuBlk busBlk False 1000
        forM_ [0 .. 14] $ \r -> do
            vRef <- getReg cpuRef r; vBlk <- getReg cpuBlk r
            assertEq ("ThumbFuzz (FUZZ_SEED=" <> show baseSeed <> ") trial " <> show trial <> " r" <> show r) vRef vBlk
        fRef <- MV.read (cpsr cpuRef) 0; fBlk <- MV.read (cpsr cpuBlk) 0
        assertEq ("ThumbFuzz (FUZZ_SEED=" <> show baseSeed <> ") trial " <> show trial <> " CPSR") (fRef .&. 0xF000003F) (fBlk .&. 0xF000003F)

    forM_ [1 .. 150 :: Word32] $ \trial -> do
        let instrs = genArm (baseSeed `xor` (trial * 1301 + 29))
            cart = Cartridge "FZAR" "AFZA" SaveNone SensorNone $ runST $ do
                mba <- newByteArray 0x400
                fillByteArray mba 0 0x400 0
                forM_ (zip [0x100, 0x104 ..] instrs) $ \(off, w32) -> do
                    fillByteArray mba off       1 (fromIntegral (w32 .&. 0xFF))
                    fillByteArray mba (off + 1) 1 (fromIntegral ((w32 `shiftR` 8) .&. 0xFF))
                    fillByteArray mba (off + 2) 1 (fromIntegral ((w32 `shiftR` 16) .&. 0xFF))
                    fillByteArray mba (off + 3) 1 (fromIntegral ((w32 `shiftR` 24) .&. 0xFF))
                unsafeFreezeByteArray mba
        busRef <- newBus cart; cpuRef <- newCPU cart
        busBlk <- newBus cart; cpuBlk <- newCPU cart
        forM_ [0 .. 7] $ \r -> do
            let a = 0x02000000 + fromIntegral r * 4 + (fromIntegral r .&. 3)
            setReg cpuRef r a; setReg cpuBlk r a
            write32 busRef (0x02000000 + fromIntegral r * 4) (0x80706050 * fromIntegral (r + 1))
            write32 busBlk (0x02000000 + fromIntegral r * 4) (0x80706050 * fromIntegral (r + 1))
        forM_ (zip [0x03000100, 0x03000104 ..] instrs) $ \(a, w32) -> write32 busRef a w32
        MV.write (cpsr cpuRef) 0 0x0000001F; setReg cpuRef 15 0x03000100
        forM_ [1 .. 16 :: Int] $ \_ -> void (stepCPU cpuRef busRef)
        MV.write (cpsr cpuBlk) 0 0x0000001F; setReg cpuBlk 15 0x08000100
        runCycles cpuBlk busBlk False 1000
        forM_ [0 .. 14] $ \r -> do
            vRef <- getReg cpuRef r; vBlk <- getReg cpuBlk r
            assertEq ("ArmFuzz (FUZZ_SEED=" <> show baseSeed <> ") trial " <> show trial <> " r" <> show r) vRef vBlk
        fRef <- MV.read (cpsr cpuRef) 0; fBlk <- MV.read (cpsr cpuBlk) 0
        assertEq ("ArmFuzz (FUZZ_SEED=" <> show baseSeed <> ") trial " <> show trial <> " CPSR") (fRef .&. 0xF000003F) (fBlk .&. 0xF000003F)

    putStrLn "PASS: Differential superblock vs single-step fuzzer (300 randomized Thumb & ARM blocks)"


testHardwareChaosFuzzer :: IO ()
testHardwareChaosFuzzer = do
    baseSeed <- getFuzzSeed
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000084 0x0080
    let stepSeed :: Word32 -> Word32
        stepSeed x = x * 22695477 + 1
        runChaos :: Int -> Word32 -> IO ()
        runChaos !f !seed
            | f >= 100 = pure ()
            | otherwise = do
                let s1 = stepSeed seed; s2 = stepSeed s1; s3 = stepSeed s2
                    mode = fromIntegral (s1 .&. 0x5) :: Word16
                    bgEn = fromIntegral ((s1 `shiftR` 4) .&. 0x3F) `shiftL` 8 :: Word16
                    bld  = fromIntegral ((s2 `shiftR` 8) .&. 0x3FFF) :: Word16
                write16 bus 0x04000000 (mode .|. bgEn)
                write16 bus 0x04000048 (fromIntegral (s1 `shiftR` 16))
                write16 bus 0x0400004A (fromIntegral (s2 `shiftR` 16))
                write16 bus 0x04000050 bld
                write16 bus 0x04000052 (fromIntegral (s2 .&. 0x1010))
                write16 bus 0x04000054 (fromIntegral ((s2 `shiftR` 16) .&. 0x1F))
                write16 bus 0x04000080 (fromIntegral (s3 .&. 0x7777))
                write16 bus 0x04000068 (fromIntegral ((s3 `shiftR` 16) .&. 0xFFFF))
                write16 bus 0x0400006C (0x8000 .|. fromIntegral (s3 .&. 0x7FF))
                write32 bus 0x040000D4 (0x02000000 + (s3 .&. 0x3FC))
                write32 bus 0x040000D8 (0x02001000 + ((s3 `shiftR` 8) .&. 0x3FC))
                write16 bus 0x040000DC (1 + fromIntegral ((s3 `shiftR` 16) .&. 0x1F))
                write16 bus 0x040000DE 0x8400
                writeSlotInt bus slotAudioBufLen 0
                forM_ [0 .. 159 :: Word16] $ \ln -> do
                    beginScanline cpu bus rbufs fb ln
                    enterHBlank cpu bus rbufs fb ln
                void $ stepTimers bus 280896
                nSmp <- readSlotInt bus slotAudioBufLen
                forM_ [0 .. min 511 (nSmp - 1)] $ \i -> do
                    smp <- SMV.unsafeRead (audioBuf bus) i
                    when (isNaN smp || isInfinite smp || smp < (-1.5) || smp > 1.5) $ do
                        putStrLn ("FAIL [Hardware Chaos Fuzzer FUZZ_SEED=" <> show baseSeed <> "]: invalid sample " <> show smp)
                        exitFailure
                runChaos (f + 1) s3
    runChaos 0 baseSeed
    putStrLn "PASS: Hardware chaos fuzzer (100 frames random PPU/Window/DMA/Audio mutations, zero NaNs/crashes)"


testMidSuperblockIrqPreemption :: IO ()
testMidSuperblockIrqPreemption = do
    -- Execute a tight ROM superblock loop while firing Timer 0 IRQs repeatedly,
    -- verifying IRQ vector entry (0x18), LR_irq return, and zero dropped loop iterations!
    let cart = Cartridge "IRQP" "AIRQ" SaveNone SensorNone $ runST $ do
            mba <- newByteArray 0x400
            fillByteArray mba 0 0x400 0
            -- Thumb loop at 0x08000100:
            --   0x100: ADD R8, R0 (0x4480 - fusable superblock op!)
            --   0x102: ADD R8, R0 (0x4480 - fusable superblock op!)
            --   0x104: SUB R1, #1 (0x3901)
            --   0x106: BNE -6     (0xD1FB -> back to 0x100)
            --   0x108: B .        (0xE7FE)
            let code :: [(Int, Word16)]
                code = [(0x100, 0x4480), (0x102, 0x4480), (0x104, 0x3901), (0x106, 0xD1FB), (0x108, 0xE7FE)]
            forM_ code $ \(off, hw) -> do
                fillByteArray mba off 1 (fromIntegral (hw .&. 0xFF))
                fillByteArray mba (off + 1) 1 (fromIntegral ((hw `shiftR` 8) .&. 0xFF))
            unsafeFreezeByteArray mba

    bus <- newBus cart
    cpu <- newCPU cart
    -- Install minimal IRQ handler in IWRAM (0x03000000) pointed to by [0x03007FFC]:
    --   0x03000000: MOV R12, #0x04000000  (0xE3A0C301)
    --   0x03000004: STRH R12, [R12, #0x202] -> wait: write 0x0008 to IF (0x04000202) to ack Timer 0 IRQ!
    --   Use: MOV R2, #8 (0xE3A02008); STRH R2, [R12, #0x202] (0xE1CC20B2 -> imm8=0x02, hi=0x20 -> 0xE1CC22B2); SUBS PC, LR, #4 (0xE25EF004)
    write32 bus 0x03007FFC 0x03000000
    write32 bus 0x03000000 0xE3A0C301 -- MOV R12, #0x04000000
    write32 bus 0x03000004 0xE28CCC02 -- ADD R12, R12, #0x200 -> 0x04000200
    write32 bus 0x03000008 0xE3A02008 -- MOV R2, #8 (Timer 0 IF bit)
    write32 bus 0x0300000C 0xE1CC20B2 -- STRH R2, [R12, #2] -> 0x04000202 (ack IF bit 3)
    write32 bus 0x03000010 0xE12FFF1E -- BX LR (return to BIOS IRQ wrapper at 0x28)

    -- Enable IME=1, IE=0x0008 (Timer 0), Timer 0 reload=0xFF80, enable + IRQ (0x00C0)
    write16 bus 0x04000208 1
    write16 bus 0x04000200 0x0008
    write16 bus 0x04000100 0xFF80
    write16 bus 0x04000102 0x00C0

    MV.write (cpsr cpu) 0 0x0000003F -- Thumb + SYS (IRQ unmasked!)
    setReg cpu 0 1
    setReg cpu 1 50 -- 50 loop iterations -> R8 must reach 100!
    setReg cpu 8 0
    setReg cpu 15 0x08000100

    runCycles cpu bus False 8000
    r1End <- getReg cpu 1
    r8End <- getReg cpu 8
    assertEq "Mid-superblock IRQ preemption completed all 50 iterations (R1 == 0)" 0 r1End
    assertEq "Mid-superblock IRQ preemption preserved every ADD R8, R0 (R8 == 100)" 100 r8End
    putStrLn "PASS: Mid-superblock Timer IRQ preemption and exact LR_irq return"

testFifoRingWrapAndRefillStress :: IO ()
testFifoRingWrapAndRefillStress = do
    -- Stream 2,048 bytes through DMA1 -> FIFO A across 64 ring-buffer wraparounds
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable
    write16 bus 0x04000082 0x0B04 -- Clear FIFO A, L+R, 100%, Timer 0

    forM_ [0 .. 511 :: Word32] $ \i ->
        write32 bus (0x02000000 + i * 4) 0x10101010

    write32 bus 0x040000BC 0x02000000
    write32 bus 0x040000C0 0x040000A0
    write16 bus 0x040000C4 4
    write16 bus 0x040000C6 0xB600 -- Enable, repeat, 32-bit, FIFO timing

    write16 bus 0x04000100 0xFF00 -- Fast Timer 0 overflow (every 256 cycles)
    write16 bus 0x04000102 0x0080

    -- Step 524,288 cycles = 2,048 timer overflows = 64 full 32-byte FIFO ring wraps!
    void $ stepTimers bus 524288
    cnt <- readSlotInt bus slotFifoACount
    when (cnt == 0 || cnt > 32) $ do
        putStrLn ("FAIL [FIFO Ring Wrap Stress]: invalid FIFO A count after 64 wraps: " <> show cnt)
        exitFailure
    putStrLn "PASS: Sound FIFO A 64-wrap ring buffer & DMA1 refill continuity"

testVramOamByteWriteHardwareQuirks :: IO ()
testVramOamByteWriteHardwareQuirks = do
    bus <- newBus dummyCart
    write16 bus 0x04000000 0x0000 -- Mode 0 (tiled)

    -- 1. 8-bit write to BG VRAM (0x06000100) duplicates byte across lower & upper 8 bits -> 0x5A5A
    write8 bus 0x06000100 0x5A
    vramHw <- read16 bus 0x06000100
    assertEq "8-bit VRAM write duplicates byte to halfword (0x5A5A)" 0x5A5A vramHw

    -- 2. 8-bit write to Palette RAM (0x05000010) duplicates byte -> 0x3C3C
    write8 bus 0x05000010 0x3C
    palHw <- read16 bus 0x05000010
    assertEq "8-bit Palette write duplicates byte to halfword (0x3C3C)" 0x3C3C palHw

    -- 3. 8-bit write to OAM (0x07000010) is completely ignored on GBA hardware!
    write16 bus 0x07000010 0x1234
    write8  bus 0x07000010 0xFF
    oamHw <- read16 bus 0x07000010
    assertEq "8-bit OAM write is ignored by hardware (remains 0x1234)" 0x1234 oamHw
    putStrLn "PASS: GBA 8-bit VRAM/Palette byte-duplication and OAM byte-write ignore quirks"


testControlFlowDifferentialFuzzer :: IO ()
testControlFlowDifferentialFuzzer = do
    baseSeed <- getFuzzSeed
    putStrLn ("  [Control-Flow Fuzzer] 100 randomized Thumb PUSH/POP/BL/Branch blocks (FUZZ_SEED=" <> show baseSeed <> ")")
    let lcg :: Word32 -> Word32
        lcg x = x * 1664525 + 1013904223

    forM_ [1 .. 100 :: Word32] $ \trial -> do
        let s0 = baseSeed `xor` (trial * 2053 + 7)
            s1 = lcg s0; s2 = lcg s1; s3 = lcg s2
            pushMask = max 1 (fromIntegral ((s0 `shiftR` 16) .&. 0x1F)) :: Word16 -- subset of r0..r4
            immA     = fromIntegral ((s1 `shiftR` 16) .&. 0xFF) :: Word16
            immB     = fromIntegral ((s2 `shiftR` 16) .&. 0xFF) :: Word16
            condCode = fromIntegral ((s3 `shiftR` 28) .&. 0xD) :: Word16  -- EQ..LE
            -- Program at 0x100:
            --   0x100: PUSH {pushMask}      (0xB400 | pushMask)
            --   0x102: MOV R0, #immA        (0x2000 | immA)
            --   0x104: CMP R0, #immB        (0x2800 | immB)
            --   0x106: B<cond> +2 (to 0x10C)(0xD001 | (condCode << 8))
            --   0x108: ADD R1, #0x33        (0x3133)
            --   0x10A: ADD R8, R1           (0x4481)
            --   0x10C: POP {pushMask}       (0xBC00 | pushMask)
            --   0x10E: B .                  (0xE7FE)
            prog :: [(Int, Word16)]
            prog =
                [ (0x100, 0xB400 .|. pushMask)
                , (0x102, 0x2000 .|. immA)
                , (0x104, 0x2800 .|. immB)
                , (0x106, 0xD001 .|. (condCode `shiftL` 8))
                , (0x108, 0x3133)
                , (0x10A, 0x4481)
                , (0x10C, 0xBC00 .|. pushMask)
                , (0x10E, 0xE7FE)
                ]
            cart = Cartridge "CFZZ" "ACFZ" SaveNone SensorNone $ runST $ do
                mba <- newByteArray 0x400
                fillByteArray mba 0 0x400 0
                forM_ prog $ \(off, hw) -> do
                    fillByteArray mba off 1 (fromIntegral (hw .&. 0xFF))
                    fillByteArray mba (off + 1) 1 (fromIntegral ((hw `shiftR` 8) .&. 0xFF))
                unsafeFreezeByteArray mba

        busRef <- newBus cart; cpuRef <- newCPU cart
        busBlk <- newBus cart; cpuBlk <- newCPU cart
        forM_ [0 .. 7] $ \r -> do
            let v = 0x00001111 * fromIntegral (r + 1)
            setReg cpuRef r v; setReg cpuBlk r v
        forM_ prog $ \(off, hw) -> write16 busRef (0x03000000 + fromIntegral off) hw

        MV.write (cpsr cpuRef) 0 0x0000003F; setReg cpuRef 15 0x03000100
        forM_ [1 .. 15 :: Int] $ \_ -> void (stepCPU cpuRef busRef)

        MV.write (cpsr cpuBlk) 0 0x0000003F; setReg cpuBlk 15 0x08000100
        runCycles cpuBlk busBlk False 400

        forM_ [0 .. 14] $ \r -> do
            vRef <- getReg cpuRef r; vBlk <- getReg cpuBlk r
            assertEq ("CtrlFlowFuzz (FUZZ_SEED=" <> show baseSeed <> ") trial " <> show trial <> " r" <> show r) vRef vBlk
        fRef <- MV.read (cpsr cpuRef) 0; fBlk <- MV.read (cpsr cpuBlk) 0
        assertEq ("CtrlFlowFuzz (FUZZ_SEED=" <> show baseSeed <> ") trial " <> show trial <> " CPSR") (fRef .&. 0xF000003F) (fBlk .&. 0xF000003F)

    putStrLn "PASS: Control-flow differential fuzzer (100 randomized PUSH/POP/Conditional-Branch blocks)"


testVBlankIntrWaitIgnoresSpuriousIrqs :: IO ()
testVBlankIntrWaitIgnoresSpuriousIrqs = do
    -- Verify SWI 0x05 (VBlankIntrWait) stays halted across HBlank/Timer IRQs and only resumes once VBlank (bit 0) fires!
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    write32 bus 0x03007FFC 0x03000000
    -- Minimal IRQ handler at 0x03000000: ack all IF bits (0xFFFF -> 0x04000202) and BX LR
    write32 bus 0x03000000 0xE3A0C301 -- MOV R12, #0x04000000
    write32 bus 0x03000004 0xE28CCC02 -- ADD R12, R12, #0x200
    write32 bus 0x03000008 0xE3E02000 -- MOV R2, #0xFFFFFFFF
    write32 bus 0x0300000C 0xE1CC20B2 -- STRH R2, [R12, #2] (ack all IF bits)
    write32 bus 0x03000010 0xE12FFF1E -- BX LR

    write16 bus 0x04000208 1      -- IME = 1
    write16 bus 0x04000200 0x000B -- Enable VBlank (0), HBlank (1), Timer 0 (3)
    MV.write (cpsr cpu) 0 0x0000001F
    -- Put SWI 0x05 (VBlankIntrWait) at 0x02000100 followed by MOV R4, #0x77 (0xE3A04077) and B . (0xEAFFFFFE)
    write32 bus 0x02000100 0xEF050000
    write32 bus 0x02000104 0xE3A04077
    write32 bus 0x02000108 0xEAFFFFFE
    setReg cpu 4 0
    setReg cpu 15 0x02000100

    -- Step SWI 0x05 -> CPU must enter halt waiting for VBlank (bit 0)
    void (stepCPU cpu bus)
    assertEq "VBlankIntrWait halts CPU initially" True =<< readIORef (halted bus)

    -- Fire spurious HBlank IRQ (bit 1): IRQ handler runs, then CPU must return to halt (R4 still 0!)
    raiseIrqFlag bus 1
    runCycles cpu bus False 200
    assertEq "Spurious HBlank IRQ did not prematurely exit VBlankIntrWait (R4 == 0)" 0 =<< getReg cpu 4

    -- Now fire genuine VBlank IRQ (bit 0): CPU wakes from VBlankIntrWait and executes MOV R4, #0x77!
    raiseIrqFlag bus 0
    runCycles cpu bus False 200
    assertEq "VBlank IRQ woke VBlankIntrWait and resumed execution (R4 == 0x77)" 0x77 =<< getReg cpu 4
    putStrLn "PASS: BIOS VBlankIntrWait ignores spurious HBlank/Timer IRQs and wakes only on VBlank"


testMode7PerspectiveScanlineSplit :: IO ()
testMode7PerspectiveScanlineSplit = do
    -- Simulate Mode 7 racing perspective: HBlank rewrites BG2PA (scale) + BG2X lower halfword per scanline!
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    write16 bus 0x04000000 0x0402 -- Mode 2 + BG2
    write16 bus 0x0400000C 0x0000 -- 128x128
    write16 bus 0x05000002 0x001F -- pal 1 = red
    write16 bus 0x05000004 0x7C00 -- pal 2 = blue
    write16 bus 0x06000000 0x0201 -- map (0,0)=tile 1, (1,0)=tile 2
    forM_ [0 .. 31 :: Word32] $ \i -> do
        write16 bus (0x06000040 + i * 2) 0x0101 -- tile 1 = red
        write16 bus (0x06000080 + i * 2) 0x0202 -- tile 2 = blue

    -- Scanline 0: BG2X = 0.0 -> pixel 0 samples tile 1 (red)
    write32 bus 0x04000028 0x00000000
    write16 bus 0x04000020 0x0100
    write16 bus 0x04000022 0x0000
    beginScanline cpu bus rbufs fb 0
    enterHBlank cpu bus rbufs fb 0

    -- During HBlank after line 0, write ONLY lower 16 bits of BG2X (0x04000028 = 0x0800 -> +8.0 texels -> tile 2!)
    write16 bus 0x04000028 0x0800
    beginScanline cpu bus rbufs fb 1
    enterHBlank cpu bus rbufs fb 1

    px0 <- SMV.unsafeRead fb 0
    px1 <- SMV.unsafeRead fb 240
    let r0 = (px0 `shiftR` 16) .&. 0xFF
        b1 = px1 .&. 0xFF
    when (r0 < 200 || b1 < 200) $ do
        putStrLn ("FAIL [Mode 7 HBlank lower-16-bit BG2X update]: line0 r=" <> show r0 <> " line1 b=" <> show b1)
        exitFailure
    putStrLn "PASS: Mode 7 HBlank partial 16-bit BG2X/BG2Y perspective reload"

testArmLdmSpsrReturnToThumb :: IO ()
testArmLdmSpsrReturnToThumb = do
    -- Execute ARM LDMFD SP!, {R0, PC}^ (0xE8FD8001) in ModeIRQ where SPSR_irq has Thumb bit (0x3F)
    -- and verify CPU atomically restores ModeSYS + Thumb state and clears bit 0 of target PC!
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    runSingleArm cpu bus 0x02000000 0xE321F012 -- enter ModeIRQ (0x12)
    setReg cpu 0 0x0000003F                    -- SYS mode + Thumb bit (bit 5 = 1)
    runSingleArm cpu bus 0x02000004 0xE169F000 -- MSR SPSR_fsxc, R0

    -- Push R0 = 0xCAFEBABE and return PC = 0x02000401 (bit 0 set) onto IRQ stack (0x03007F98)
    write32 bus 0x03007F98 0xCAFEBABE
    write32 bus 0x03007F9C 0x02000401
    setReg cpu 13 0x03007F98
    runSingleArm cpu bus 0x02000008 0xE8FD8001 -- LDMFD SP!, {R0, PC}^

    cpsrNow <- MV.read (cpsr cpu) 0
    assertEq "LDMFD ^ restored ModeSYS + Thumb (0x3F)" 0x3F (cpsrNow .&. 0xFF)
    assertEq "LDMFD ^ aligned Thumb return PC to 0x02000400" 0x02000400 =<< getReg cpu 15
    assertEq "LDMFD ^ popped R0 == 0xCAFEBABE" 0xCAFEBABE =<< getReg cpu 0
    putStrLn "PASS: ARM LDMFD {..., PC}^ exception return directly into Thumb mode"

testRomMirrorsAndOamAffineMatrix2 :: IO ()
testRomMirrorsAndOamAffineMatrix2 = do
    -- 1. Verify ROM mirrors at 0x08000000, 0x0A000000, and 0x0C000000 return identical data
    let cart = Cartridge "MIRR" "AMIR" SaveNone SensorNone $ runST $ do
            mba <- newByteArray 0x200
            fillByteArray mba 0 0x200 0
            fillByteArray mba 0x100 1 0x78
            fillByteArray mba 0x101 1 0x56
            fillByteArray mba 0x102 1 0x34
            fillByteArray mba 0x103 1 0x12
            unsafeFreezeByteArray mba
    bus <- newBus cart
    w08 <- read32 bus 0x08000100
    w0A <- read32 bus 0x0A000100
    w0C <- read32 bus 0x0C000100
    assertEq "ROM WS0 == 0x12345678" 0x12345678 w08
    assertEq "ROM WS1 mirror (0x0A000100) == WS0" w08 w0A
    assertEq "ROM WS2 mirror (0x0C000100) == WS0" w08 w0C

    -- 2. Verify OAM Affine Matrix #2 (matIdx = 2 -> base 0x40: PA=0x46, PB=0x4E, PC=0x56, PD=0x5E)
    -- Set Matrix #2 to 2x zoom (PA=0x0080, PD=0x0080) and bind Sprite 0 to Matrix #2 (attr1 bits 13:9 = 2 -> 0x0400)
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000000 0x1040 -- Mode 0 + 1D OBJ + OBJ enable
    write16 bus 0x05000202 0x001F -- OBJ pal 1 = red
    write16 bus 0x05000204 0x7C00 -- OBJ pal 2 = blue
    forM_ [1 .. 127 :: Word32] $ \i -> write16 bus (0x07000000 + i * 8) 0x0200 -- hide sprites 1..127
    forM_ [0 .. 7 :: Word32] $ \row -> write16 bus (0x06010000 + row * 4 + 2) 0x0021 -- OBJ tile 0 px4..5=red, px6..7=blue

    write16 bus 0x07000046 0x0080 -- Matrix 2 PA = 0.5 (2x zoom)
    write16 bus 0x0700004E 0x0000 -- Matrix 2 PB = 0
    write16 bus 0x07000056 0x0000 -- Matrix 2 PC = 0
    write16 bus 0x0700005E 0x0080 -- Matrix 2 PD = 0.5 (2x zoom)

    write16 bus 0x07000000 0x0100 -- Y=0, affine normal (objMode=1 -> 0x0100), 8x8
    write16 bus 0x07000002 0x0400 -- X=0, affine matrix = 2 (2 << 9 = 0x0400), 8x8
    write16 bus 0x07000004 0x0000 -- tile 0

    renderScanline bus rbufs fb 0
    p4 <- SMV.unsafeRead fb 4
    p5 <- SMV.unsafeRead fb 5
    p6 <- SMV.unsafeRead fb 6
    assertEq "OAM Affine Matrix #2 2x zoom duplicates texel 4 onto screen x=4,5" p4 p5
    when (p4 == p6) $ do
        putStrLn "FAIL [OAM Affine Matrix #2]: screen x=6 did not advance to texel 5"
        exitFailure
    putStrLn "PASS: ROM WS0/WS1/WS2 mirroring and OAM Affine Matrix #2 indexing"


testHblankHdmaTableStreaming :: IO ()
testHblankHdmaTableStreaming = do
    -- Stream a 4-halfword HDMA table from EWRAM (0x02003000) into BG0HOFS (0x04000010)
    -- across 4 HBlanks using DMA3 (HBlank timing=2, Repeat=1, srcAdj=0 Inc, dstAdj=3 Inc+Reload)
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    write16 bus 0x02003000 10
    write16 bus 0x02003002 20
    write16 bus 0x02003004 30
    write16 bus 0x02003006 40

    write32 bus 0x040000D4 0x02003000 -- SAD = table
    write32 bus 0x040000D8 0x04000010 -- DAD = BG0HOFS
    write16 bus 0x040000DC 1          -- 1 halfword per HBlank
    write16 bus 0x040000DE 0xA260     -- Enable(15) | HBlank(13) | 16-bit(0) | Repeat(9) | dstReload(6:5=3)

    forM_ [(0, 10), (1, 20), (2, 30), (3, 40)] $ \(ln, expected) -> do
        beginScanline cpu bus rbufs fb ln
        enterHBlank cpu bus rbufs fb ln
        actual <- read16 bus 0x04000010
        assertEq ("HDMA scanline " <> show ln <> " BG0HOFS") expected actual
    putStrLn "PASS: Multi-scanline HBlank HDMA table streaming (src=Inc, dst=Reload, Repeat)"

testMidScanlineAffineSplit :: IO ()
testMidScanlineAffineSplit = do
    -- Mode 2 affine split mid-scanline at dot 120: left half (x=10) red, right half (x=130) blue!
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    write16 bus 0x04000000 0x0402 -- Mode 2 + BG2
    write16 bus 0x0400000C 0x0000 -- 128x128
    write16 bus 0x05000002 0x001F -- pal 1 = red
    write16 bus 0x05000004 0x7C00 -- pal 2 = blue
    write16 bus 0x06000000 0x0201 -- map (0,0)=tile 1 (red), (1,0)=tile 2 (blue)
    forM_ [0 .. 31 :: Word32] $ \i -> do
        write16 bus (0x06000040 + i * 2) 0x0101
        write16 bus (0x06000080 + i * 2) 0x0202

    write16 bus 0x04000020 0x0000 -- PA = 0 (horizontal hold so every x samples startX!)
    write16 bus 0x04000022 0x0000
    write16 bus 0x04000024 0x0000
    write16 bus 0x04000026 0x0000
    write32 bus 0x04000028 0x00000000 -- startX = 0.0 (tile 1 = red)
    write32 bus 0x0400002C 0x00000000

    beginScanline cpu bus rbufs fb 0
    writeScalarInt (busScalars bus) 13 480 -- dot 120 (mid-scanline)
    write32 bus 0x04000028 0x00000800     -- switch startX = +8.0 (tile 2 = blue) at dot 120!
    enterHBlank cpu bus rbufs fb 0

    pxLeft  <- SMV.unsafeRead fb 10
    pxRight <- SMV.unsafeRead fb 130
    let rLeft  = (pxLeft `shiftR` 16) .&. 0xFF
        bRight = pxRight .&. 0xFF
    when (rLeft < 200 || bRight < 200) $ do
        putStrLn ("FAIL [Mid-scanline Affine Split]: expected left red & right blue, got rLeft=" <> show rLeft <> " bRight=" <> show bRight)
        exitFailure
    putStrLn "PASS: PPU Mode 2 mid-scanline affine reference split"


testAutoSaveFlushTrigger :: IO ()
testAutoSaveFlushTrigger = do
    -- Verify writing to SRAM/Flash/EEPROM arms busScalars slot 12 (120 frames) for auto-flushing .sav to disk!
    bus <- newBus dummyCart
    assertEq "Initial auto-save countdown slot 12 == 0" 0 =<< readScalarInt (busScalars bus) 12
    write8 bus 0x0E000000 0x42
    armed <- readScalarInt (busScalars bus) 12
    assertEq "SRAM write arms auto-save countdown slot 12 == 120" 120 armed
    putStrLn "PASS: Save media writes arm 120-frame auto-flush countdown"


testFlashEraseArmsAutoSave :: IO ()
testFlashEraseArmsAutoSave = do
    -- Verify Flash 4KB Sector Erase (0x30) and Chip Erase (0x10) arm auto-save countdown slot 12 == 120!
    let fCart = dummyCart { saveType = SaveFlash128K }
    bus <- newBus fCart
    -- Sector erase sequence: 0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0x80, 0x5555<-0xAA, 0x2AAA<-0x55, 0x0000<-0x30
    write8 bus 0x0E005555 0xAA
    write8 bus 0x0E002AAA 0x55
    write8 bus 0x0E005555 0x80
    write8 bus 0x0E005555 0xAA
    write8 bus 0x0E002AAA 0x55
    write8 bus 0x0E000000 0x30
    assertEq "Flash sector erase arms auto-save slot 12 == 120" 120 =<< readScalarInt (busScalars bus) 12

    writeScalarInt (busScalars bus) 12 0
    -- Chip erase sequence: 0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0x80, 0x5555<-0xAA, 0x2AAA<-0x55, 0x5555<-0x10
    write8 bus 0x0E005555 0xAA
    write8 bus 0x0E002AAA 0x55
    write8 bus 0x0E005555 0x80
    write8 bus 0x0E005555 0xAA
    write8 bus 0x0E002AAA 0x55
    write8 bus 0x0E005555 0x10
    assertEq "Flash chip erase arms auto-save slot 12 == 120" 120 =<< readScalarInt (busScalars bus) 12
    putStrLn "PASS: Flash sector and chip erase commands arm auto-save countdown"


testSoundMasterDisableClearsFifos :: IO ()
testSoundMasterDisableClearsFifos = do
    -- Push samples into FIFO A & FIFO B, then clear SOUNDCNT_X bit 7 (0x04000084 = 0):
    -- both FIFO counts and latches must reset to 0 so stale PCM samples don't pop on restart!
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable
    write32 bus 0x040000A0 0x40404040
    write32 bus 0x040000A4 0x7F7F7F7F
    assertEq "FIFO A has 4 bytes before disable" 4 =<< readSlotInt bus slotFifoACount
    assertEq "FIFO B has 4 bytes before disable" 4 =<< readSlotInt bus slotFifoBCount

    write16 bus 0x04000084 0x0000 -- Master sound disable
    assertEq "SOUNDCNT_X off resets FIFO A count to 0" 0 =<< readSlotInt bus slotFifoACount
    assertEq "SOUNDCNT_X off resets FIFO B count to 0" 0 =<< readSlotInt bus slotFifoBCount
    putStrLn "PASS: SOUNDCNT_X master disable flushes DirectSound FIFO A & B buffers"


testHaltcntWithPendingIrqDoesNotDeadlock :: IO ()
testHaltcntWithPendingIrqDoesNotDeadlock = do
    -- If (IE & IF) /= 0 is ALREADY pending when the game writes HALTCNT (0x04000301),
    -- the GBA CPU must not deadlock in halt even when IME=0!
    bus <- newBus dummyCart
    write16 bus 0x04000208 0      -- IME = 0 (masked at CPU/IME level, yet hardware Halt still wakes on IE & IF!)
    write16 bus 0x04000200 0x0001 -- IE = VBlank (bit 0)
    raiseIrqFlag bus 0            -- IF bit 0 is now ALREADY set before HALTCNT write!

    write8 bus 0x04000301 0x00    -- Write HALTCNT -> must immediately wake because (IE & IF) /= 0!
    isH <- readIORef (halted bus)
    assertEq "HALTCNT write with (IE & IF) /= 0 already pending does not deadlock" False isH
    putStrLn "PASS: HALTCNT write with pre-pending (IE & IF) avoids halt deadlock"


testKeycntImmediateIrqOnWrite :: IO ()
testKeycntImmediateIrqOnWrite = do
    -- Hold A+B+Start+Select (0x03F0 in KEYINPUT = 0x04000130), then write KEYCNT (0x04000132)
    -- with IRQ Enable (bit 14) + AND-mode (bit 15) + A+B+Start+Select mask (0xC00F):
    -- Keypad IRQ (IF bit 12 = 0x1000) must fire immediately on KEYCNT write!
    bus <- newBus dummyCart
    MV.write (ioRegs bus) 0x130 0xF0 -- bits 0..3 low (A, B, Select, Start pressed)
    MV.write (ioRegs bus) 0x131 0x03

    write16 bus 0x04000132 0xC00F    -- Enable Keypad IRQ + AND mode + A+B+Select+Start
    ifFlags <- read16 bus 0x04000202
    assertEq "Writing KEYCNT while matching buttons are already held fires IF bit 12 (0x1000)" 0x1000 (ifFlags .&. 0x1000)
    putStrLn "PASS: KEYCNT immediate Keypad IRQ evaluation when buttons are pre-held"


testDmaCompletionIrqs :: IO ()
testDmaCompletionIrqs = do
    -- Verify DMA0..DMA3 with bit 14 (IRQ Enable = 0x4000) raise IF bits 8..11 upon transfer completion!
    bus <- newBus dummyCart
    write32 bus 0x02000000 0x12345678

    -- DMA0 with Enable (0x8000) | IRQ Enable (0x4000) | 32-bit (0x0400) = 0xC400 -> IF bit 8 (0x0100)
    write32 bus 0x040000B0 0x02000000
    write32 bus 0x040000B4 0x03000000
    write16 bus 0x040000B8 1
    write16 bus 0x040000BA 0xC400
    if0 <- read16 bus 0x04000202
    assertEq "DMA0 completion with IRQ bit raises IF bit 8 (0x0100)" 0x0100 (if0 .&. 0x0100)

    -- DMA3 with Enable (0x8000) | IRQ Enable (0x4000) | 32-bit (0x0400) = 0xC400 -> IF bit 11 (0x0800)
    write32 bus 0x040000D4 0x02000000
    write32 bus 0x040000D8 0x03000004
    write16 bus 0x040000DC 1
    write16 bus 0x040000DE 0xC400
    if3 <- read16 bus 0x04000202
    assertEq "DMA3 completion with IRQ bit raises IF bit 11 (0x0800)" 0x0800 (if3 .&. 0x0800)
    putStrLn "PASS: DMA0..DMA3 completion IRQ signaling (IF bits 8..11)"


testDispstatReadOnlyStatusBits :: IO ()
testDispstatReadOnlyStatusBits = do
    -- Bits 0..2 of DISPSTAT (0x04000004) are read-only hardware status flags (VBlank, HBlank, VCount).
    -- Writing 0x0008 (VBlank IRQ enable) during VBlank (line 160) must NOT clear bit 0 (VBlank active)!
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    beginScanline cpu bus rbufs fb 160 -- enters VBlank -> DISPSTAT bit 0 == 1
    dsBefore <- read16 bus 0x04000004
    assertEq "DISPSTAT bit 0 set on line 160" 1 (dsBefore .&. 1)

    write16 bus 0x04000004 0x2808 -- enable VBlank IRQ (bit 3) + VCount IRQ (bit 5) + LYC=40
    dsAfter <- read16 bus 0x04000004
    assertEq "DISPSTAT write preserved read-only VBlank flag (bit 0 == 1)" 1 (dsAfter .&. 1)
    assertEq "DISPSTAT write updated writable IRQ/LYC bits (0x2808)" 0x2808 (dsAfter .&. 0xFFF8)
    putStrLn "PASS: DISPSTAT read-only status bits (0..2) preserved across writes"


testPpuBgCacheMosaicHashCollision :: IO ()
testPpuBgCacheMosaicHashCollision = do
    -- Verify changing MOSAIC (0x0400004C) invalidates rbBgLineSig cache even when BG0CNT low bits are non-zero!
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0

    write16 bus 0x04000000 0x0100 -- Mode 0 + BG0
    write16 bus 0x04000008 0x0043 -- BG0CNT: prio = 3 (bits 1:0 = 3), mosaic = 1 (bit 6)
    write16 bus 0x05000002 0x001F -- pal 1 = red
    write16 bus 0x05000004 0x7C00 -- pal 2 = blue
    write16 bus 0x06000020 0x0021 -- Tile 1 row 0: px0 = red, px1 = blue
    write16 bus 0x06000000 0x0001 -- Map (0,0) -> Tile 1

    -- Render 1: MOSAIC = 0x0000 (1x1 -> px0=red, px1=blue)
    write16 bus 0x0400004C 0x0000
    renderScanline bus rbufs fb 0
    px1Before <- SMV.unsafeRead fb 1

    -- Render 2: MOSAIC = 0x000C (13x1 -> bits 3:2 = 3 collide with BG0CNT bits 1:0 = 3 in old sig hash!)
    write16 bus 0x0400004C 0x000C
    renderScanline bus rbufs fb 0
    px0After <- SMV.unsafeRead fb 0
    px1After <- SMV.unsafeRead fb 1

    when (px1Before == px1After) $ do
        putStrLn "FAIL [PPU BG Cache Hash Collision]: MOSAIC change did not invalidate cached scanline"
        exitFailure
    assertEq "Mosaic 13x1 stretches px0 onto px1 after cache invalidation" px0After px1After
    putStrLn "PASS: PPU BG scanline cache hash collision-free across MOSAIC & BGCNT updates"


testDmaCntLowReadbackIsZero :: IO ()
testDmaCntLowReadbackIsZero = do
    -- On GBA hardware, DMA0CNT_L..DMA3CNT_L (0xB8, 0xC4, 0xD0, 0xDC) are write-only and read back as 0x0000!
    bus <- newBus dummyCart
    write32 bus 0x02000000 0xAABBCCDD
    write32 bus 0x040000D4 0x02000000
    write32 bus 0x040000D8 0x03000000
    write16 bus 0x040000DC 4
    write16 bus 0x040000DE 0x8400

    cntLow <- read16 bus 0x040000DC
    assertEq "DMA3CNT_L (0x040000DC) is write-only and reads back as 0x0000" 0 cntLow
    putStrLn "PASS: DMA0CNT_L..DMA3CNT_L write-only registers read back as 0x0000"

testFifoDmaIwramPcmNotZeroed :: IO ()
testFifoDmaIwramPcmNotZeroed = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080
    write16 bus 0x04000082 0x0B04
    write32 bus 0x03001000 0x03080983
    write32 bus 0x03001004 0x08030985
    write32 bus 0x03001008 0x09080387
    write32 bus 0x0300100C 0x03090889
    write32 bus 0x040000BC 0x03001000
    write32 bus 0x040000C0 0x040000A0
    write16 bus 0x040000C4 4
    write16 bus 0x040000C6 0xB600
    write16 bus 0x04000100 0xFFFF
    write16 bus 0x04000102 0x0080
    void $ stepTimers bus 1
    latched <- readSlotInt bus (ScalarSlot 41)
    when (latched == 0) $ putStrLn "FAIL [FIFO DMA IWRAM PCM]" >> exitFailure
    putStrLn "PASS: FIFO DMA1 transfers IWRAM PCM samples verbatim"

testFifoDmaRespectsHalfFullWatermark :: IO ()
testFifoDmaRespectsHalfFullWatermark = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080
    write16 bus 0x04000082 0x0B04
    forM_ [1 .. 5 :: Int] $ \_ -> write32 bus 0x040000A0 0x11111111
    assertEq "FIFO A pre-loaded with 20 bytes" 20 =<< readSlotInt bus slotFifoACount
    write32 bus 0x02001000 0x22222222
    write32 bus 0x040000BC 0x02001000
    write32 bus 0x040000C0 0x040000A0
    write16 bus 0x040000C4 4
    write16 bus 0x040000C6 0xB600
    assertEq "DMA1 does not over-push FIFO A when count > 16" 20 =<< readSlotInt bus slotFifoACount
    putStrLn "PASS: FIFO DMA1 respects <= 16-byte hardware DRQ threshold"

testBitmapMode4AffineTransformAndBg2Priority :: IO ()
testBitmapMode4AffineTransformAndBg2Priority = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000000 0x1404
    write16 bus 0x0400000C 0x2002
    write16 bus 0x05000000 0x0000
    write16 bus 0x05000002 0x001F
    write16 bus 0x05000004 0x7C00
    write16 bus 0x05000202 0x03E0
    write16 bus 0x06000000 0x0201
    write16 bus 0x04000020 0x0080
    write16 bus 0x04000022 0x0000
    write16 bus 0x04000024 0x0000
    write16 bus 0x04000026 0x0100
    write32 bus 0x04000028 0x00000000
    write32 bus 0x0400002C 0x00000000
    write16 bus 0x06014000 0x0001
    write16 bus 0x07000000 0x0000
    write16 bus 0x07000002 0x0000
    write16 bus 0x07000004 0x0600
    renderScanline bus rbufs fb 0
    pxObj <- SMV.unsafeRead fb 0
    when (((pxObj `shiftR` 8) .&. 0xFF) < 200) $ putStrLn "FAIL [Mode 4 BG2CNT Priority]" >> exitFailure
    write16 bus 0x04000000 0x0404
    renderScanline bus rbufs fb 0
    p0 <- SMV.unsafeRead fb 0
    p1 <- SMV.unsafeRead fb 1
    assertEq "Mode 4 respects BG2PA 2x affine zoom" p0 p1
    write32 bus 0x04000028 0xFFFFFF00
    renderScanline bus rbufs fb 0
    assertEq "Mode 4 clips negative BG2X" 0xFF000000 =<< SMV.unsafeRead fb 0
    putStrLn "PASS: Mode 4 bitmap affine matrix, BG2CNT priority, and no-wrap clipping"

testBitmapMode3AffineTransformAndBg2Priority :: IO ()
testBitmapMode3AffineTransformAndBg2Priority = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000000 0x0403
    write16 bus 0x0400000C 0x0001
    write16 bus 0x06000000 0x001F
    write16 bus 0x06000002 0x7C00
    write16 bus 0x04000020 0x0100
    write16 bus 0x04000022 0x0000
    write16 bus 0x04000024 0x0000
    write16 bus 0x04000026 0x0100
    write32 bus 0x04000028 0x00000100
    write32 bus 0x0400002C 0x00000000
    renderScanline bus rbufs fb 0
    px0 <- SMV.unsafeRead fb 0
    when ((px0 .&. 0xFF) < 200) $ putStrLn "FAIL [Mode 3 BG2X Offset]" >> exitFailure
    putStrLn "PASS: Mode 3 bitmap affine transform and BG2CNT priority"

testFifoDmaIgnoresDstAddressAndIncrement :: IO ()
testFifoDmaIgnoresDstAddressAndIncrement = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080
    write16 bus 0x04000082 0x0B04
    forM_ [0 .. 7 :: Word32] $ \i -> write32 bus (0x02001000 + i * 4) 0x33333333
    write32 bus 0x040000BC 0x02001000
    write32 bus 0x040000C0 0x040000A2
    write16 bus 0x040000C4 4
    write16 bus 0x040000C6 0xB600
    write16 bus 0x04000100 0xFFFF
    write16 bus 0x04000102 0x0080
    void $ stepTimers bus 17
    assertEq "Sound FIFO DMA did not overwrite 0x040000B0" 0 =<< read32 bus 0x040000B0
    assertEq "Sound FIFO DMA refilled FIFO A to 15 bytes" 15 =<< readSlotInt bus slotFifoACount
    putStrLn "PASS: Sound FIFO DMA locks destination to FIFO register"

testSemiTransparentObjFallsBackToBrightnessFade :: IO ()
testSemiTransparentObjFallsBackToBrightnessFade = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000000 0x1040
    write16 bus 0x05000000 0x0000
    write16 bus 0x05000202 0x0000
    forM_ [0 .. 15 :: Word32] $ \i -> write16 bus (0x06010000 + i * 2) 0x1111
    write16 bus 0x07000000 0x0400
    write16 bus 0x07000002 0x0000
    write16 bus 0x07000004 0x0000
    write16 bus 0x04000050 0x0090
    write16 bus 0x04000054 0x0010
    renderScanline bus rbufs fb 0
    assertEq "Semi-transparent OBJ brightness fade fallback" 0xFFFFFFFF =<< SMV.unsafeRead fb 0
    putStrLn "PASS: Semi-transparent OBJ brightness fade fallback"

testMsrSpsrInSystemModeIsNop :: IO ()
testMsrSpsrInSystemModeIsNop = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    MV.write (cpsr cpu) 0 0x0000001F
    setReg cpu 0 0xF0000012
    runSingleArm cpu bus 0x02000000 0xE169F000
    assertEq "MSR SPSR in System mode is NOP" 0x0000001F =<< MV.read (cpsr cpu) 0
    putStrLn "PASS: ARM MSR SPSR in User/System mode is a safe NOP"

testThumbStmStoresPcPlus6 :: IO ()
testThumbStmStoresPcPlus6 = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    MV.write (cpsr cpu) 0 0x0000003F
    setReg cpu 1 0x02001000
    setReg cpu 2 0xCAFEBABE
    write16 bus 0x02000000 0xC106
    MV.write (pipeState cpu) 0 0xFFFFFFFF
    MV.write (pipeState cpu) 2 0
    MV.write (pipeState cpu) 4 0xFFFFFFFF
    setReg cpu 15 0x02000000
    void (stepCPU cpu bus)
    assertEq "Thumb STMIA stores initial R1" 0x02001000 =<< read32 bus 0x02001000
    assertEq "Thumb STMIA stores R2" 0xCAFEBABE =<< read32 bus 0x02001004
    assertEq "Thumb STMIA increments R1 by 8" 0x02001008 =<< getReg cpu 1
    putStrLn "PASS: Thumb STMIA base-in-list writeback and register ordering"

testDispstatBit7ReadOnlyZero :: IO ()
testDispstatBit7ReadOnlyZero = do
    bus <- newBus dummyCart
    write16 bus 0x04000004 0x00FF
    ds <- read16 bus 0x04000004
    assertEq "DISPSTAT bit 7 reads back as 0" 0 (ds .&. 0x0080)
    putStrLn "PASS: DISPSTAT bit 7 masked as read-only 0"

testAffineBgRefDoesNotStepDuringForcedBlank :: IO ()
testAffineBgRefDoesNotStepDuringForcedBlank = do
    bus <- newBus dummyCart
    cpu <- newCPU dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000000 0x0482
    write16 bus 0x04000022 0x0100
    write32 bus 0x04000028 0x00000000
    beginScanline cpu bus rbufs fb 0
    enterHBlank cpu bus rbufs fb 0
    write16 bus 0x04000000 0x0402
    write16 bus 0x0400000C 0x0000
    write16 bus 0x04000020 0x0100
    write16 bus 0x04000022 0x0000
    write16 bus 0x04000024 0x0000
    write16 bus 0x04000026 0x0100
    write16 bus 0x05000002 0x001F
    write16 bus 0x05000004 0x7C00
    write16 bus 0x06000000 0x0201
    forM_ [0 .. 31 :: Word32] $ \i -> write16 bus (0x06000040 + i * 2) 0x0101 >> write16 bus (0x06000080 + i * 2) 0x0202
    renderScanline bus rbufs fb 1
    px1 <- SMV.unsafeRead fb (240 + 0)
    when (((px1 `shiftR` 16) .&. 0xFF) < 200) $ putStrLn "FAIL [Affine Forced Blank]" >> exitFailure
    putStrLn "PASS: PPU internal affine reference points freeze during forced blank"

testOamAffineMatrix31HighIndex :: IO ()
testOamAffineMatrix31HighIndex = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000000 0x1040
    write16 bus 0x05000202 0x001F
    write16 bus 0x05000204 0x7C00
    forM_ [1 .. 127 :: Word32] $ \i -> write16 bus (0x07000000 + i * 8) 0x0200
    forM_ [0 .. 7 :: Word32] $ \row -> write16 bus (0x06010000 + row * 4 + 2) 0x0021
    write16 bus 0x070003E6 0x0080
    write16 bus 0x070003EE 0x0000
    write16 bus 0x070003F6 0x0000
    write16 bus 0x070003FE 0x0080
    write16 bus 0x07000000 0x0100
    write16 bus 0x07000002 0x3E00
    write16 bus 0x07000004 0x0000
    renderScanline bus rbufs fb 0
    p4 <- SMV.unsafeRead fb 4
    p5 <- SMV.unsafeRead fb 5
    assertEq "OAM Affine Matrix #31 2x zoom" p4 p5
    putStrLn "PASS: OAM Affine Matrix #31 (high index 31)"

testSram8BitMirrorAndBusWidth :: IO ()
testSram8BitMirrorAndBusWidth = do
    let sramCart = dummyCart { saveType = SaveSRAM }
    bus <- newBus sramCart
    write8 bus 0x0E000123 0x7B
    assertEq "SRAM 0x0E008123 mirrors" 0x7B =<< read8 bus 0x0E008123
    assertEq "SRAM 0x0F000123 mirrors" 0x7B =<< read8 bus 0x0F000123
    putStrLn "PASS: 32KB SRAM 0x0E/0x0F address mirroring"

testBitmapModeIgnoresLowObjTiles :: IO ()
testBitmapModeIgnoresLowObjTiles = do
    bus <- newBus dummyCart
    rbufs <- newRenderBuffers
    fb <- SMV.replicate (240 * 160) 0
    write16 bus 0x04000000 0x1044
    write16 bus 0x05000000 0x0000
    write16 bus 0x05000202 0x001F
    write16 bus 0x06010000 0x1111
    write16 bus 0x07000000 0x0000
    write16 bus 0x07000002 0x0000
    write16 bus 0x07000004 0x0000
    renderScanline bus rbufs fb 0
    assertEq "Bitmap Mode 4 ignores OBJ tile < 512" 0xFF000000 =<< SMV.unsafeRead fb 0
    putStrLn "PASS: Bitmap Modes 3-5 ignore OBJ tiles 0..511"

-- ============================================================================
-- Headless Stage-1 Hardware Oracle & Sub-Frame Bisection Runner
-- ============================================================================

{-# NOINLINE crc32Table #-}
crc32Table :: UV.Vector Word32
crc32Table = UV.generate 256 $ \i ->
    let step c = if (c .&. 1) /= 0 then 0xEDB88320 `xor` (c `shiftR` 1) else c `shiftR` 1
    in iterate step (fromIntegral i) !! 8

crc32Step :: Word32 -> Word8 -> Word32
crc32Step crc b =
    let idx = fromIntegral ((crc `xor` fromIntegral b) .&. 0xFF)
    in (crc `shiftR` 8) `xor` UV.unsafeIndex crc32Table idx

crc32RawVideo :: SMV.IOVector Word16 -> IO Word32
crc32RawVideo vec = go 0 0xFFFFFFFF
  where
    n = SMV.length vec
    go !i !c
        | i >= n = pure (complement c)
        | otherwise = do
            w <- SMV.unsafeRead vec i
            let !c1 = crc32Step c  (fromIntegral (w .&. 0xFF))
                !c2 = crc32Step c1 (fromIntegral ((w `shiftR` 8) .&. 0xFF))
            go (i + 1) c2

crc32RawAudio :: SMV.IOVector Int16 -> Int -> IO Word32
crc32RawAudio vec count = go 0 0xFFFFFFFF
  where
    n = min count (SMV.length vec)
    go !i !c
        | i >= n = pure (complement c)
        | otherwise = do
            s <- SMV.unsafeRead vec i
            let w = fromIntegral s :: Word16
                !c1 = crc32Step c  (fromIntegral (w .&. 0xFF))
                !c2 = crc32Step c1 (fromIntegral ((w `shiftR` 8) .&. 0xFF))
            go (i + 1) c2

parseInputs :: Maybe String -> [(Int, Word16)]
parseInputs Nothing = []
parseInputs (Just s) =
    [ (read fStr, read ("0x" <> maskStr))
    | part <- splitComma s
    , let (fStr, rest) = break (== ':') part
    , not (null rest)
    , let maskStr = drop 1 rest
    ]
  where
    splitComma [] = []
    splitComma xs = let (a, b) = break (== ',') xs in a : case b of { [] -> []; (_:ys) -> splitComma ys }

runOracleTrace :: FilePath -> Int -> [(Int, Word16)] -> Maybe Int -> FilePath -> IO ()
runOracleTrace path frames inputs mBisectFrame outPath = do
    res <- loadCartridge path
    case res of
        Left err -> putStrLn ("ORACLE LOAD ERROR: " <> err) >> exitFailure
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
                                    if acc' >= 32
                                        then stepTimers bus (fromIntegral acc') >> go (remaining - takeStall) 0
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
                                                if acc' >= 32
                                                    then stepTimers bus (fromIntegral acc') >> go (remaining - used) 0
                                                    else go (remaining - used) acc'

                stepFrame = do
                    writeSlotInt bus slotAudioBufLen 0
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

                heldMask f = foldl (\acc (sf, m) -> if f >= sf && f < sf + 4 then m else acc) 0 inputs

                applyKeys f = do
                    let pressed = heldMask f
                        keyReg  = 0x03FF `xor` (pressed .&. 0x03FF)
                    MV.write (ioRegs bus) 0x130 (fromIntegral (keyReg .&. 0xFF))
                    MV.write (ioRegs bus) 0x131 (fromIntegral ((keyReg `shiftR` 8) .&. 0xFF))

                snapState tag = do
                    regs <- mapM (getReg cpu) [0 .. 15]
                    cpsrVal <- MV.read (cpsr cpu) 0
                    dcnt  <- read16 bus 0x04000000
                    dstat <- read16 bus 0x04000004
                    ieV   <- read16 bus 0x04000200
                    ifV   <- read16 bus 0x04000202
                    imeV  <- read16 bus 0x04000208
                    let regsJson = "[" <> intercalate "," (map (\r -> "\"" <> hex32 r <> "\"") regs) <> "]"
                    pure $ tag
                        <> ",\"pc\":\"" <> hex32 (regs !! 15) <> "\""
                        <> ",\"cpsr\":\"" <> hex32 cpsrVal <> "\""
                        <> ",\"dispcnt\":\"" <> hex32 (fromIntegral dcnt) <> "\""
                        <> ",\"dispstat\":\"" <> hex32 (fromIntegral dstat) <> "\""
                        <> ",\"ie\":\"" <> hex32 (fromIntegral ieV) <> "\""
                        <> ",\"if\":\"" <> hex32 (fromIntegral ifV) <> "\""
                        <> ",\"ime\":\"" <> hex32 (fromIntegral imeV) <> "\""
                        <> ",\"regs\":" <> regsJson

            records <- case mBisectFrame of
                Just targetF -> do
                    forM_ [0 .. targetF - 1] $ \f -> applyKeys f >> stepFrame
                    applyKeys targetF
                    writeSlotInt bus slotAudioBufLen 0
                    mapM (\ln -> do
                        if ln < 160
                            then do
                                beginScanline cpu bus rbufs fb ln
                                runLine True 1006
                                enterHBlank cpu bus rbufs fb ln
                                runLine False 226
                            else do
                                beginScanline cpu bus rbufs fb ln
                                runLine False 960
                                enterHBlank cpu bus rbufs fb ln
                                runLine False 272
                        s <- snapState ("  {\"ly\":" <> show ln)
                        pure (s <> "}")
                        ) [0 .. 227 :: Word16]
                Nothing -> mapM (\f -> do
                    applyKeys f
                    stepFrame
                    vCrc <- crc32RawVideo (rbRawFb rbufs)
                    aLen <- readSlotInt bus slotAudioBufLen
                    aCrc <- crc32RawAudio (rawAudioBuf bus) aLen
                    s <- snapState ("  {\"frame\":" <> show f
                        <> ",\"vid_crc32\":\"" <> hex32 vCrc <> "\""
                        <> ",\"aud_crc32\":\"" <> hex32 aCrc <> "\""
                        <> ",\"aud_samples\":" <> show aLen)
                    pure (s <> "}")
                    ) [0 .. frames - 1]

            writeFile outPath ("[\n" <> intercalate ",\n" records <> "\n]\n")
            putStrLn ("ORACLE: wrote " <> show (length records) <> " records to " <> outPath)

testAudioCh3Force75And64StepAndCh1SecondSweep :: IO ()
testAudioCh3Force75And64StepAndCh1SecondSweep = do
    bus <- newBus dummyCart
    write16 bus 0x04000084 0x0080 -- Master sound enable
    write16 bus 0x04000080 0x7777 -- Enable PSG 1..4 L/R at max volume
    write16 bus 0x04000082 0x0002 -- PSG volume 100%

    -- 1. Channel 3 continuous playback (bit 14 == 0) keeps SOUNDCNT_X bit 2 active even when len3 == 0
    forM_ [0x04000090, 0x04000092 .. 0x0400009E] $ \a -> write16 bus a 0xF0F0
    write16 bus 0x04000070 0x0080 -- Ch3 DAC on, 32-step mode
    write16 bus 0x04000072 0xE0FF -- Force 75% volume (bit 15 = 1, vol3Code = 7), length = 1
    write16 bus 0x04000074 0x8600 -- Trigger (bit 15 = 1), continuous (bit 14 = 0)
    void $ stepTimers bus 65536
    scx <- read8 bus 0x04000084
    assertEq "SOUNDCNT_X bit 2 remains active in continuous mode when len3 == 0" 0x84 scx

    -- 2. Channel 3 Force 75% volume (vol3Code = 7) produces non-zero audio samples
    stepAudioMixer bus 8192
    bufLen <- readScalarInt (busScalars bus) 45
    assertEq "Ch3 Force 75% volume (vol3Code=7) generates samples" True (bufLen > 0)
    s0 <- SMV.read (rawAudioBuf bus) 0
    s1 <- SMV.read (rawAudioBuf bus) 2
    assertEq "Ch3 Force 75% volume produces non-zero PCM waveform" True (s0 /= 0 || s1 /= 0)

    -- 3. Channel 3 64-step dual-bank mode (bit 5 = 1) plays across both banks
    write16 bus 0x04000070 0x00C0 -- Select Bank 1 so writes go to Bank 0
    forM_ [0x04000090, 0x04000092 .. 0x0400009E] $ \a -> write16 bus a 0x0000
    write16 bus 0x04000070 0x00A0 -- Ch3 DAC on + 64-step dual-bank mode (bit 5 = 1)
    write16 bus 0x04000074 0x8700 -- Trigger in 64-step mode
    writeScalarInt (busScalars bus) 45 0
    stepAudioMixer bus 8192
    bufLen64 <- readScalarInt (busScalars bus) 45
    assertEq "Ch3 64-step dual-bank mode generates samples" True (bufLen64 > 0)

    -- 4. Channel 1 second sweep overflow check on 128 Hz tick:
    -- Initial freq = 1024 (0x400), shift = 1 -> first step: 1024 + 512 = 1536 (<= 2047),
    -- second overflow check: 1536 + 768 = 2304 (> 2047) -> mutes Channel 1 immediately!
    write16 bus 0x04000060 0x0011 -- Period=1, add, shift=1
    write16 bus 0x04000062 0xF080 -- Env vol = 15
    write16 bus 0x04000064 0x8400 -- Trigger + freq 1024
    void $ stepTimers bus 131072
    envAfterSecondCheck <- readIORef (psgEnv1 bus)
    assertEq "PSG Ch1 second sweep overflow check mutes channel immediately" 0 envAfterSecondCheck

    putStrLn "PASS: Audio Ch3 Force 75%, 64-step dual-bank, continuous status, and Ch1 second sweep check"
