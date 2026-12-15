{-# LANGUAGE OverloadedStrings, UnboxedTuples #-}

module Main (main) where

import Control.Monad.ST (runST)
import Data.Primitive.ByteArray (fillByteArray, newByteArray, unsafeFreezeByteArray)
import Cartridge (Cartridge(..), SaveType(..), SensorType(..), loadCartridge)
import Control.Monad (forM_, unless, void, when)
import CPU.ALU (barrelShiftImm)
import CPU.Core (CPU(..), getReg, newCPU, setReg, stepCPU)
import CPU.Instruction (ShiftType(..))
import Data.Bits ((.&.))
import Data.IORef (readIORef)
import Data.List (isInfixOf, isSuffixOf, sort)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Bits ((.|.), shiftL)
import Data.Word (Word8, Word16, Word32)
import Numeric (showHex)
import Memory.Bus
    ( Bus(..)
    , halted
    , newBus
    , read8
    , read32
    , readScalarInt
    , stepTimers
    , write16
    , write32
    , writeScalarInt
    )
import PPU.PPU (beginScanline, enterHBlank)
import PPU.Render (newRenderBuffers)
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
    stepCPU cpu bus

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
                                            stepCPU cpu bus
                                            okInt <- readScalarInt (busScalars bus) 14
                                            cycles <- readScalarInt (busScalars bus) 15
                                            unless (okInt == 0) $ do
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
                                            stepCPU cpu bus
                                            okInt <- readScalarInt (busScalars bus) 14
                                            cycles <- readScalarInt (busScalars bus) 15
                                            unless (okInt == 0) $ do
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
                                            stepCPU cpu bus
                                            okInt <- readScalarInt (busScalars bus) 14
                                            cycles <- readScalarInt (busScalars bus) 15
                                            unless (okInt == 0) $ do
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
