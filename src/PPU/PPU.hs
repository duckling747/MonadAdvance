module PPU.PPU
    ( beginScanline
    , enterHBlank
    ) where

import CPU.Core (CPU, triggerIRQ)
import Data.Bits ((.&.), (.|.), clearBit, setBit, shiftR, testBit, Bits (shiftL))
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Word (Word16, Word32)
import Data.Int (Int16, Int32)
import Memory.Bus (readScalarInt, writeScalarInt)
import Memory.Bus (Bus (lastBiosWord, ppuFlushHook, busScalars), ScalarSlot, slotBg2RefX, slotBg2RefY, slotBg3RefX, slotBg3RefY, readSlotI32, writeSlotI32, raiseIrqFlag, read16, runVBlankDma, write8Raw, write16, runHBlankDma, read32)
import PPU.Render (RenderBuffers, renderScanlineRange)
import Data.IORef (writeIORef)
import Control.Monad (when)

deliverIrqs :: CPU -> Bus -> IO ()
deliverIrqs cpu bus = do
    ime     <- read16 bus 0x04000208
    ieFlags <- read16 bus 0x04000200
    ifFlags <- read16 bus 0x04000202
    let activeIrqs = ieFlags .&. ifFlags
    when (testBit ime 0 && activeIrqs /= 0) $ do
        biosIf <- read16 bus 0x03007FF8
        write16 bus 0x03007FF8 (biosIf .|. activeIrqs)
        writeIORef (lastBiosWord bus) 0xE25EF004
        triggerIRQ cpu

beginScanline :: CPU -> Bus -> RenderBuffers -> SMV.IOVector Word32 -> Word16 -> IO ()
beginScanline _cpu bus rbufs fb line = do
    write8Raw bus 0x04000006 (fromIntegral line)
    write8Raw bus 0x04000007 (fromIntegral (line `shiftR` 8))

    if line < 160
        then do
            writeScalarInt (busScalars bus) 13 0
            writeScalarInt (busScalars bus) 36 0
            writeIORef (ppuFlushHook bus) $ \targetDot -> do
                prev <- readScalarInt (busScalars bus) 36
                when (targetDot > prev) $ do
                    renderScanlineRange bus rbufs fb (fromIntegral line) prev targetDot
                    writeScalarInt (busScalars bus) 36 targetDot
        else do
            writeScalarInt (busScalars bus) 36 240
            writeIORef (ppuFlushHook bus) (\_ -> pure ())

    dispstat <- read16 bus 0x04000004
    let lyc      = (dispstat `shiftR` 8) .&. 0xFF
        vblank   = line >= 160 && line < 227
        vcountEq = line == lyc
        st1      = if vblank then setBit dispstat 0 else clearBit dispstat 0
        st2      = if vcountEq then setBit st1 2 else clearBit st1 2
        st3      = clearBit st2 1

    write8Raw bus 0x04000004 (fromIntegral st3)
    write8Raw bus 0x04000005 (fromIntegral (st3 `shiftR` 8))

    when (line == 160) $ do
        r2x <- read32 bus 0x04000028
        r2y <- read32 bus 0x0400002C
        r3x <- read32 bus 0x04000038
        r3y <- read32 bus 0x0400003C
        writeSlotI32 bus slotBg2RefX ((fromIntegral (r2x `shiftL` 4) :: Int32) `shiftR` 4)
        writeSlotI32 bus slotBg2RefY ((fromIntegral (r2y `shiftL` 4) :: Int32) `shiftR` 4)
        writeSlotI32 bus slotBg3RefX ((fromIntegral (r3x `shiftL` 4) :: Int32) `shiftR` 4)
        writeSlotI32 bus slotBg3RefY ((fromIntegral (r3y `shiftL` 4) :: Int32) `shiftR` 4)

        runVBlankDma bus
        when (testBit st3 3) $ raiseIrqFlag bus 0

    when (vcountEq && testBit st3 5) $ raiseIrqFlag bus 2

enterHBlank :: CPU -> Bus -> RenderBuffers -> SMV.IOVector Word32 -> Word16 -> IO ()
enterHBlank cpu bus rbufs fb line = do
    when (line < 160) $ do
        prev <- readScalarInt (busScalars bus) 36
        when (prev < 240) $
            renderScanlineRange bus rbufs fb (fromIntegral line) prev 240
        writeScalarInt (busScalars bus) 36 240
        dispcnt <- read16 bus 0x04000000
        when (not (testBit dispcnt 7)) $ do
            pb2 <- fromIntegral <$> read16 bus 0x04000022 :: IO Int16
            pd2 <- fromIntegral <$> read16 bus 0x04000026 :: IO Int16
            pb3 <- fromIntegral <$> read16 bus 0x04000032 :: IO Int16
            pd3 <- fromIntegral <$> read16 bus 0x04000036 :: IO Int16
            let addRef :: ScalarSlot -> Int16 -> IO ()
                addRef sl d = do
                    cur <- readSlotI32 bus sl
                    writeSlotI32 bus sl (cur + fromIntegral d)
            addRef slotBg2RefX pb2
            addRef slotBg2RefY pd2
            addRef slotBg3RefX pb3
            addRef slotBg3RefY pd3

    dispstatNow <- read16 bus 0x04000004
    let stHb = setBit dispstatNow 1
    write8Raw bus 0x04000004 (fromIntegral stHb)
    write8Raw bus 0x04000005 (fromIntegral (stHb `shiftR` 8))

    when (line < 160) $
        runHBlankDma bus
    when (testBit dispstatNow 4) $ raiseIrqFlag bus 1

    deliverIrqs cpu bus

