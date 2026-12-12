module PPU.PPU
    ( beginScanline
    , enterHBlank
    ) where

import CPU.Core (CPU, triggerIRQ)
import Data.Bits ((.&.), (.|.), clearBit, setBit, shiftR, testBit, Bits (shiftL))
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Word (Word16, Word32)
import Data.Int (Int16, Int32)
import Memory.Bus (writeScalarInt)
import Memory.Bus (Bus (bg2RefX, bg2RefY, bg3RefX, bg3RefY, dma1Src, ppuFlushHook, renderedDot, busScalars), raiseIrqFlag, read8, read16, runVBlankDma, write16, runHBlankDma, read32)
import PPU.Render (RenderBuffers, renderScanlineRange)
import Data.IORef (modifyIORef', readIORef, writeIORef)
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
        triggerIRQ cpu

beginScanline :: CPU -> Bus -> RenderBuffers -> SMV.IOVector Word32 -> Word16 -> IO ()
beginScanline cpu bus rbufs fb line = do
    write16 bus 0x04000006 line

    if line < 160
        then do
            writeScalarInt (busScalars bus) 13 0
            writeIORef (renderedDot bus) 0
            writeIORef (ppuFlushHook bus) $ \targetDot -> do
                prev <- readIORef (renderedDot bus)
                when (targetDot > prev) $ do
                    renderScanlineRange bus rbufs fb (fromIntegral line) prev targetDot
                    writeIORef (renderedDot bus) targetDot
        else do
            writeIORef (renderedDot bus) 240
            writeIORef (ppuFlushHook bus) (\_ -> pure ())

    dispstat <- read16 bus 0x04000004
    let lyc      = (dispstat `shiftR` 8) .&. 0xFF
        vblank   = line >= 160 && line < 227
        vcountEq = line == lyc
        st1      = if vblank then setBit dispstat 0 else clearBit dispstat 0
        st2      = if vcountEq then setBit st1 2 else clearBit st1 2
        st3      = clearBit st2 1

    write16 bus 0x04000004 st3

    when (line == 160) $ do
        r2x <- read32 bus 0x04000028
        r2y <- read32 bus 0x0400002C
        r3x <- read32 bus 0x04000038
        r3y <- read32 bus 0x0400003C
        writeIORef (bg2RefX bus) ((fromIntegral (r2x `shiftL` 4) :: Int32) `shiftR` 4)
        writeIORef (bg2RefY bus) ((fromIntegral (r2y `shiftL` 4) :: Int32) `shiftR` 4)
        writeIORef (bg3RefX bus) ((fromIntegral (r3x `shiftL` 4) :: Int32) `shiftR` 4)
        writeIORef (bg3RefY bus) ((fromIntegral (r3y `shiftL` 4) :: Int32) `shiftR` 4)

        ident <- read32 bus 0x03005f50
        when (ident == 0x68736d53) $ do
            cnt <- read8 bus 0x03005f54
            let slot = if cnt > 0 && cnt <= 7 then fromIntegral (7 - cnt) else 0 :: Word32
            writeIORef (dma1Src bus) (0x030062a0 + slot * 0xE0)

        runVBlankDma bus
        when (testBit st3 3) $ raiseIrqFlag bus 0

    when (vcountEq && testBit st3 5) $ raiseIrqFlag bus 2
    deliverIrqs cpu bus

enterHBlank :: CPU -> Bus -> RenderBuffers -> SMV.IOVector Word32 -> Word16 -> IO ()
enterHBlank cpu bus rbufs fb line = do
    when (line < 160) $ do
        prev <- readIORef (renderedDot bus)
        when (prev < 240) $
            renderScanlineRange bus rbufs fb (fromIntegral line) prev 240
        writeIORef (renderedDot bus) 240
        writeIORef (ppuFlushHook bus) (\_ -> pure ())
        pb2 <- fromIntegral <$> read16 bus 0x04000022 :: IO Int16
        pd2 <- fromIntegral <$> read16 bus 0x04000026 :: IO Int16
        pb3 <- fromIntegral <$> read16 bus 0x04000032 :: IO Int16
        pd3 <- fromIntegral <$> read16 bus 0x04000036 :: IO Int16
        modifyIORef' (bg2RefX bus) (+ fromIntegral pb2)
        modifyIORef' (bg2RefY bus) (+ fromIntegral pd2)
        modifyIORef' (bg3RefX bus) (+ fromIntegral pb3)
        modifyIORef' (bg3RefY bus) (+ fromIntegral pd3)

    dispstatNow <- read16 bus 0x04000004
    write16 bus 0x04000004 (setBit dispstatNow 1)

    when (line < 160) $ do
        runHBlankDma bus
        when (testBit dispstatNow 4) $ raiseIrqFlag bus 1

    deliverIrqs cpu bus
