module PPU.PPU
    ( beginScanline
    , enterHBlank
    , beginScanlineDeferred
    , enterHBlankDeferred
    , renderDeferredFrame
    ) where

import CPU.Core (CPU, triggerIRQ)
import Data.Bits ((.&.), (.|.), clearBit, setBit, shiftR, testBit, Bits (shiftL))
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Word (Word16, Word32)
import Data.Int (Int16, Int32)
import Memory.Bus (readScalarInt, writeScalarInt)
import Memory.Bus (Bus (lastBiosWord, ppuFlushHook, busScalars), ScalarSlot, slotBg2RefX, slotBg2RefY, slotBg3RefX, slotBg3RefY, readSlotI32, writeSlotI32, raiseIrqFlag, read16, runVBlankDma, write16, runHBlankDma, read32)
import PPU.Render (RenderBuffers, renderScanlineRange)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Vector.Unboxed.Mutable qualified as MV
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
    write16 bus 0x04000006 line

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

    write16 bus 0x04000004 st3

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
    write16 bus 0x04000004 (setBit dispstatNow 1)

    when (line < 160) $
        runHBlankDma bus
    when (testBit dispstatNow 4) $ raiseIrqFlag bus 1

    deliverIrqs cpu bus

beginScanlineDeferred
    :: CPU -> Bus -> Bus -> RenderBuffers -> SMV.IOVector Word32
    -> MV.IOVector Int32 -> IORef Bool -> Word16 -> IO ()
beginScanlineDeferred _cpu bus snapBus rbufs fb affSnap midDirtyRef line = do
    dispstat <- read16 bus 0x04000004
    let vcountTarget = (dispstat `shiftR` 8) .&. 0xFF
        vcountMatch  = line == vcountTarget
        dispstat1    = (if line >= 160 && line <= 226 then setBit dispstat 0 else clearBit dispstat 0)
        dispstat2    = clearBit dispstat1 1
        dispstat3    = if vcountMatch then setBit dispstat2 2 else clearBit dispstat2 2

    write16 bus 0x04000006 line
    write16 bus 0x04000004 dispstat3

    if line < 160
        then do
            writeScalarInt (busScalars bus) 13 0
            writeScalarInt (busScalars bus) 36 0
            let !y = fromIntegral line :: Int
                !base = y * 4
            r2x <- readSlotI32 bus slotBg2RefX
            r2y <- readSlotI32 bus slotBg2RefY
            r3x <- readSlotI32 bus slotBg3RefX
            r3y <- readSlotI32 bus slotBg3RefY
            MV.unsafeWrite affSnap base       r2x
            MV.unsafeWrite affSnap (base + 1) r2y
            MV.unsafeWrite affSnap (base + 2) r3x
            MV.unsafeWrite affSnap (base + 3) r3y
            writeIORef (ppuFlushHook bus) $ \targetDot -> do
                prev <- readScalarInt (busScalars bus) 36
                when (targetDot > prev) $ do
                    wasDirty <- readIORef midDirtyRef
                    when (not wasDirty) $ do
                        writeIORef midDirtyRef True
                        let catchUp !cy
                                | cy >= y = pure ()
                                | otherwise = do
                                    let !cbase = cy * 4
                                    r2x0 <- MV.unsafeRead affSnap cbase
                                    r2y0 <- MV.unsafeRead affSnap (cbase + 1)
                                    r3x0 <- MV.unsafeRead affSnap (cbase + 2)
                                    r3y0 <- MV.unsafeRead affSnap (cbase + 3)
                                    writeSlotI32 snapBus slotBg2RefX r2x0
                                    writeSlotI32 snapBus slotBg2RefY r2y0
                                    writeSlotI32 snapBus slotBg3RefX r3x0
                                    writeSlotI32 snapBus slotBg3RefY r3y0
                                    renderScanlineRange snapBus rbufs fb cy 0 240
                                    catchUp (cy + 1)
                        catchUp 0
                    renderScanlineRange bus rbufs fb y prev targetDot
                    writeScalarInt (busScalars bus) 36 targetDot
        else do
            writeScalarInt (busScalars bus) 36 240
            writeIORef (ppuFlushHook bus) (\_ -> pure ())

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
        when (testBit dispstat3 3) $ raiseIrqFlag bus 0

    when (vcountMatch && testBit dispstat3 5) $ raiseIrqFlag bus 2

enterHBlankDeferred :: CPU -> Bus -> Bus -> RenderBuffers -> SMV.IOVector Word32 -> MV.IOVector Int32 -> IORef Bool -> Word16 -> IO ()
enterHBlankDeferred _cpu bus snapBus rbufs fb affSnap midDirtyRef line = do
    when (line < 160) $ do
        dirty <- readIORef midDirtyRef
        when dirty $ do
            renderedDot <- readScalarInt (busScalars bus) 36
            when (renderedDot < 240) $
                renderScanlineRange bus rbufs fb (fromIntegral line) renderedDot 240
        writeScalarInt (busScalars bus) 36 240
        let !y = fromIntegral line :: Int
        writeIORef (ppuFlushHook bus) $ \_ -> do
            wasDirty <- readIORef midDirtyRef
            when (not wasDirty) $ do
                writeIORef midDirtyRef True
                let catchUp !cy
                        | cy > y = pure ()
                        | otherwise = do
                            let !cbase = cy * 4
                            r2x0 <- MV.unsafeRead affSnap cbase
                            r2y0 <- MV.unsafeRead affSnap (cbase + 1)
                            r3x0 <- MV.unsafeRead affSnap (cbase + 2)
                            r3y0 <- MV.unsafeRead affSnap (cbase + 3)
                            writeSlotI32 snapBus slotBg2RefX r2x0
                            writeSlotI32 snapBus slotBg2RefY r2y0
                            writeSlotI32 snapBus slotBg3RefX r3x0
                            writeSlotI32 snapBus slotBg3RefY r3y0
                            renderScanlineRange snapBus rbufs fb cy 0 240
                            catchUp (cy + 1)
                catchUp 0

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

    dispstat <- read16 bus 0x04000004
    let dispstat' = setBit dispstat 1
    write16 bus 0x04000004 dispstat'

    when (testBit dispstat' 4) $
        raiseIrqFlag bus 1

    when (line < 160) $
        runHBlankDma bus

    writeIORef (ppuFlushHook bus) (\_ -> pure ())

renderDeferredFrame :: Bus -> RenderBuffers -> SMV.IOVector Word32 -> MV.IOVector Int32 -> IO ()
renderDeferredFrame snapBus rbufs fb affSnap = go 0
  where
    go !y
        | y >= 160 = pure ()
        | otherwise = do
            let !base = y * 4
            r2x <- MV.unsafeRead affSnap base
            r2y <- MV.unsafeRead affSnap (base + 1)
            r3x <- MV.unsafeRead affSnap (base + 2)
            r3y <- MV.unsafeRead affSnap (base + 3)
            writeSlotI32 snapBus slotBg2RefX r2x
            writeSlotI32 snapBus slotBg2RefY r2y
            writeSlotI32 snapBus slotBg3RefX r3x
            writeSlotI32 snapBus slotBg3RefY r3y
            renderScanlineRange snapBus rbufs fb y 0 240
            go (y + 1)
