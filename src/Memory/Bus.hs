{-# LANGUAGE BangPatterns, RecordWildCards, StrictData, UnboxedTuples, MagicHash #-}

module Memory.Bus
    ( module Memory.Types
    , newBus
    , read8, read16, read32
    , write8, write8Raw, write16, write32
    , traceAudio
    , resetRam
    , raiseIrqFlag
    , stepTimers
    , runVBlankDma
    , runHBlankDma
    , loadSaveFile
    , writeSaveFile
    , memoryAccessCycles
    ) where

import Memory.Types
import Memory.Save
import Memory.DMA qualified as DMA
import Memory.DMA (DmaMemOps(..))
import Audio.Mixer
import Cartridge (Cartridge(..), SaveType(..), SensorType(..))
import Control.Monad (unless, when)
import Data.Bits ((.&.), (.|.), clearBit, complement, setBit, shiftL, shiftR, testBit)
import Data.Foldable (forM_)
import Data.Int (Int32)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Primitive.ByteArray (sizeofByteArray)
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32, Word64)


newBus :: Cartridge -> IO Bus
newBus cart = do
    ewram         <- MV.replicate 0x40000 0
    iwram         <- MV.replicate 0x8000 0
    ioRegs        <- MV.replicate 0x400 0
    waveRam       <- MV.replicate 32 0
    palette       <- MV.replicate 0x400 0
    vram          <- MV.replicate 0x18000 0
    oam           <- MV.replicate 0x400 0
    timersReload  <- MV.replicate 4 0
    timersSub     <- MV.replicate 4 0
    flash         <- MV.replicate 0x20000 0xFF
    saveDirty     <- newIORef 0
    flashBank     <- newIORef 0
    flashState    <- newIORef 0
    flashIdMode   <- newIORef False
    eepromBuffer  <- newIORef []
    eepromOut     <- newIORef 0
    eepromBits    <- newIORef 0
    eepromAddrBits <- newIORef 0
    halted        <- newIORef False
    fifoABuf      <- MV.replicate 32 0
    fifoBBuf      <- MV.replicate 32 0
    dsHistA       <- MV.replicate 8 0
    dsHistB       <- MV.replicate 8 0
    xfeedBufL     <- MV.replicate 32 0
    xfeedBufR     <- MV.replicate 32 0
    xfeedIdx      <- newIORef 0
    hleLastWav    <- MV.replicate 12 0
    hleLastPtr    <- MV.replicate 12 0
    hleMixL       <- MV.replicate 0x640 0
    hleMixR       <- MV.replicate 0x640 0
    audioBuf      <- SMV.replicate 8192 0
    rawAudioBuf   <- SMV.replicate 8192 0
    audioCycleSub <- newIORef 0
    audioRateNum  <- newIORef 375
    psgLfsr       <- newIORef 0x7FFF
    psgEnv1       <- newIORef 0
    psgEnv2       <- newIORef 0
    psgEnv4       <- newIORef 0
    psgLen1       <- newIORef 0
    psgLen2       <- newIORef 0
    psgLen3       <- newIORef 0
    psgLen4       <- newIORef 0
    psgEnvSub     <- newIORef 0
    psgLenSub     <- newIORef 0
    psgSweepSub   <- newIORef 0
    gpioData      <- newIORef 0
    gpioDir       <- newIORef 0
    gpioCtrl      <- newIORef 0
    rtcState      <- newIORef 0
    rtcBits       <- newIORef 0
    rtcShift      <- newIORef 0
    rtcCmd        <- newIORef 0
    rtcData       <- newIORef []
    lastOpcode      <- newIORef 0
    lastBiosWord    <- newIORef 0xE129F000
    waitStates      <- MV.replicate 18 0
    dmaStallCycles  <- newIORef 0
    ppuFlushHook    <- newIORef (\_ -> pure ())
    scanlineCycle   <- newIORef 0
    renderedDot     <- newIORef 240
    dmaActiveCh     <- newIORef 4
    dmaPendingMask  <- newIORef 0
    -- Default WAITCNT (0x0000): N=4, WS0 S=2, WS1 S=4, WS2 S=8, SRAM=4, Prefetch=0
    forM_ [0..7] $ \i -> MV.write waitStates i 4
    MV.write waitStates 8  2
    MV.write waitStates 9  2
    MV.write waitStates 10 4
    MV.write waitStates 11 4
    MV.write waitStates 12 8
    MV.write waitStates 13 8
    MV.write waitStates 14 4
    MV.write waitStates 15 4
    MV.write waitStates 16 0
    MV.write waitStates 17 2
    -- BG2PA..BG3PD default to 0x0000 at hardware/BIOS reset (matches mGBA GBASkipBIOS)
    MV.write ioRegs 0x88  0x00
    MV.write ioRegs 0x89  0x02 -- SOUNDBIAS default 0x0200
    MV.write ioRegs 0x130 0xFF
    MV.write ioRegs 0x131 0x03
    MV.write ioRegs 0x300 0x01 -- POSTFLG: post-BIOS boot state
    solarLevel   <- newIORef 160
    solarCounter <- newIORef 0
    gyroSample   <- newIORef 0x06C0
    gyroShift    <- newIORef 0x06C0
    tiltX        <- newIORef 0x03A0
    tiltY        <- newIORef 0x03A0
    busScalars   <- MV.replicate 48 0
    MV.unsafeWrite busScalars 10 0x7FFF
    MV.unsafeWrite busScalars 22 375
    MV.unsafeWrite busScalars 36 240
    let rom = romData cart
        cartSaveType = saveType cart
        cartSensorType = sensorType cart
    pure Bus { .. }


traceAudio :: Bus -> String -> IO ()
traceAudio _ _ = pure ()

writeIORef' :: IORef a -> a -> IO ()
writeIORef' ref !val = writeIORef ref val

vramOffset :: Word32 -> Int
vramOffset addr =
    let off = fromIntegral (addr .&. 0x1FFFF)
    in if off >= 0x18000 then off - 0x8000 else off

{-# INLINE isUnmappedBitmapVramMirror #-}
isUnmappedBitmapVramMirror :: MV.IOVector Word8 -> Word32 -> IO Bool
isUnmappedBitmapVramMirror ioRegs addr = do
    let off = addr .&. 0x1FFFF
    if off >= 0x18000 && off < 0x1C000
        then do
            dcLo <- MV.unsafeRead ioRegs 0x00
            pure ((dcLo .&. 0x7) >= 3)
        else pure False

resetRam :: Bus -> Word8 -> IO ()
resetRam Bus{..} flags = do
    if testBit flags 0 then MV.set ewram 0 else pure ()
    if testBit flags 1 then MV.set (MV.slice 0 0x7E00 iwram) 0 else pure ()
    if testBit flags 2 then MV.set palette 0 else pure ()
    if testBit flags 3 then MV.set vram 0 else pure ()
    if testBit flags 4 then MV.set oam 0 else pure ()

raiseIrqFlag :: Bus -> Int -> IO ()
raiseIrqFlag bus bitIdx = do
    cur <- read16 bus 0x04000202
    let next = setBit cur bitIdx
    write8Raw bus 0x04000202 (fromIntegral next)
    write8Raw bus 0x04000203 (fromIntegral (next `shiftR` 8))
    ieFlags <- read16 bus 0x04000200
    if (ieFlags .&. next) /= 0
        then writeIORef (halted bus) False >> writeScalarInt (busScalars bus) 27 0
        else pure ()

readBiosWord :: Word32 -> Word32
readBiosWord addr
    | addr >= 0x100 && addr < 0x220 =
        let idx = (addr - 0x100) `shiftR` 3
        in if testBit addr 2
            then 0xE12FFF1E -- BX LR
            else 0xEF000080 .|. idx -- SWI (0x80 + idx)
    | otherwise = case addr of
        0x18 -> 0xE92D500F
        0x1C -> 0xE3A00301
        0x20 -> 0xE28FE000
        0x24 -> 0xE510F004
        0x28 -> 0xE8BD500F
        0x2C -> 0xE25EF004
        _    -> 0xE1A00000

read8 :: Bus -> Word32 -> IO Word8
read8 Bus{..} addr = case addr `shiftR` 24 of
    0x00 -> if addr < 0x4000
            then do
                curPc <- (fromIntegral <$> readScalarW64 busScalars 21 :: IO Word32)
                w <- if curPc < 0x4000
                        then do
                            let bw = readBiosWord (addr .&. complement 3)
                            writeIORef lastBiosWord bw
                            pure bw
                        else readIORef lastBiosWord
                let shiftAmt = fromIntegral (addr .&. 3) * 8
                pure (fromIntegral ((w `shiftR` shiftAmt) .&. 0xFF))
            else do
                op <- (fromIntegral <$> readScalarW64 busScalars 20 :: IO Word32)
                let shiftAmt = fromIntegral (addr .&. 3) * 8
                pure (fromIntegral ((op `shiftR` shiftAmt) .&. 0xFF))
    0x02 -> MV.unsafeRead ewram   (fromIntegral (addr .&. 0x3FFFF))
    0x03 -> MV.unsafeRead iwram   (fromIntegral (addr .&. 0x7FFF))
    0x04 -> let off = addr .&. 0xFFFFFF
            in if off >= 0x90 && off <= 0x9F
                then do
                    s3L <- MV.read ioRegs 0x70
                    let playBank  = if testBit s3L 6 then 1 else 0
                        writeBank = 1 - playBank
                    MV.read waveRam (writeBank * 16 + fromIntegral (off - 0x90))
                else if off == 0x84
                    then do
                        base84 <- MV.read ioRegs 0x84
                        if not (testBit base84 7)
                            then pure 0
                            else do
                                a1 <- MV.unsafeRead hleLastWav 4
                                a2 <- MV.unsafeRead hleLastWav 5
                                l3 <- readIORef psgLen3
                                s3 <- MV.read ioRegs 0x70
                                s3X <- MV.read ioRegs 0x75
                                a4 <- MV.unsafeRead hleLastWav 6
                                let !b0 = if a1 /= 0 then 0x01 else 0
                                    !b1 = if a2 /= 0 then 0x02 else 0
                                    !b2 = if testBit s3 7 && (not (testBit s3X 6) || l3 > 0) then 0x04 else 0
                                    !b3 = if a4 /= 0 then 0x08 else 0
                                pure ((base84 .&. 0x80) .|. b0 .|. b1 .|. b2 .|. b3)
                else if off == 0xB8 || off == 0xB9 || off == 0xC4 || off == 0xC5
                     || off == 0xD0 || off == 0xD1 || off == 0xDC || off == 0xDD
                    then pure 0
                else if off < 0x400
                    then MV.read ioRegs (fromIntegral off)
                    else pure 0
    0x05 -> MV.unsafeRead palette (fromIntegral (addr .&. 0x3FF))
    0x06 -> do { u <- isUnmappedBitmapVramMirror ioRegs addr; if u then pure 0 else MV.unsafeRead vram (vramOffset addr) }
    0x07 -> MV.unsafeRead oam     (fromIntegral (addr .&. 0x3FF))
    r | r >= 0x08 && r <= 0x0D ->
        if cartSaveType == SaveEEPROM && r == 0x0D && (sizeofByteArray rom <= 0x01000000 || (addr .&. 0x01FFFF00) == 0x01FFFF00)
            then do
                flushPendingEeprom6Bit Bus{..}
                remBits <- readIORef eepromBits
                if remBits > 0
                    then do
                        out <- readIORef eepromOut
                        let b = fromIntegral ((out `shiftR` (remBits - 1)) .&. 1) :: Word8
                        writeIORef eepromBits (remBits - 1)
                        pure b
                    else pure 1
            else do
                gCtrl <- fromIntegral <$> readScalarInt busScalars 28 :: IO Word8
                if testBit gCtrl 0 && (addr == 0x080000C4 || addr == 0x080000C6 || addr == 0x080000C8)
                    then case addr of
                        0x080000C4 -> readIORef gpioData
                        0x080000C6 -> readIORef gpioDir
                        _          -> pure gCtrl
                    else
                        let offset = fromIntegral (addr .&. 0x01FFFFFF)
                        in if offset < sizeofByteArray rom
                            then pure (rdRom8 rom offset)
                            else
                                let hw = (addr `shiftR` 1) .&. 0xFFFF
                                    shiftAmt = fromIntegral (addr .&. 1) * 8
                                in pure (fromIntegral ((hw `shiftR` shiftAmt) .&. 0xFF))
    r | r == 0x0E || r == 0x0F ->
        if cartSensorType == SensorTilt && (addr == 0x0E008200 || addr == 0x0E008300 || addr == 0x0E008400 || addr == 0x0E008500)
            then case addr of
                0x0E008200 -> fromIntegral . (.&. 0xFF) <$> readIORef tiltX
                0x0E008300 -> (\x -> fromIntegral ((x `shiftR` 8) .&. 0x0F) .|. 0x80) <$> readIORef tiltX
                0x0E008400 -> fromIntegral . (.&. 0xFF) <$> readIORef tiltY
                _          -> (\y -> fromIntegral ((y `shiftR` 8) .&. 0x0F)) <$> readIORef tiltY
            else case cartSaveType of
                SaveSRAM -> MV.read flash (fromIntegral (addr .&. 0x7FFF))
                _ -> do
                    let off = fromIntegral (addr .&. 0xFFFF)
                    idMode <- readIORef flashIdMode
                    if idMode && off < 2
                        then case cartSaveType of
                            SaveFlash64K -> pure (if off == 0 then 0x32 else 0x1B) -- Panasonic 64K
                            _            -> pure (if off == 0 then 0xC2 else 0x09) -- Macronix 128K
                        else do
                            bank <- readIORef flashBank
                            MV.read flash (bank * 0x10000 + off)
    _ -> do
        op <- (fromIntegral <$> readScalarW64 busScalars 20 :: IO Word32)
        let shiftAmt = fromIntegral (addr .&. 3) * 8
        pure (fromIntegral ((op `shiftR` shiftAmt) .&. 0xFF))

read16 :: Bus -> Word32 -> IO Word16
read16 bus@Bus{..} addr =
    let aligned = addr .&. complement 1
    in case addr `shiftR` 24 of
        r | r == 0x0E || r == 0x0F -> do
            b <- fromIntegral <$> read8 bus addr :: IO Word16
            pure (b .|. (b `shiftL` 8))
        0x02 -> rdByteArr16 ewram (fromIntegral (aligned .&. 0x3FFFF))
        0x03 -> rdByteArr16 iwram (fromIntegral (aligned .&. 0x7FFF))
        0x04 -> let off = aligned .&. 0xFFFFFF
                in if off == 0xB8 || off == 0xC4 || off == 0xD0 || off == 0xDC
                    then pure 0
                else if off < 0x400 && off /= 0x84 && (off < 0x90 || off > 0x9F)
                    then rdByteArr16 ioRegs (fromIntegral off)
                    else do
                        b0 <- fromIntegral <$> read8 bus aligned
                        b1 <- fromIntegral <$> read8 bus (aligned + 1)
                        pure (b0 .|. (b1 `shiftL` 8))
        0x05 -> rdByteArr16 palette (fromIntegral (aligned .&. 0x3FE))
        0x06 -> do { u <- isUnmappedBitmapVramMirror ioRegs aligned; if u then pure 0 else rdByteArr16 vram (vramOffset aligned) }
        0x07 -> rdByteArr16 oam   (fromIntegral (aligned .&. 0x3FE))
        r | r >= 0x08 && r <= 0x0D
            && cartSaveType == SaveEEPROM
            && r == 0x0D && (sizeofByteArray rom <= 0x01000000 || (aligned .&. 0x01FFFF00) == 0x01FFFF00) -> do
                flushPendingEeprom6Bit bus
                remBits <- readIORef eepromBits
                if remBits > 0
                    then do
                        out <- readIORef eepromOut
                        let b = fromIntegral ((out `shiftR` (remBits - 1)) .&. 1) :: Word16
                        writeIORef eepromBits (remBits - 1)
                        pure b
                    else pure 1
        r | r >= 0x08 && r <= 0x0D
            && not (cartSaveType == SaveEEPROM && r == 0x0D && (sizeofByteArray rom <= 0x01000000 || (aligned .&. 0x01FFFF00) == 0x01FFFF00)) -> do
                gCtrl <- fromIntegral <$> readScalarInt busScalars 28 :: IO Word8
                if testBit gCtrl 0 && (aligned == 0x080000C4 || aligned == 0x080000C6 || aligned == 0x080000C8)
                    then case aligned of
                        0x080000C4 -> fromIntegral <$> readIORef gpioData
                        0x080000C6 -> fromIntegral <$> readIORef gpioDir
                        _          -> pure (fromIntegral gCtrl)
                    else
                        let off = fromIntegral (aligned .&. 0x01FFFFFF)
                        in if off + 1 < sizeofByteArray rom
                            then pure (rdRom16 rom off)
                            else pure (fromIntegral ((aligned `shiftR` 1) .&. 0xFFFF))
        _ -> do
            b0 <- fromIntegral <$> read8 bus aligned
            b1 <- fromIntegral <$> read8 bus (aligned + 1)
            pure (b0 .|. (b1 `shiftL` 8))

read32 :: Bus -> Word32 -> IO Word32
read32 bus@Bus{..} addr =
    let aligned = addr .&. complement 3
    in case addr `shiftR` 24 of
        r | r == 0x0E || r == 0x0F -> do
            b <- fromIntegral <$> read8 bus addr :: IO Word32
            pure (b .|. (b `shiftL` 8) .|. (b `shiftL` 16) .|. (b `shiftL` 24))
        0x02 -> rdByteArr32 ewram (fromIntegral (aligned .&. 0x3FFFF))
        0x03 -> rdByteArr32 iwram (fromIntegral (aligned .&. 0x7FFF))
        0x06 -> do { u <- isUnmappedBitmapVramMirror ioRegs aligned; if u then pure 0 else rdByteArr32 vram (vramOffset aligned) }
        r | r >= 0x08 && r <= 0x0D
            && not (cartSaveType == SaveEEPROM && r == 0x0D && (sizeofByteArray rom <= 0x01000000 || (aligned .&. 0x01FFFF00) == 0x01FFFF00)) ->
                let off = fromIntegral (aligned .&. 0x01FFFFFF)
                in if off + 3 < sizeofByteArray rom
                    then pure (rdRom32 rom off)
                    else
                        let lo16 = (aligned `shiftR` 1) .&. 0xFFFF
                            hi16 = ((aligned + 2) `shiftR` 1) .&. 0xFFFF
                        in pure (lo16 .|. (hi16 `shiftL` 16))
        _ -> do
            b0 <- fromIntegral <$> read8 bus aligned
            b1 <- fromIntegral <$> read8 bus (aligned + 1)
            b2 <- fromIntegral <$> read8 bus (aligned + 2)
            b3 <- fromIntegral <$> read8 bus (aligned + 3)
            pure (b0 .|. (b1 `shiftL` 8) .|. (b2 `shiftL` 16) .|. (b3 `shiftL` 24))

write8 :: Bus -> Word32 -> Word8 -> IO ()
write8 bus@Bus{..} addr val = case addr `shiftR` 24 of
    0x02 -> MV.unsafeWrite ewram (fromIntegral (addr .&. 0x3FFFF)) val
    0x03 -> MV.unsafeWrite iwram (fromIntegral (addr .&. 0x7FFF)) val >> modifyIwramGen busScalars
    0x04 -> case addr .&. 0xFFFFFF of
        0x63 -> do
            MV.write ioRegs 0x63 val
            when ((val .&. 0xF8) == 0) $ do
                writeIORef' psgEnv1 0
                MV.unsafeWrite hleLastWav 4 0
        0x65 -> do
            MV.write ioRegs 0x65 val
            when (testBit val 7) $ do
                lo <- MV.read ioRegs 0x62
                hi <- MV.read ioRegs 0x63
                if (hi .&. 0xF8) == 0
                    then do
                        writeIORef' psgEnv1 0
                        MV.unsafeWrite hleLastWav 4 0
                    else do
                        writeIORef' psgEnv1 (fromIntegral ((hi `shiftR` 4) .&. 0xF))
                        MV.unsafeWrite hleLastWav 4 1
                writeIORef' psgLen1 (64 - fromIntegral (lo .&. 0x3F))
                MV.unsafeWrite hleLastWav 0 0
                MV.unsafeWrite hleLastWav 3 0
                writeScalarDbl busScalars 6 0
                swReg <- MV.read ioRegs 0x60
                fLo <- MV.read ioRegs 0x64
                let swNeg = testBit swReg 3
                    swShift = fromIntegral (swReg .&. 0x7) :: Int
                    curFreq = (fromIntegral fLo .|. ((fromIntegral (val .&. 0x7)) `shiftL` 8)) :: Int
                when (swShift > 0 && not swNeg && curFreq + (curFreq `shiftR` swShift) > 2047) $
                    MV.unsafeWrite hleLastWav 4 0
        0x69 -> do
            MV.write ioRegs 0x69 val
            when ((val .&. 0xF8) == 0) $ do
                writeIORef' psgEnv2 0
                MV.unsafeWrite hleLastWav 5 0
        0x6D -> do
            MV.write ioRegs 0x6D val
            when (testBit val 7) $ do
                lo <- MV.read ioRegs 0x68
                hi <- MV.read ioRegs 0x69
                if (hi .&. 0xF8) == 0
                    then do
                        writeIORef' psgEnv2 0
                        MV.unsafeWrite hleLastWav 5 0
                    else do
                        writeIORef' psgEnv2 (fromIntegral ((hi `shiftR` 4) .&. 0xF))
                        MV.unsafeWrite hleLastWav 5 1
                writeIORef' psgLen2 (64 - fromIntegral (lo .&. 0x3F))
                MV.unsafeWrite hleLastWav 1 0
                writeScalarDbl busScalars 7 0
        0x70 -> do
            MV.write ioRegs 0x70 val
            when (not (testBit val 7)) $ writeIORef' psgLen3 0
        0x75 -> do
            MV.write ioRegs 0x75 val
            when (testBit val 7) $ do
                lo <- MV.read ioRegs 0x72
                writeIORef' psgLen3 (256 - fromIntegral lo)
                writeScalarDbl busScalars 8 0
        0x79 -> do
            MV.write ioRegs 0x79 val
            when ((val .&. 0xF8) == 0) $ do
                writeIORef' psgEnv4 0
                MV.unsafeWrite hleLastWav 6 0
        0x7D -> do
            MV.write ioRegs 0x7D val
            when (testBit val 7) $ do
                lo <- MV.read ioRegs 0x78
                hi <- MV.read ioRegs 0x79
                if (hi .&. 0xF8) == 0
                    then do
                        writeIORef' psgEnv4 0
                        MV.unsafeWrite hleLastWav 6 0
                    else do
                        writeIORef' psgEnv4 (fromIntegral ((hi `shiftR` 4) .&. 0xF))
                        MV.unsafeWrite hleLastWav 6 1
                writeIORef' psgLen4 (64 - fromIntegral (lo .&. 0x3F))
                MV.unsafeWrite hleLastWav 2 0
                writeScalarDbl busScalars 9 0
                writeScalarW64 busScalars 10 0x7FFF
        off | off >= 0x90 && off <= 0x9F -> do
            s3L <- MV.read ioRegs 0x70
            let playBank  = if testBit s3L 6 then 1 else 0
                writeBank = 1 - playBank
                idx       = writeBank * 16 + fromIntegral (off - 0x90)
            MV.write waveRam idx val
        0x83 -> do
            MV.write ioRegs 0x83 (val .&. complement 0x88)
            when (testBit val 3) $ do
                writeSlotInt bus slotFifoAHead 0
                writeSlotInt bus slotFifoATail 0
                writeSlotInt bus slotFifoACount 0
            when (testBit val 7) $ do
                writeSlotInt bus slotFifoBHead 0
                writeSlotInt bus slotFifoBTail 0
                writeSlotInt bus slotFifoBCount 0
        0x84 ->
            if not (testBit val 7)
                then do
                    forM_ [0x60 .. 0x81] $ \r -> MV.write ioRegs r 0
                    MV.write ioRegs 0x84 0
                    writeIORef' psgEnv1 0
                    writeIORef' psgEnv2 0
                    writeIORef' psgEnv4 0
                    MV.unsafeWrite hleLastWav 4 0
                    MV.unsafeWrite hleLastWav 5 0
                    MV.unsafeWrite hleLastWav 6 0
                    writeIORef' psgLen1 0
                    writeIORef' psgLen2 0
                    writeIORef' psgLen3 0
                    writeIORef' psgLen4 0
                    writeSlotInt bus slotFifoAHead 0
                    writeSlotInt bus slotFifoATail 0
                    writeSlotInt bus slotFifoACount 0
                    writeSlotInt bus slotLatchA 0
                    writeSlotInt bus slotFifoBHead 0
                    writeSlotInt bus slotFifoBTail 0
                    writeSlotInt bus slotFifoBCount 0
                    writeSlotInt bus slotLatchB 0
                else do
                    cur <- MV.read ioRegs 0x84
                    MV.write ioRegs 0x84 ((cur .&. 0x0F) .|. 0x80)
        off | off >= 0xA0 && off <= 0xA3 -> do
            cnt <- readSlotInt bus slotFifoACount
            when (cnt < 32) $ do
                tl <- readSlotInt bus slotFifoATail
                MV.unsafeWrite fifoABuf tl (fromIntegral val)
                writeSlotInt bus slotFifoATail ((tl + 1) .&. 31)
                writeSlotInt bus slotFifoACount (cnt + 1)
        off | off >= 0xA4 && off <= 0xA7 -> do
            cnt <- readSlotInt bus slotFifoBCount
            when (cnt < 32) $ do
                tl <- readSlotInt bus slotFifoBTail
                MV.unsafeWrite fifoBBuf tl (fromIntegral val)
                writeSlotInt bus slotFifoBTail ((tl + 1) .&. 31)
                writeSlotInt bus slotFifoBCount (cnt + 1)
        0xBB -> do
            old <- MV.read ioRegs 0xBB
            MV.write ioRegs 0xBB val
            when (not (testBit old 7) && testBit val 7) $ DMA.runDmaIfTriggered (dmaOps bus) bus 0
        off | off >= 0xBC && off <= 0xBF -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0xBF) $
                read32 bus 0x040000BC >>= writeSlotW32 bus slotDma1Src
        0xC7 -> do
            old <- MV.read ioRegs 0xC7
            MV.write ioRegs 0xC7 val
            let rising = not (testBit old 7) && testBit val 7
                isFifo = testBit val 7 && ((val `shiftR` 4) .&. 3) == 3
            when isFifo $ do
                when rising $ read32 bus 0x040000BC >>= writeSlotW32 bus slotDma1Src
                DMA.serviceFifoDrq (dmaOps bus) bus 1
            when rising $ DMA.runDmaIfTriggered (dmaOps bus) bus 1
        off | off >= 0xC8 && off <= 0xCB -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0xCB) $
                read32 bus 0x040000C8 >>= writeSlotW32 bus slotDma2Src
        0xD3 -> do
            old <- MV.read ioRegs 0xD3
            MV.write ioRegs 0xD3 val
            let rising = not (testBit old 7) && testBit val 7
                isFifo = testBit val 7 && ((val `shiftR` 4) .&. 3) == 3
            when isFifo $ do
                when rising $ read32 bus 0x040000C8 >>= writeSlotW32 bus slotDma2Src
                DMA.serviceFifoDrq (dmaOps bus) bus 2
            when rising $ DMA.runDmaIfTriggered (dmaOps bus) bus 2
        0xDF -> do
            old <- MV.read ioRegs 0xDF
            MV.write ioRegs 0xDF val
            when (not (testBit old 7) && testBit val 7) $ DMA.runDmaIfTriggered (dmaOps bus) bus 3

        off | off >= 0x100 && off <= 0x10F -> do
            let t   = fromIntegral ((off - 0x100) `div` 4)
                reg = (off - 0x100) `mod` 4
            case reg of
                0 -> do
                    old <- MV.unsafeRead timersReload t
                    MV.unsafeWrite timersReload t ((old .&. 0xFF00) .|. fromIntegral val)
                1 -> do
                    old <- MV.unsafeRead timersReload t
                    let newReload = (old .&. 0x00FF) .|. (fromIntegral val `shiftL` 8)
                    MV.unsafeWrite timersReload t newReload
                2 -> do
                    oldCtrl <- MV.read ioRegs (fromIntegral off)
                    MV.write ioRegs (fromIntegral off) val
                    curMask <- readScalarInt busScalars 46
                    let !nextMask = if testBit val 7 then setBit curMask t else clearBit curMask t
                    writeScalarInt busScalars 46 nextMask
                    if not (testBit oldCtrl 7) && testBit val 7
                        then do
                            reload <- MV.unsafeRead timersReload t
                            let baseOff = 0x100 + t * 4
                            MV.write ioRegs baseOff       (fromIntegral reload)
                            MV.write ioRegs (baseOff + 1) (fromIntegral (reload `shiftR` 8))
                            MV.unsafeWrite timersSub t 0
                        else pure ()
                _ -> MV.write ioRegs (fromIntegral off) val

        0x129 -> do
            if testBit val 7
                then do
                    MV.write ioRegs 0x129 (clearBit val 7)
                    MV.write ioRegs 0x120 0xFF
                    MV.write ioRegs 0x121 0xFF
                    MV.write ioRegs 0x122 0xFF
                    MV.write ioRegs 0x123 0xFF
                    when (testBit val 6) $ raiseIrqFlag bus 7
                else MV.write ioRegs 0x129 val

        0x130 -> pure ()
        0x131 -> pure ()
        off | off == 0x132 || off == 0x133 -> do
            MV.write ioRegs (fromIntegral off) val
            keyIn  <- rdByteArr16 ioRegs 0x130
            keyCnt <- rdByteArr16 ioRegs 0x132
            let irqEn   = testBit keyCnt 14
                andMode = testBit keyCnt 15
                selMask = keyCnt .&. 0x03FF
                pressed = complement keyIn .&. 0x03FF
                matched = if andMode
                            then selMask /= 0 && (pressed .&. selMask) == selMask
                            else (pressed .&. selMask) /= 0
            when (irqEn && matched) $
                raiseIrqFlag bus 12

        0x200 -> do
            MV.write ioRegs 0x200 val
            ifL <- MV.read ioRegs 0x202
            when ((val .&. ifL) /= 0) $ writeIORef halted False >> writeScalarInt busScalars 27 0
        0x201 -> do
            MV.write ioRegs 0x201 val
            ifH <- MV.read ioRegs 0x203
            when ((val .&. ifH) /= 0) $ writeIORef halted False >> writeScalarInt busScalars 27 0
        0x202 -> do
            cur <- MV.read ioRegs 0x202
            MV.write ioRegs 0x202 (cur .&. complement val)
        0x203 -> do
            cur <- MV.read ioRegs 0x203
            MV.write ioRegs 0x203 (cur .&. complement val)
        0x204 -> do
            MV.write ioRegs 0x204 val
            updateWaitStates bus
        0x205 -> do
            MV.write ioRegs 0x205 val
            updateWaitStates bus

        0x301 -> do
            MV.write ioRegs 0x301 val
            ie16 <- rdByteArr16 ioRegs 0x200
            if16 <- rdByteArr16 ioRegs 0x202
            when ((ie16 .&. if16) == 0) $
                writeIORef halted True >> writeScalarInt busScalars 27 1

        0x04 -> do
            cur <- MV.read ioRegs 0x04
            MV.write ioRegs 0x04 ((cur .&. 0x07) .|. (val .&. 0x78))

        0x06 -> pure ()

        off | off < 0x58 && off /= 0x04 && off /= 0x06 -> do
            flushPpuMidScanline bus
            MV.write ioRegs (fromIntegral off) val
            when (off >= 0x28 && off <= 0x2B) $ do
                raw <- read32 bus 0x04000028
                writeSlotI32 bus slotBg2RefX ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)
            when (off >= 0x2C && off <= 0x2F) $ do
                raw <- read32 bus 0x0400002C
                writeSlotI32 bus slotBg2RefY ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)
            when (off >= 0x38 && off <= 0x3B) $ do
                raw <- read32 bus 0x04000038
                writeSlotI32 bus slotBg3RefX ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)
            when (off >= 0x3C && off <= 0x3F) $ do
                raw <- read32 bus 0x0400003C
                writeSlotI32 bus slotBg3RefY ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)

        off | off >= 0x28 && off <= 0x2B -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0x2B) $ do
                raw <- read32 bus 0x04000028
                writeSlotI32 bus slotBg2RefX ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)

        off | off >= 0x2C && off <= 0x2F -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0x2F) $ do
                raw <- read32 bus 0x0400002C
                writeSlotI32 bus slotBg2RefY ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)

        off | off >= 0x38 && off <= 0x3B -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0x3B) $ do
                raw <- read32 bus 0x04000038
                writeSlotI32 bus slotBg3RefX ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)

        off | off >= 0x3C && off <= 0x3F -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0x3F) $ do
                raw <- read32 bus 0x0400003C
                writeSlotI32 bus slotBg3RefY ((fromIntegral (raw `shiftL` 4) :: Int32) `shiftR` 4)

        off | off < 0x400 -> MV.write ioRegs (fromIntegral off) val

        _ -> pure ()
    0x05 -> do
        flushPpuMidScanline bus
        bumpBgGen busScalars
        let off = fromIntegral (addr .&. 0x3FE)
        MV.unsafeWrite palette off val
        MV.unsafeWrite palette (off + 1) val
    0x06 -> do
        u <- isUnmappedBitmapVramMirror ioRegs addr
        unless u $ do
            dcLo <- MV.unsafeRead ioRegs 0x00
            let bgMode   = dcLo .&. 0x7
                objStart = if bgMode >= 3 then 0x14000 else 0x10000
                off      = vramOffset (addr .&. complement 1)
            when (off < objStart) $ do
                flushPpuMidScanline bus
                bumpBgGen busScalars
                MV.unsafeWrite vram off val
                MV.unsafeWrite vram (off + 1) val
    0x07 -> pure ()
    r | r == 0x0E || r == 0x0F ->
        case cartSaveType of
            SaveSRAM -> MV.write flash (fromIntegral (addr .&. 0x7FFF)) val >> writeScalarInt busScalars 12 120
            _ -> do
                let off = addr .&. 0xFFFF
                st <- readIORef flashState
                case (st, off, val) of
                    (0, 0x5555, 0xAA) -> writeIORef flashState 1
                    (1, 0x2AAA, 0x55) -> writeIORef flashState 2
                    (2, 0x5555, 0x90) -> writeIORef flashIdMode True  >> writeIORef flashState 0
                    (2, 0x5555, 0xF0) -> writeIORef flashIdMode False >> writeIORef flashState 0
                    (2, 0x5555, 0xB0) -> writeIORef flashState 3
                    (2, 0x5555, 0x80) -> writeIORef flashState 4
                    (2, 0x5555, 0xA0) -> writeIORef flashState 5
                    (3, 0x0000, b)    -> writeIORef flashBank (fromIntegral (b .&. 1)) >> writeIORef flashState 0
                    (4, 0x5555, 0xAA) -> writeIORef flashState 6
                    (6, 0x2AAA, 0x55) -> writeIORef flashState 7
                    (7, 0x5555, 0x10) -> MV.set flash 0xFF >> writeScalarInt busScalars 12 120 >> writeIORef flashState 0
                    (7, _,      0x30) -> do
                        bank <- readIORef flashBank
                        let sector = fromIntegral (off .&. 0xF000)
                        MV.set (MV.slice (bank * 0x10000 + sector) 0x1000 flash) 0xFF
                        writeScalarInt busScalars 12 120
                        writeIORef flashState 0
                    (5, _,      b)    -> do
                        bank <- readIORef flashBank
                        MV.write flash (bank * 0x10000 + fromIntegral off) b >> writeScalarInt busScalars 12 120
                        writeIORef flashState 0
                    (_, _,      0xF0) -> writeIORef flashIdMode False >> writeIORef flashState 0
                    _                 -> writeIORef flashState 0
    _ -> pure ()

write16 :: Bus -> Word32 -> Word16 -> IO ()
write16 bus@Bus{..} addr val =
    let aligned = addr .&. complement 1
    in case addr `shiftR` 24 of
        r | r == 0x0E || r == 0x0F ->
            let shiftAmt = fromIntegral (addr .&. 1) * 8
            in write8 bus addr (fromIntegral ((val `shiftR` shiftAmt) .&. 0xFF))
        0x02 -> wrByteArr16 ewram (fromIntegral (aligned .&. 0x3FFFF)) val
        0x03 -> wrByteArr16 iwram (fromIntegral (aligned .&. 0x7FFF)) val >> modifyIwramGen busScalars
        0x05 -> flushPpuMidScanline bus >> bumpBgGen busScalars >> wrByteArr16 palette (fromIntegral (aligned .&. 0x3FE)) val
        0x06 -> do { u <- isUnmappedBitmapVramMirror ioRegs aligned; unless u $ flushPpuMidScanline bus >> bumpBgGen busScalars >> wrByteArr16 vram (vramOffset aligned) val }
        0x07 -> flushPpuMidScanline bus >> wrByteArr16 oam (fromIntegral (aligned .&. 0x3FE)) val
        r | r >= 0x08 && r <= 0x0D
            && (aligned == 0x080000C4 || aligned == 0x080000C6 || aligned == 0x080000C8) ->
                writeGpio16 bus aligned val
        r | r >= 0x08 && r <= 0x0D
            && cartSaveType == SaveEEPROM
            && r == 0x0D && (sizeofByteArray rom <= 0x01000000 || (aligned .&. 0x01FFFF00) == 0x01FFFF00) ->
                writeEepromBit bus (fromIntegral (val .&. 1))
        _ -> do
            write8 bus aligned       (fromIntegral val)
            write8 bus (aligned + 1) (fromIntegral (val `shiftR` 8))

write32 :: Bus -> Word32 -> Word32 -> IO ()
write32 bus@Bus{..} addr val =
    let aligned = addr .&. complement 3
        pushWord buf tailSlot cntSlot = do
            cnt <- readSlotInt bus cntSlot
            when (cnt + 4 <= 32) $ do
                tl <- readSlotInt bus tailSlot
                MV.unsafeWrite buf tl               (fromIntegral (val .&. 0xFF))
                MV.unsafeWrite buf ((tl + 1) .&. 31) (fromIntegral ((val `shiftR` 8) .&. 0xFF))
                MV.unsafeWrite buf ((tl + 2) .&. 31) (fromIntegral ((val `shiftR` 16) .&. 0xFF))
                MV.unsafeWrite buf ((tl + 3) .&. 31) (fromIntegral ((val `shiftR` 24) .&. 0xFF))
                writeSlotInt bus tailSlot ((tl + 4) .&. 31)
                writeSlotInt bus cntSlot (cnt + 4)

    in case addr `shiftR` 24 of
        r | r == 0x0E || r == 0x0F ->
            let shiftAmt = fromIntegral (addr .&. 3) * 8
            in write8 bus addr (fromIntegral ((val `shiftR` shiftAmt) .&. 0xFF))
        0x02 -> wrByteArr32 ewram (fromIntegral (aligned .&. 0x3FFFF)) val
        0x03 -> wrByteArr32 iwram (fromIntegral (aligned .&. 0x7FFF)) val >> modifyIwramGen busScalars
        0x05 -> flushPpuMidScanline bus >> bumpBgGen busScalars >> wrByteArr32 palette (fromIntegral (aligned .&. 0x3FC)) val
        0x06 -> do { u <- isUnmappedBitmapVramMirror ioRegs aligned; unless u $ flushPpuMidScanline bus >> bumpBgGen busScalars >> wrByteArr32 vram (vramOffset aligned) val }
        0x07 -> flushPpuMidScanline bus >> wrByteArr32 oam (fromIntegral (aligned .&. 0x3FC)) val
        _ -> case aligned of
            0x040000A0 -> pushWord fifoABuf slotFifoATail slotFifoACount
            0x040000A4 -> pushWord fifoBBuf slotFifoBTail slotFifoBCount
            _ -> do
                write16 bus aligned       (fromIntegral val)
                write16 bus (aligned + 2) (fromIntegral (val `shiftR` 16))



write8Raw :: Bus -> Word32 -> Word8 -> IO ()
write8Raw Bus{..} addr val = case addr `shiftR` 24 of
    0x04 | (addr .&. 0xFFFFFF) < 0x400 -> MV.write ioRegs (fromIntegral (addr .&. 0x3FF)) val
    _ -> pure ()


stepTimers :: Bus -> Word32 -> IO Bool
stepTimers bus@Bus{..} totalCycles = sliceLoop totalCycles False
  where
    nextTimerOverflow :: IO Word32
    nextTimerOverflow = do
        tMask <- readScalarInt busScalars 46
        if tMask == 0
            then pure maxBound
            else do
                !d0 <- if testBit tMask 0 then cyclesToOverflow 0 else pure maxBound
                !d1 <- if testBit tMask 1 then cyclesToOverflow 1 else pure maxBound
                !d2 <- if testBit tMask 2 then cyclesToOverflow 2 else pure maxBound
                !d3 <- if testBit tMask 3 then cyclesToOverflow 3 else pure maxBound
                pure (min (min d0 d1) (min d2 d3))

    cyclesToOverflow :: Int -> IO Word32
    cyclesToOverflow t = do
        let off = 0x100 + t * 4
        ctrl <- rdByteArr16 ioRegs (off + 2)

        if not (testBit ctrl 7) || testBit ctrl 2
            then pure maxBound
            else do
                cur <- fromIntegral <$> rdByteArr16 ioRegs off :: IO Word64
                sub <- fromIntegral <$> MV.unsafeRead timersSub t :: IO Word64

                let period = case ctrl .&. 0x3 of
                        0 -> 1
                        1 -> 64
                        2 -> 256
                        _ -> 1024

                    ticksNeeded = 0x10000 - cur
                    cyclesNeeded = ticksNeeded * period - sub

                pure (fromIntegral (max 1 cyclesNeeded))

    sliceLoop 0 anyIrq = pure anyIrq
    sliceLoop remCycles anyIrq = do
        sub <- fromIntegral <$> readScalarW64 busScalars 23 :: IO Word32
        rateNum <- fromIntegral <$> readScalarW64 busScalars 22 :: IO Word32
        timerDistance <- nextTimerOverflow

        let untilSample = max 1 ((131072 - sub + rateNum - 1) `div` max 1 rateNum)
            !step = min (min remCycles 308) (min untilSample timerDistance)

        irq <- stepTimersSlice bus step
        stepAudioMixer bus step

        sliceLoop (remCycles - step) (anyIrq || irq)


stepTimersSlice :: Bus -> Word32 -> IO Bool
stepTimersSlice bus@Bus{..} cycles = go 0 0 False
  where
    go 4 _ anyIrq = pure anyIrq
    go t prevOverflows anyIrq = do
        let off  = 0x100 + t * 4
            base = 0x04000100 + fromIntegral (t * 4)
        ctrl <- rdByteArr16 ioRegs (off + 2)

        if not (testBit ctrl 7)
            then go (t + 1) 0 anyIrq
            else do
                let cascade = testBit ctrl 2 && t > 0

                ticks <- if cascade
                    then pure prevOverflows
                    else do
                        let period = case ctrl .&. 0x3 of
                                0 -> 1
                                1 -> 64
                                2 -> 256
                                _ -> 1024
                        sub <- MV.unsafeRead timersSub t
                        let total = sub + cycles
                        MV.unsafeWrite timersSub t (total `mod` period)
                        pure (total `div` period)

                if ticks == 0
                    then go (t + 1) 0 anyIrq
                    else do
                        cur    <- fromIntegral <$> rdByteArr16 ioRegs off :: IO Word32
                        reload <- fromIntegral <$> MV.unsafeRead timersReload t :: IO Word32

                        let nextVal = cur + ticks
                            overflowCount =
                                if nextVal >= 0x10000
                                    then 1 + (nextVal - 0x10000) `div`
                                        max 1 (0x10000 - reload)
                                    else 0

                        if overflowCount == 0
                            then do
                                let v = fromIntegral nextVal :: Word16
                                write8Raw bus base
                                    (fromIntegral v)
                                write8Raw bus (base + 1)
                                    (fromIntegral (v `shiftR` 8))
                                go (t + 1) 0 anyIrq
                            else do
                                let spanLen = max 1 (0x10000 - reload)
                                    wrapped = fromIntegral
                                        (reload + ((nextVal - 0x10000) `mod` spanLen))
                                        :: Word16

                                write8Raw bus base
                                    (fromIntegral wrapped)
                                write8Raw bus (base + 1)
                                    (fromIntegral (wrapped `shiftR` 8))

                                let fireAudio 0 = pure ()
                                    fireAudio n = do
                                        when (t == 0 || t == 1) $
                                            onTimerAudioOverflow (DMA.runFifoDma (dmaOps bus) bus) bus t
                                        fireAudio (n - 1)

                                fireAudio overflowCount

                                irqFired <-
                                    if testBit ctrl 6
                                        then raiseIrqFlag bus (3 + t) >> pure True
                                        else pure False

                                go (t + 1) overflowCount
                                    (anyIrq || irqFired)












dmaOps :: Bus -> DmaMemOps
dmaOps bus = DmaMemOps
    { dmaRead16   = read16 bus
    , dmaRead32   = read32 bus
    , dmaWrite16  = write16 bus
    , dmaWrite32  = write32 bus
    , dmaWrite8Io = write8Raw bus
    , dmaRaiseIrq = raiseIrqFlag bus
    }


memoryAccessCycles :: Bus -> Word32 -> Bool -> IO Int
memoryAccessCycles bus addr isSeq = case addr `shiftR` 24 of
    0x02 -> pure 3
    r | r >= 0x08 && r <= 0x0D -> do
        waitcnt <- read16 bus 0x04000204
        let nLookup :: Int -> Int; nLookup x = case x .&. 3 of { 0 -> 4; 1 -> 3; 2 -> 2; _ -> 8 }
            ws = case r of
                0x08 -> (waitcnt `shiftR` 2) .&. 0x7
                0x09 -> (waitcnt `shiftR` 2) .&. 0x7
                0x0A -> (waitcnt `shiftR` 5) .&. 0x7
                0x0B -> (waitcnt `shiftR` 5) .&. 0x7
                _    -> (waitcnt `shiftR` 8) .&. 0x7
            nCycles = nLookup (fromIntegral ws)
            sCycles = if testBit ws 2
                then 1
                else case r of
                    0x08 -> 2
                    0x09 -> 2
                    0x0A -> 4
                    0x0B -> 4
                    _    -> 8
        pure (1 + if isSeq then sCycles else nCycles)
    r | r == 0x0E || r == 0x0F -> do
        waitcnt <- read16 bus 0x04000204
        let nLookup :: Int -> Int; nLookup x = case x .&. 3 of { 0 -> 4; 1 -> 3; 2 -> 2; _ -> 8 }
        pure (1 + (nLookup (fromIntegral waitcnt)))
    _ -> pure 1


updateWaitStates :: Bus -> IO ()
updateWaitStates Bus{..} = do
    lo <- fromIntegral <$> MV.unsafeRead ioRegs 0x204 :: IO Word16
    hi <- fromIntegral <$> MV.unsafeRead ioRegs 0x205 :: IO Word16
    let wc   = lo .|. (hi `shiftL` 8)
        nLookup :: Int -> Int; nLookup x = case x .&. 3 of { 0 -> 4; 1 -> 3; 2 -> 2; _ -> 8 }
        sramN = nLookup (fromIntegral wc)
        ws0N  = nLookup (fromIntegral (wc `shiftR` 2))
        ws0S  = if testBit wc 4 then 1 else 2
        ws1N  = nLookup (fromIntegral (wc `shiftR` 5))
        ws1S  = if testBit wc 7 then 1 else 4
        ws2N  = nLookup (fromIntegral (wc `shiftR` 8))
        ws2S  = if testBit wc 10 then 1 else 8
        pfEn  = if testBit wc 14 then 1 else 0
    MV.unsafeWrite waitStates 0 ws0N
    MV.unsafeWrite waitStates 1 ws0N
    MV.unsafeWrite waitStates 2 ws1N
    MV.unsafeWrite waitStates 3 ws1N
    MV.unsafeWrite waitStates 4 ws2N
    MV.unsafeWrite waitStates 5 ws2N
    MV.unsafeWrite waitStates 6 sramN
    MV.unsafeWrite waitStates 7 sramN
    MV.unsafeWrite waitStates 8 ws0S
    MV.unsafeWrite waitStates 9 ws0S
    MV.unsafeWrite waitStates 10 ws1S
    MV.unsafeWrite waitStates 11 ws1S
    MV.unsafeWrite waitStates 12 ws2S
    MV.unsafeWrite waitStates 13 ws2S
    MV.unsafeWrite waitStates 14 sramN
    MV.unsafeWrite waitStates 15 sramN
    MV.unsafeWrite waitStates 16 pfEn
    writeSlotInt Bus{..} slotPrefetchEn pfEn


flushPpuMidScanline :: Bus -> IO ()
flushPpuMidScanline Bus{..} = do
    rDot <- readScalarInt busScalars 36
    when (rDot < 240) $ do
        cy <- readScalarInt busScalars 13
        let curDot = min 240 (cy `div` 4)
        when (curDot > rDot) $ do
            hook <- readIORef ppuFlushHook
            hook curDot

runVBlankDma :: Bus -> IO ()
runVBlankDma bus = DMA.runVBlankDma (dmaOps bus) bus

runHBlankDma :: Bus -> IO ()
runHBlankDma bus = DMA.runHBlankDma (dmaOps bus) bus
