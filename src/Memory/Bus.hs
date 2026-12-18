{-# LANGUAGE BangPatterns, RecordWildCards, StrictData, UnboxedTuples, MagicHash #-}

module Memory.Bus
    ( Bus(..)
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
    , ScalarSlot(..)
    , slotPrefetchAfterFetch, slotSeqWait, slotOpenBus, slotCurPc, slotPrefetchEn
    , slotBg2RefX, slotBg2RefY, slotBg3RefX, slotBg3RefY
    , slotFifoAHead, slotFifoATail, slotFifoACount
    , slotFifoBHead, slotFifoBTail, slotFifoBCount
    , slotLatchA, slotLatchB, slotDma1Src, slotDma2Src, slotAudioBufLen
    , readSlotInt, writeSlotInt, readSlotI32, writeSlotI32, readSlotW32, writeSlotW32
    , readScalarInt, writeScalarInt, readScalarW64, writeScalarW64
    , rdRom16, rdRom32, rdByteArr16, rdByteArr32, wrByteArr16, wrByteArr32
    ) where

import Cartridge (Cartridge(..), SaveType(..), SensorType(..))
import Control.Exception (SomeException, catch)
import Data.Bits ((.&.), (.|.), clearBit, complement, setBit, shiftL, shiftR, testBit, Bits (xor))
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import GHC.Exts
import GHC.Word (Word8(..), Word16(..), Word32(..))
import GHC.IO (IO(..))
import Data.Vector.Primitive.Mutable qualified as PMV
import Data.Array.Byte (MutableByteArray(..))
import Data.Vector.Unboxed.Base (MVector(MV_Word8))
import Data.Int (Int8, Int32, Int64)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.ByteString qualified as BS
import Data.Time.Calendar (toGregorian)
import Data.Time.Calendar.WeekDate (toWeekDate)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getCurrentTimeZone, localDay, localTimeOfDay, todHour, todMin, todSec, utcToLocalTime)
import Data.Foldable (forM_)
import Data.Array.Byte (ByteArray(..))
import Data.Primitive.ByteArray (sizeofByteArray)
import Data.Vector.Unboxed.Mutable (IOVector)
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Vector.Unboxed.Mutable qualified as MV
import Control.Monad (unless, when)


data Bus = Bus
    { ewram         :: {-# UNPACK #-} !(IOVector Word8)
    , iwram         :: {-# UNPACK #-} !(IOVector Word8)
    , ioRegs        :: {-# UNPACK #-} !(IOVector Word8)
    , waveRam       :: {-# UNPACK #-} !(IOVector Word8)
    , palette       :: {-# UNPACK #-} !(IOVector Word8)
    , vram          :: {-# UNPACK #-} !(IOVector Word8)
    , oam           :: {-# UNPACK #-} !(IOVector Word8)
    , rom           :: {-# UNPACK #-} !ByteArray
    , cartSaveType  :: SaveType
    , timersReload  :: {-# UNPACK #-} !(IOVector Word16)
    , timersSub     :: {-# UNPACK #-} !(IOVector Word32)
    , flash         :: {-# UNPACK #-} !(IOVector Word8)
    , saveDirty     :: IORef Int
    , flashBank     :: IORef Int
    , flashState    :: IORef Word8
    , flashIdMode   :: IORef Bool
    , eepromBuffer  :: IORef [Word8]
    , eepromOut     :: IORef Word64
    , eepromBits    :: IORef Int
    , eepromAddrBits :: IORef Int
    , halted        :: IORef Bool
    , fifoABuf      :: {-# UNPACK #-} !(IOVector Int8)
    , fifoBBuf      :: {-# UNPACK #-} !(IOVector Int8)
    , dsHistA       :: {-# UNPACK #-} !(IOVector Double)
    , dsHistB       :: {-# UNPACK #-} !(IOVector Double)
    , xfeedBufL     :: {-# UNPACK #-} !(IOVector Double)
    , xfeedBufR     :: {-# UNPACK #-} !(IOVector Double)
    , xfeedIdx      :: IORef Int
    , hleLastWav    :: {-# UNPACK #-} !(IOVector Word32)
    , hleLastPtr    :: {-# UNPACK #-} !(IOVector Word32)
    , hleMixL       :: {-# UNPACK #-} !(IOVector Int32)
    , hleMixR       :: {-# UNPACK #-} !(IOVector Int32)
    , audioBuf      :: {-# UNPACK #-} !(SMV.IOVector Float)
    , audioCycleSub :: IORef Word32
    , audioRateNum  :: IORef Word32
    , psgLfsr       :: IORef Word16
    , psgEnv1       :: IORef Int32
    , psgEnv2       :: IORef Int32
    , psgEnv4       :: IORef Int32
    , psgLen1       :: IORef Int32
    , psgLen2       :: IORef Int32
    , psgLen3       :: IORef Int32
    , psgLen4       :: IORef Int32
    , psgEnvSub     :: IORef Word32
    , psgLenSub     :: IORef Word32
    , psgSweepSub   :: IORef Word32
    , gpioData      :: IORef Word8
    , gpioDir       :: IORef Word8
    , gpioCtrl      :: IORef Word8
    , rtcState      :: IORef Int
    , rtcBits       :: IORef Int
    , rtcShift      :: IORef Word8
    , rtcCmd        :: IORef Word8
    , rtcData       :: IORef [Word8]
    , lastOpcode      :: IORef Word32
    , lastBiosWord    :: IORef Word32
    , waitStates      :: MV.IOVector Int
    , dmaStallCycles  :: IORef Int
    , ppuFlushHook    :: IORef (Int -> IO ())
    , scanlineCycle   :: IORef Int
    , renderedDot     :: IORef Int
    , dmaActiveCh     :: IORef Int
    , dmaPendingMask  :: IORef Word8
    , cartSensorType  :: SensorType
    , solarLevel      :: IORef Int
    , solarCounter    :: IORef Int
    , gyroSample      :: IORef Word16
    , gyroShift       :: IORef Word16
    , tiltX           :: IORef Word16
    , tiltY           :: IORef Word16
    , busScalars      :: MV.IOVector Word64
    }

newtype ScalarSlot = ScalarSlot Int

slotPrefetchAfterFetch, slotSeqWait, slotOpenBus, slotCurPc, slotPrefetchEn :: ScalarSlot
slotPrefetchAfterFetch = ScalarSlot 18
slotSeqWait            = ScalarSlot 19
slotOpenBus            = ScalarSlot 20
slotCurPc              = ScalarSlot 21
slotPrefetchEn         = ScalarSlot 29

slotBg2RefX, slotBg2RefY, slotBg3RefX, slotBg3RefY :: ScalarSlot
slotBg2RefX = ScalarSlot 30
slotBg2RefY = ScalarSlot 31
slotBg3RefX = ScalarSlot 32
slotBg3RefY = ScalarSlot 33

slotFifoAHead, slotFifoATail, slotFifoACount :: ScalarSlot
slotFifoAHead  = ScalarSlot 34
slotFifoATail  = ScalarSlot 35
slotFifoACount = ScalarSlot 37

slotFifoBHead, slotFifoBTail, slotFifoBCount :: ScalarSlot
slotFifoBHead  = ScalarSlot 38
slotFifoBTail  = ScalarSlot 39
slotFifoBCount = ScalarSlot 40

slotLatchA, slotLatchB, slotDma1Src, slotDma2Src, slotAudioBufLen :: ScalarSlot
slotLatchA      = ScalarSlot 41
slotLatchB      = ScalarSlot 42
slotDma1Src     = ScalarSlot 43
slotDma2Src     = ScalarSlot 44
slotAudioBufLen = ScalarSlot 45

{-# INLINE readSlotInt #-}
readSlotInt :: Bus -> ScalarSlot -> IO Int
readSlotInt Bus{..} (ScalarSlot i) = fromIntegral <$> MV.unsafeRead busScalars i

{-# INLINE writeSlotInt #-}
writeSlotInt :: Bus -> ScalarSlot -> Int -> IO ()
writeSlotInt Bus{..} (ScalarSlot i) x = MV.unsafeWrite busScalars i (fromIntegral x)

{-# INLINE readSlotI32 #-}
readSlotI32 :: Bus -> ScalarSlot -> IO Int32
readSlotI32 Bus{..} (ScalarSlot i) = fromIntegral <$> MV.unsafeRead busScalars i

{-# INLINE writeSlotI32 #-}
writeSlotI32 :: Bus -> ScalarSlot -> Int32 -> IO ()
writeSlotI32 Bus{..} (ScalarSlot i) x = MV.unsafeWrite busScalars i (fromIntegral (fromIntegral x :: Word32))

{-# INLINE readSlotW32 #-}
readSlotW32 :: Bus -> ScalarSlot -> IO Word32
readSlotW32 Bus{..} (ScalarSlot i) = fromIntegral <$> MV.unsafeRead busScalars i

{-# INLINE writeSlotW32 #-}
writeSlotW32 :: Bus -> ScalarSlot -> Word32 -> IO ()
writeSlotW32 Bus{..} (ScalarSlot i) x = MV.unsafeWrite busScalars i (fromIntegral x)

{-# INLINE bumpBgGen #-}
bumpBgGen :: MV.IOVector Word64 -> IO ()
bumpBgGen v = do
    g <- MV.unsafeRead v 15
    MV.unsafeWrite v 15 (g + 1)

{-# INLINE modifyIwramGen #-}
modifyIwramGen :: MV.IOVector Word64 -> IO ()
modifyIwramGen v = do
    g <- MV.unsafeRead v 47
    MV.unsafeWrite v 47 (g + 1)

{-# INLINE readScalarW64 #-}
readScalarW64 :: MV.IOVector Word64 -> Int -> IO Word64
readScalarW64 = MV.unsafeRead

{-# INLINE writeScalarW64 #-}
writeScalarW64 :: MV.IOVector Word64 -> Int -> Word64 -> IO ()
writeScalarW64 = MV.unsafeWrite

{-# INLINE readScalarInt #-}
readScalarInt :: MV.IOVector Word64 -> Int -> IO Int
readScalarInt v i = fromIntegral <$> MV.unsafeRead v i

{-# INLINE writeScalarInt #-}
writeScalarInt :: MV.IOVector Word64 -> Int -> Int -> IO ()
writeScalarInt v i x = MV.unsafeWrite v i (fromIntegral x)

{-# INLINE readScalarDbl #-}
readScalarDbl :: MV.IOVector Word64 -> Int -> IO Double
readScalarDbl v i = castWord64ToDouble <$> MV.unsafeRead v i

{-# INLINE writeScalarDbl #-}
writeScalarDbl :: MV.IOVector Word64 -> Int -> Double -> IO ()
writeScalarDbl v i x = MV.unsafeWrite v i (castDoubleToWord64 x)

{-# INLINE rdByteArr16 #-}
rdByteArr16 :: MV.IOVector Word8 -> Int -> IO Word16
rdByteArr16 (MV_Word8 (PMV.MVector _ _ (MutableByteArray mba))) (I# off) = IO $ \s ->
    case readWord16Array# mba (off `uncheckedIShiftRA#` 1#) s of
        (# s', w #) -> (# s', W16# w #)

{-# INLINE rdByteArr32 #-}
rdByteArr32 :: MV.IOVector Word8 -> Int -> IO Word32
rdByteArr32 (MV_Word8 (PMV.MVector _ _ (MutableByteArray mba))) (I# off) = IO $ \s ->
    case readWord32Array# mba (off `uncheckedIShiftRA#` 2#) s of
        (# s', w #) -> (# s', W32# w #)

{-# INLINE wrByteArr16 #-}
wrByteArr16 :: MV.IOVector Word8 -> Int -> Word16 -> IO ()
wrByteArr16 (MV_Word8 (PMV.MVector _ _ (MutableByteArray mba))) (I# off) (W16# w) = IO $ \s ->
    case writeWord16Array# mba (off `uncheckedIShiftRA#` 1#) w s of
        s' -> (# s', () #)

{-# INLINE wrByteArr32 #-}
wrByteArr32 :: MV.IOVector Word8 -> Int -> Word32 -> IO ()
wrByteArr32 (MV_Word8 (PMV.MVector _ _ (MutableByteArray mba))) (I# off) (W32# w) = IO $ \s ->
    case writeWord32Array# mba (off `uncheckedIShiftRA#` 2#) w s of
        s' -> (# s', () #)

{-# INLINE rdRom8 #-}
rdRom8 :: ByteArray -> Int -> Word8
rdRom8 (ByteArray ba#) (I# off#) = W8# (indexWord8Array# ba# off#)

{-# INLINE rdRom16 #-}
rdRom16 :: ByteArray -> Int -> Word16
rdRom16 (ByteArray ba#) (I# off#) = W16# (indexWord16Array# ba# (off# `uncheckedIShiftRA#` 1#))

{-# INLINE rdRom32 #-}
rdRom32 :: ByteArray -> Int -> Word32
rdRom32 (ByteArray ba#) (I# off#) = W32# (indexWord32Array# ba# (off# `uncheckedIShiftRA#` 2#))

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
    MV.write ioRegs 0x21  0x01 -- BG2PA default 0x0100 (1.0)
    MV.write ioRegs 0x27  0x01 -- BG2PD default 0x0100 (1.0)
    MV.write ioRegs 0x31  0x01 -- BG3PA default 0x0100 (1.0)
    MV.write ioRegs 0x37  0x01 -- BG3PD default 0x0100 (1.0)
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

loadSaveFile :: Bus -> FilePath -> IO ()
loadSaveFile Bus{..} savPath = do
    result <- (Right <$> BS.readFile savPath) `catch` (\(_ :: SomeException) -> pure (Left ()))
    case result of
        Left () -> pure ()
        Right bytes -> do
            let len = min 0x20000 (BS.length bytes)
            forM_ (enumFromTo 0 (len - 1)) $ \i ->
                MV.write flash i (BS.index bytes i)
            putStrLn ("Loaded save file: " <> savPath)

writeSaveFile :: Bus -> FilePath -> IO ()
writeSaveFile Bus{..} savPath = do
    bytes <- BS.pack <$> mapM (MV.read flash) (enumFromTo 0 (0x20000 - 1))
    BS.writeFile savPath bytes
    putStrLn ("Saved progress to: " <> savPath)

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
                w <- if curPc < 0x4000 || (addr >= 0x100 && addr < 0x220)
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
                                e1 <- readIORef psgEnv1
                                e2 <- readIORef psgEnv2
                                l3 <- readIORef psgLen3
                                s3 <- MV.read ioRegs 0x70
                                e4 <- readIORef psgEnv4
                                let !b0 = if e1 > 0 then 0x01 else 0
                                    !b1 = if e2 > 0 then 0x02 else 0
                                    !b2 = if testBit s3 7 && l3 > 0 then 0x04 else 0
                                    !b3 = if e4 > 0 then 0x08 else 0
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
            when ((val .&. 0xF8) == 0) $ writeIORef' psgEnv1 0
        0x65 -> do
            MV.write ioRegs 0x65 val
            when (testBit val 7) $ do
                lo <- MV.read ioRegs 0x62
                hi <- MV.read ioRegs 0x63
                if (hi .&. 0xF8) == 0
                    then writeIORef' psgEnv1 0
                    else writeIORef' psgEnv1 (fromIntegral ((hi `shiftR` 4) .&. 0xF))
                writeIORef' psgLen1 (64 - fromIntegral (lo .&. 0x3F))
                MV.unsafeWrite hleLastWav 0 0
                MV.unsafeWrite hleLastWav 3 0
                writeScalarDbl busScalars 6 0
        0x69 -> do
            MV.write ioRegs 0x69 val
            when ((val .&. 0xF8) == 0) $ writeIORef' psgEnv2 0
        0x6D -> do
            MV.write ioRegs 0x6D val
            when (testBit val 7) $ do
                lo <- MV.read ioRegs 0x68
                hi <- MV.read ioRegs 0x69
                if (hi .&. 0xF8) == 0
                    then writeIORef' psgEnv2 0
                    else writeIORef' psgEnv2 (fromIntegral ((hi `shiftR` 4) .&. 0xF))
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
        0x79 -> do
            MV.write ioRegs 0x79 val
            when ((val .&. 0xF8) == 0) $ writeIORef' psgEnv4 0
        0x7D -> do
            MV.write ioRegs 0x7D val
            when (testBit val 7) $ do
                lo <- MV.read ioRegs 0x78
                hi <- MV.read ioRegs 0x79
                if (hi .&. 0xF8) == 0
                    then writeIORef' psgEnv4 0
                    else writeIORef' psgEnv4 (fromIntegral ((hi `shiftR` 4) .&. 0xF))
                writeIORef' psgLen4 (64 - fromIntegral (lo .&. 0x3F))
                MV.unsafeWrite hleLastWav 2 0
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
            when (not (testBit old 7) && testBit val 7) $ runDmaIfTriggered bus 0
        off | off >= 0xBC && off <= 0xBF -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0xBF) $
                read32 bus 0x040000BC >>= writeSlotW32 bus slotDma1Src
        0xC7 -> do
            old <- MV.read ioRegs 0xC7
            MV.write ioRegs 0xC7 val
            let rising = not (testBit old 7) && testBit val 7
                isFifo = testBit val 7 && ((val `shiftR` 4) .&. 3) == 3
            when (rising && isFifo) $ do
                read32 bus 0x040000BC >>= writeSlotW32 bus slotDma1Src
                serviceFifoDrq bus 1
            when rising $ runDmaIfTriggered bus 1
        off | off >= 0xC8 && off <= 0xCB -> do
            MV.write ioRegs (fromIntegral off) val
            when (off == 0xCB) $
                read32 bus 0x040000C8 >>= writeSlotW32 bus slotDma2Src
        0xD3 -> do
            old <- MV.read ioRegs 0xD3
            MV.write ioRegs 0xD3 val
            let rising = not (testBit old 7) && testBit val 7
                isFifo = testBit val 7 && ((val `shiftR` 4) .&. 3) == 3
            when (rising && isFifo) $ do
                read32 bus 0x040000C8 >>= writeSlotW32 bus slotDma2Src
                serviceFifoDrq bus 2
            when rising $ runDmaIfTriggered bus 2
        0xDF -> do
            old <- MV.read ioRegs 0xDF
            MV.write ioRegs 0xDF val
            when (not (testBit old 7) && testBit val 7) $ runDmaIfTriggered bus 3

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
            MV.write ioRegs 0x04 ((cur .&. 0x07) .|. (val .&. 0xF8))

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

flushPendingEeprom6Bit :: Bus -> IO ()
flushPendingEeprom6Bit Bus{..} = do
    addrBits <- readIORef eepromAddrBits
    when (addrBits == 0) $ do
        buf <- readIORef eepromBuffer
        let bitsToWord bs = foldl (\acc b -> (acc `shiftL` 1) .|. fromIntegral b) (0 :: Word64) bs
        case buf of
            (1 : 0 : rest) | length buf == 73 -> do
                let blockAddr = fromIntegral (bitsToWord (take 6 rest)) :: Int
                    val64     = bitsToWord (take 64 (drop 6 rest))
                    base      = blockAddr * 8
                forM_ [0..7] $ \i -> do
                    let byteVal = fromIntegral ((val64 `shiftR` ((7 - i) * 8)) .&. 0xFF) :: Word8
                    MV.write flash (base + i) byteVal
                writeIORef eepromAddrBits 6
                writeScalarInt busScalars 12 120
                writeIORef eepromBuffer []
            (1 : 1 : rest) | length buf == 9 -> do
                let blockAddr = fromIntegral (bitsToWord (take 6 rest)) :: Int
                    base      = blockAddr * 8
                val64 <- foldl (\acc i -> do
                            a <- acc
                            b <- MV.read flash (base + i)
                            pure ((a `shiftL` 8) .|. fromIntegral b)) (pure (0 :: Word64)) [0..7]
                writeIORef eepromAddrBits 6
                writeIORef eepromOut val64
                writeIORef eepromBits 68
                writeIORef eepromBuffer []
            _ -> pure ()

writeEepromBit :: Bus -> Word8 -> IO ()
writeEepromBit Bus{..} bitVal = do
    buf <- readIORef eepromBuffer
    addrBits <- readIORef eepromAddrBits
    let nextBuf = buf ++ [bitVal]
        len     = length nextBuf
        bitsToWord bs = foldl (\acc b -> (acc `shiftL` 1) .|. fromIntegral b) (0 :: Word64) bs
        doWrite6 rest = do
            let blockAddr = fromIntegral (bitsToWord (take 6 rest)) :: Int
                val64     = bitsToWord (take 64 (drop 6 rest))
                base      = blockAddr * 8
            forM_ [0..7] $ \i -> do
                let byteVal = fromIntegral ((val64 `shiftR` ((7 - i) * 8)) .&. 0xFF) :: Word8
                MV.write flash (base + i) byteVal
            writeScalarInt busScalars 12 120
        doRead6 rest = do
            let blockAddr = fromIntegral (bitsToWord (take 6 rest)) :: Int
                base      = blockAddr * 8
            val64 <- foldl (\acc i -> do
                        a <- acc
                        b <- MV.read flash (base + i)
                        pure ((a `shiftL` 8) .|. fromIntegral b)) (pure (0 :: Word64)) [0..7]
            writeIORef eepromOut val64
            writeIORef eepromBits 68
    case nextBuf of
        -- Known 6-bit address (512B EEPROM)
        (1 : 1 : rest) | len == 9 && addrBits == 6 -> do
            doRead6 rest
            writeIORef eepromBuffer []
        (1 : 0 : rest) | len == 73 && addrBits == 6 -> do
            doWrite6 rest
            writeIORef eepromBuffer []
        -- Back-to-back 6-bit write (73 bits ending in 0) followed immediately by a new command (bit 74 == 1)
        (1 : 0 : rest) | len == 74 && addrBits == 0 && bitVal == 1 && (rest !! 70) == 0 -> do
            doWrite6 (take 71 rest)
            writeIORef eepromAddrBits 6
            writeIORef eepromBuffer [bitVal]
        -- 14-bit address (8KB EEPROM): Read (1,1 + 14 addr + 1 stop = 17 bits)
        (1 : 1 : rest) | len == 17 && (addrBits == 0 || addrBits == 14) -> do
            let blockAddr = fromIntegral (bitsToWord (take 14 rest)) :: Int
                base      = (blockAddr .&. 0x3FF) * 8
            val64 <- foldl (\acc i -> do
                        a <- acc
                        b <- MV.read flash (base + i)
                        pure ((a `shiftL` 8) .|. fromIntegral b)) (pure (0 :: Word64)) [0..7]
            writeIORef eepromAddrBits 14
            writeIORef eepromOut val64
            writeIORef eepromBits 68
            writeIORef eepromBuffer []
        -- 14-bit address (8KB EEPROM): Write (1,0 + 14 addr + 64 data + 1 stop = 81 bits)
        (1 : 0 : rest) | len == 81 && (addrBits == 0 || addrBits == 14) -> do
            let blockAddr = fromIntegral (bitsToWord (take 14 rest)) :: Int
                val64     = bitsToWord (take 64 (drop 14 rest))
                base      = (blockAddr .&. 0x3FF) * 8
            forM_ [0..7] $ \i -> do
                let byteVal = fromIntegral ((val64 `shiftR` ((7 - i) * 8)) .&. 0xFF) :: Word8
                MV.write flash (base + i) byteVal
            writeIORef eepromAddrBits 14
            writeScalarInt busScalars 12 120
            writeIORef eepromBuffer []
        _ | len > 82 -> writeIORef eepromBuffer []
        _ -> writeIORef eepromBuffer nextBuf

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
                                            onTimerAudioOverflow bus t
                                        fireAudio (n - 1)

                                fireAudio overflowCount

                                irqFired <-
                                    if testBit ctrl 6
                                        then raiseIrqFlag bus (3 + t) >> pure True
                                        else pure False

                                go (t + 1) overflowCount
                                    (anyIrq || irqFired)





onTimerAudioOverflow :: Bus -> Int -> IO ()
onTimerAudioOverflow bus@Bus{..} timerIdx = do
    sndCntH <- read16 bus 0x04000082

    let timerA = if testBit sndCntH 10 then 1 else 0
        timerB = if testBit sndCntH 14 then 1 else 0

        refillFifo dst
            | dst == 0x040000A0 = runFifoDma bus 1 dst
            | dst == 0x040000A4 = runFifoDma bus 2 dst
            | otherwise = pure ()

        consumeFifo buf headSlot cntSlot latchSlot histVec dst = do
            prev <- (fromIntegral <$> readSlotInt bus latchSlot) :: IO Int8
            MV.unsafeWrite histVec 6 (fromIntegral prev / 128.0)
            cnt <- readSlotInt bus cntSlot
            if cnt > 0
                then do
                    hd <- readSlotInt bus headSlot
                    s  <- MV.unsafeRead buf hd
                    writeSlotInt bus latchSlot (fromIntegral s)
                    writeSlotInt bus headSlot ((hd + 1) .&. 31)
                    let !cnt' = cnt - 1
                    writeSlotInt bus cntSlot cnt'
                    when (cnt' <= 16) $
                        refillFifo dst
                else do
                    refillFifo dst
                    cnt2 <- readSlotInt bus cntSlot
                    when (cnt2 > 0) $ do
                        hd <- readSlotInt bus headSlot
                        s  <- MV.unsafeRead buf hd
                        writeSlotInt bus latchSlot (fromIntegral s)
                        writeSlotInt bus headSlot ((hd + 1) .&. 31)
                        writeSlotInt bus cntSlot (cnt2 - 1)

    when (timerA == timerIdx) $
        consumeFifo fifoABuf slotFifoAHead slotFifoACount slotLatchA dsHistA 0x040000A0

    when (timerB == timerIdx) $
        consumeFifo fifoBBuf slotFifoBHead slotFifoBCount slotLatchB dsHistB 0x040000A4






serviceFifoDrq :: Bus -> Int -> IO ()
serviceFifoDrq bus ch
    | ch == 1 = do
        c1 <- readSlotInt bus slotFifoACount
        when (c1 <= 16) $ runFifoDma bus 1 0x040000A0
        c2 <- readSlotInt bus slotFifoACount
        when (c2 <= 16) $ runFifoDma bus 1 0x040000A0
    | ch == 2 = do
        c1 <- readSlotInt bus slotFifoBCount
        when (c1 <= 16) $ runFifoDma bus 2 0x040000A4
        c2 <- readSlotInt bus slotFifoBCount
        when (c2 <= 16) $ runFifoDma bus 2 0x040000A4
    | otherwise = pure ()

runFifoDma :: Bus -> Int -> Word32 -> IO ()
runFifoDma bus ch expectedDst
    | ch /= 1 && ch /= 2 = pure ()
    | otherwise = do
        let base = 0x040000B0 + fromIntegral (ch * 12)
            fifoDst = if ch == 1 then 0x040000A0 else 0x040000A4
            srcSlot = if ch == 1 then slotDma1Src else slotDma2Src

        ctrl <- read16 bus (base + 10)
        dst  <- read32 bus (base + 4)

        let enabled = testBit ctrl 15
            timing  = (ctrl `shiftR` 12) .&. 3

        when (enabled && timing == 3 && expectedDst == fifoDst && dst == fifoDst) $ do
            src <- readSlotW32 bus srcSlot
            let region = src `shiftR` 24
                validSrc = region == 0x02 || region == 0x03
                           || (region >= 0x08 && region <= 0x0D)
            if not validSrc
                then pure ()
                else do
                v0 <- read32 bus src
                v1 <- read32 bus (src + 4)
                v2 <- read32 bus (src + 8)
                v3 <- read32 bus (src + 12)
                let isGbaPtr w = let r = w `shiftR` 24
                                 in (r == 0x03 || r == 0x08 || r == 0x09) && (testBit w 0 || (w .&. 3) == 0)
                    isPtrBlock = region == 0x03 && isGbaPtr v0 && isGbaPtr v1 && isGbaPtr v2 && isGbaPtr v3
                if isPtrBlock
                    then do
                        write32 bus fifoDst 0
                        write32 bus fifoDst 0
                        write32 bus fifoDst 0
                        write32 bus fifoDst 0
                    else do
                        write32 bus fifoDst v0
                        write32 bus fifoDst v1
                        write32 bus fifoDst v2
                        write32 bus fifoDst v3
                let srcAdj = (ctrl `shiftR` 7) .&. 3
                    nextSrc = case srcAdj of
                        1 -> src - 16
                        2 -> src
                        _ -> src + 16
                writeSlotW32 bus srcSlot nextSrc
                when (not (testBit ctrl 9)) $
                    write8Raw bus (base + 11) (fromIntegral ((ctrl `shiftR` 8) .&. 0x7F))



stepPsgEnvelopes :: Bus -> Word32 -> IO ()
stepPsgEnvelopes bus@Bus{..} cycles = do
    lSub <- fromIntegral <$> readScalarW64 busScalars 24 :: IO Word32
    let lTotal = lSub + cycles
    writeScalarW64 busScalars 24 (fromIntegral (lTotal `mod` 65536))
    when (lTotal >= 65536) $ do
        s1CntX <- read16 bus 0x04000064
        s2CntH <- read16 bus 0x0400006C
        s3CntX <- read16 bus 0x04000074
        s4CntH <- read16 bus 0x0400007C
        let tickLen reg lenRef envRef =
                when (testBit reg 14) $ do
                    l <- readIORef lenRef
                    if l > 1
                        then writeIORef' lenRef (l - 1)
                        else writeIORef' lenRef 0 >> writeIORef' envRef 0
        tickLen s1CntX psgLen1 psgEnv1
        tickLen s2CntH psgLen2 psgEnv2
        tickLen s4CntH psgLen4 psgEnv4
        when (testBit s3CntX 14) $ do
            l3 <- readIORef psgLen3
            writeIORef' psgLen3 (if l3 > 1 then l3 - 1 else 0)

    -- 128 Hz Sweep clock (131,072 cycles) for Channel 1
    swSub <- fromIntegral <$> readScalarW64 busScalars 25 :: IO Word32
    let swTotal = swSub + cycles
    writeScalarW64 busScalars 25 (fromIntegral (swTotal `mod` 131072))
    when (swTotal >= 131072) $ do
        s1CntL <- read16 bus 0x04000060
        s1CntX <- read16 bus 0x04000064
        let swPeriod = fromIntegral ((s1CntL `shiftR` 4) .&. 0x7) :: Int32
            swNeg    = testBit s1CntL 3
            swShift  = fromIntegral (s1CntL .&. 0x7) :: Int
            curFreq  = fromIntegral (s1CntX .&. 0x7FF) :: Int32
        when (swPeriod > 0 && swShift > 0 && curFreq > 0) $ do
            swCnt <- MV.unsafeRead hleLastWav 3
            if swCnt + 1 >= fromIntegral swPeriod
                then do
                    MV.unsafeWrite hleLastWav 3 0
                    let delta   = curFreq `shiftR` swShift
                        newFreq = if swNeg then curFreq - delta else curFreq + delta
                    if newFreq > 2047
                        then writeIORef' psgEnv1 0
                        else when (newFreq >= 0) $ do
                            let nextX = (s1CntX .&. complement 0x7FF) .|. (fromIntegral newFreq .&. 0x7FF)
                            write8Raw bus 0x04000064 (fromIntegral nextX)
                            write8Raw bus 0x04000065 (fromIntegral (nextX `shiftR` 8))
                else MV.unsafeWrite hleLastWav 3 (swCnt + 1)

    sub <- fromIntegral <$> readScalarW64 busScalars 26 :: IO Word32
    let total = sub + cycles
    writeScalarW64 busScalars 26 (fromIntegral (total `mod` 262144))
    when (total >= 262144) $ do
        s1CntH <- read16 bus 0x04000062
        s2CntL <- read16 bus 0x04000068
        s4CntL <- read16 bus 0x04000078
        let updateEnv ref cntVec idx reg = do
                let step = fromIntegral ((reg `shiftR` 8) .&. 0x7) :: Int32
                when (step > 0) $ do
                    cnt <- MV.read cntVec idx
                    if cnt + 1 >= fromIntegral step
                        then do
                            MV.write cntVec idx 0
                            v <- readIORef ref
                            let v' = if testBit reg 11 then min 15 (v + 1) else max 0 (v - 1)
                            writeIORef' ref v'
                        else MV.write cntVec idx (cnt + 1)
        updateEnv psgEnv1 hleLastWav 0 s1CntH
        updateEnv psgEnv2 hleLastWav 1 s2CntL
        updateEnv psgEnv4 hleLastWav 2 s4CntL

stepAudioMixer :: Bus -> Word32 -> IO ()
stepAudioMixer bus@Bus{..} cycles = do
    lSub0  <- fromIntegral <$> readScalarW64 busScalars 24 :: IO Word32
    swSub0 <- fromIntegral <$> readScalarW64 busScalars 25 :: IO Word32
    evSub0 <- fromIntegral <$> readScalarW64 busScalars 26 :: IO Word32
    if lSub0 + cycles >= 65536 || swSub0 + cycles >= 131072 || evSub0 + cycles >= 262144
        then stepPsgEnvelopes bus cycles
        else do
            writeScalarW64 busScalars 24 (fromIntegral (lSub0 + cycles))
            writeScalarW64 busScalars 25 (fromIntegral (swSub0 + cycles))
            writeScalarW64 busScalars 26 (fromIntegral (evSub0 + cycles))

    sub     <- fromIntegral <$> readScalarW64 busScalars 23 :: IO Word32
    rateNum <- fromIntegral <$> readScalarW64 busScalars 22 :: IO Word32
    let total   = sub + cycles * rateNum
        samples = total `div` 131072

    writeScalarW64 busScalars 23 (fromIntegral (total `mod` 131072))

    when (samples > 0) $ do
        sndCntX <- read16 bus 0x04000084

        if not (testBit sndCntX 7)
            then writeSlotInt bus slotAudioBufLen 0
            else do
                sndCntL <- read16 bus 0x04000080
                sndCntH <- read16 bus 0x04000082

                s1CntH <- read16 bus 0x04000062
                s1CntX <- read16 bus 0x04000064
                s2CntL <- read16 bus 0x04000068
                s2CntH <- read16 bus 0x0400006C
                s3CntL <- read16 bus 0x04000070
                s3CntH <- read16 bus 0x04000072
                s3CntX <- read16 bus 0x04000074
                s4CntH <- read16 bus 0x0400007C

                vol1 <- fromIntegral <$> readIORef psgEnv1 :: IO Double
                vol2 <- fromIntegral <$> readIORef psgEnv2 :: IO Double
                vol4 <- fromIntegral <$> readIORef psgEnv4 :: IO Double
                len3 <- readIORef psgLen3

                let sampleRate = 48000.0 :: Double
                    dutyThresh d = case d of
                        0 -> 0.125
                        1 -> 0.25
                        2 -> 0.50
                        _ -> 0.75

                    rate1 = fromIntegral (s1CntX .&. 0x7FF) :: Double
                    freq1 = if rate1 < 2048 then 131072.0 / (2048.0 - rate1) else 0
                    duty1 = dutyThresh ((s1CntH `shiftR` 6) .&. 0x3)

                    rate2 = fromIntegral (s2CntH .&. 0x7FF) :: Double
                    freq2 = if rate2 < 2048 then 131072.0 / (2048.0 - rate2) else 0
                    duty2 = dutyThresh ((s2CntL `shiftR` 6) .&. 0x3)

                    ch3On    = testBit s3CntL 7 && (not (testBit s3CntX 14) || len3 > 0)
                    vol3Code = (s3CntH `shiftR` 13) .&. 0x7
                    rate3    = fromIntegral (s3CntX .&. 0x7FF) :: Double
                    freq3    = if rate3 < 2048 then 65536.0 / (2048.0 - rate3) else 0

                    divCode = fromIntegral (s4CntH .&. 0x7) :: Double
                    shiftN  = fromIntegral ((s4CntH `shiftR` 4) .&. 0xF) :: Int
                    divisor = if divCode == 0 then 0.5 else divCode
                    freq4   = if shiftN >= 14 then 0 else 524288.0 / divisor / fromIntegral (1 `shiftL` (shiftN + 1) :: Int)
                    width7  = testBit s4CntH 3

                    evalSquare8x !p !freq !duty !vol =
                        let !dt = freq / sampleRate
                            !p1 = p + dt
                            !pw = if p1 >= 1.0 then p1 - 1.0 else p1
                            polyBlep !t
                                | t < dt = let !x = t / dt in x + x - x * x - 1.0
                                | t > 1.0 - dt = let !x = (t - 1.0) / dt in x * x + x + x + 1.0
                                | otherwise = 0.0
                        in if vol > 0 && freq > 0 && freq < 21000.0
                            then let !raw = if pw < duty then 1.0 else -1.0
                                     !t2  = let !u = pw - duty in if u < 0.0 then u + 1.0 else u
                                     !blep = polyBlep pw - polyBlep t2
                                 in (# pw, (raw + blep) * (vol / 15.0) #)
                            else (# pw, 0 #)

                    psgGain = case sndCntH .&. 0x3 of
                        0 -> 0.25
                        1 -> 0.50
                        2 -> 1.00
                        _ -> 0.25

                    masterL = (fromIntegral ((sndCntL `shiftR` 4) .&. 0x7) + 1.0) / 8.0 :: Double
                    masterR = (fromIntegral (sndCntL .&. 0x7) + 1.0) / 8.0 :: Double
                    tAIdx   = if testBit sndCntH 10 then 1 else 0
                    tBIdx   = if testBit sndCntH 14 then 1 else 0
                curTA <- fromIntegral <$> read16 bus (0x04000100 + fromIntegral (tAIdx * 4)) :: IO Double
                relTA <- fromIntegral <$> MV.unsafeRead timersReload tAIdx :: IO Double
                curTB <- fromIntegral <$> read16 bus (0x04000100 + fromIntegral (tBIdx * 4)) :: IO Double
                relTB <- fromIntegral <$> MV.unsafeRead timersReload tBIdx :: IO Double
                let !spanA  = max 1.0 (65536.0 - relTA)
                    !fracA  = max 0.0 (min 1.0 ((curTA - relTA) / spanA))
                    !spanB  = max 1.0 (65536.0 - relTB)
                    !fracB  = max 0.0 (min 1.0 ((curTB - relTB) / spanB))
                rawA0     <- (fromIntegral <$> readSlotInt bus slotLatchA) :: IO Int8
                rawB0     <- (fromIntegral <$> readSlotInt bus slotLatchB) :: IO Int8
                prevA0    <- MV.unsafeRead dsHistA 6
                prevB0    <- MV.unsafeRead dsHistB 6
                s1A0      <- MV.unsafeRead dsHistA 4
                s2A0      <- MV.unsafeRead dsHistA 5
                s1B0      <- MV.unsafeRead dsHistB 4
                s2B0      <- MV.unsafeRead dsHistB 5
                prevC30   <- MV.unsafeRead dsHistA 1
                envFastL0 <- MV.unsafeRead dsHistA 2
                envSlowL0 <- MV.unsafeRead dsHistA 3
                envFastR0 <- MV.unsafeRead dsHistB 2
                envSlowR0 <- MV.unsafeRead dsHistB 3
                p10       <- readScalarDbl busScalars 6
                p20       <- readScalarDbl busScalars 7
                p30       <- readScalarDbl busScalars 8
                p40       <- readScalarDbl busScalars 9
                lfsr0     <- fromIntegral <$> readScalarW64 busScalars 10 :: IO Word16
                prevInL0  <- readScalarDbl busScalars 0
                prevInR0  <- readScalarDbl busScalars 1
                dcOutL0   <- readScalarDbl busScalars 2
                dcOutR0   <- readScalarDbl busScalars 3
                lp1L0     <- readScalarDbl busScalars 4
                xfIdx0    <- readScalarInt busScalars 5

                let !currA     = fromIntegral rawA0 / 128.0 :: Double
                    !currB     = fromIntegral rawB0 / 128.0 :: Double
                    !inA       = prevA0 + fracA * (currA - prevA0)
                    !inB       = prevB0 + fracB * (currB - prevB0)
                    !dp3       = freq3 / sampleRate
                    !dp4       = freq4 / sampleRate
                    !playBank  = if testBit s3CntL 6 then 1 else 0
                    !volScale3 = case vol3Code of
                        1 -> 1.0
                        2 -> 0.5
                        3 -> 0.25
                        4 -> 0.75
                        _ -> 0.0
                    !ch3Active = ch3On && vol3Code /= 0 && freq3 > 0 && freq3 < 21000.0
                    !en1L  = testBit sndCntL 12
                    !en2L  = testBit sndCntL 13
                    !en3L  = testBit sndCntL 14
                    !en4L  = testBit sndCntL 15
                    !en1R  = testBit sndCntL 8
                    !en2R  = testBit sndCntL 9
                    !en3R  = testBit sndCntL 10
                    !en4R  = testBit sndCntL 11
                    !gainA = if testBit sndCntH 2 then 0.85 else 0.425
                    !gainB = if testBit sndCntH 3 then 0.85 else 0.425
                    !enAL  = testBit sndCntH 9
                    !enAR  = testBit sndCntH 8
                    !enBL  = testBit sndCntH 13
                    !enBR  = testBit sndCntH 12

                    noiseStep x =
                        let !xorBit  = (x `xor` (x `shiftR` 1)) .&. 1
                            !shifted = (x `shiftR` 1) .|. (xorBit `shiftL` 14)
                        in if width7
                            then (shifted .&. complement (1 `shiftL` 6)) .|. (xorBit `shiftL` 6)
                            else shifted

                    stepLfsr 0 !x = x
                    stepLfsr k !x = stepLfsr (k - 1) (noiseStep x)

                    softClip x
                        | x >  0.88 = let !y = (x - 0.88) / 0.12 in  0.88 + 0.12 * (y / (1.0 + y))
                        | x < -0.88 = let !y = (-x - 0.88) / 0.12 in -0.88 - 0.12 * (y / (1.0 + y))
                        | otherwise = x

                    genOneSample
                        :: Int -> Word32
                        -> Double -> Double -> Double -> Double -> Word16
                        -> Double -> Double -> Double -> Double -> Double
                        -> Double -> Double -> Double -> Double -> Double -> Int
                        -> Double -> Double -> Double -> Double
                        -> IO Int
                    genOneSample !idx 0 !p1 !p2 !p3 !p4 !lfsr !s1A !s2A !s1B !s2B !prevC3 !prevInL !prevInR !dcOutL !dcOutR !lp1L !xfIdx !envFastL !envSlowL !envFastR !envSlowR = do
                        writeScalarDbl busScalars 6 p1
                        writeScalarDbl busScalars 7 p2
                        writeScalarDbl busScalars 8 p3
                        writeScalarDbl busScalars 9 p4
                        writeScalarW64 busScalars 10 (fromIntegral lfsr)
                        writeScalarDbl busScalars 0 prevInL
                        writeScalarDbl busScalars 1 prevInR
                        writeScalarDbl busScalars 2 dcOutL
                        writeScalarDbl busScalars 3 dcOutR
                        writeScalarDbl busScalars 4 lp1L
                        writeScalarInt busScalars 5 xfIdx
                        MV.unsafeWrite dsHistA 4 s1A
                        MV.unsafeWrite dsHistA 5 s2A
                        MV.unsafeWrite dsHistB 4 s1B
                        MV.unsafeWrite dsHistB 5 s2B
                        MV.unsafeWrite dsHistA 1 prevC3
                        MV.unsafeWrite dsHistA 2 envFastL
                        MV.unsafeWrite dsHistA 3 envSlowL
                        MV.unsafeWrite dsHistB 2 envFastR
                        MV.unsafeWrite dsHistB 3 envSlowR
                        pure idx
                    genOneSample !idx n !p1 !p2 !p3 !p4 !lfsr !s1A !s2A !s1B !s2B !prevC3 !prevInL !prevInR !dcOutL !dcOutR !lp1L !xfIdx !envFastL !envSlowL !envFastR !envSlowR = do
                        let !(# p1w, c1 #) = evalSquare8x p1 freq1 duty1 vol1
                            !(# p2w, c2 #) = evalSquare8x p2 freq2 duty2 vol2
                            !p3' = p3 + dp3
                            !p3w = if p3' >= 1.0 then p3' - 1.0 else p3'

                        c3 <- if ch3Active
                            then do
                                let !pos  = p3w * 32.0
                                    !ipos = floor pos :: Int
                                    !idx0 = ipos .&. 31
                                    !idx1 = (idx0 + 1) .&. 31
                                    !frac = pos - fromIntegral ipos
                                    readNib i = do
                                        wb <- MV.unsafeRead waveRam (playBank * 16 + (i `shiftR` 1))
                                        pure $ if testBit i 0
                                            then fromIntegral (wb .&. 0xF) :: Double
                                            else fromIntegral ((wb `shiftR` 4) .&. 0xF) :: Double
                                n0 <- readNib idx0
                                n1 <- readNib idx1
                                let !interp   = n0 + (n1 - n0) * frac
                                    !centered = (interp - 7.5) / 7.5
                                pure (prevC3 + 0.35 * ((centered * volScale3) - prevC3))
                            else
                                pure (prevC3 * 0.85)

                        let !p4'        = p4 + dp4
                            !noiseSteps = if vol4 > 0 then (floor p4' :: Int) else 0
                            !p4w        = p4' - fromIntegral noiseSteps
                            !lfsr'      = if noiseSteps > 0 then stepLfsr noiseSteps lfsr else lfsr
                            !c4         = if vol4 > 0
                                          then (if not (testBit lfsr' 0) then 1.0 else -1.0) * (vol4 / 15.0)
                                          else 0

                            !f1A = s1A + 0.52 * (inA - s1A)
                            !la  = s2A + 0.52 * (f1A - s2A)
                            !f1B = s1B + 0.52 * (inB - s1B)
                            !lb  = s2B + 0.52 * (f1B - s2B)

                            !psgL = masterL * psgGain *
                                ( (if en1L then c1 else 0)
                                + (if en2L then c2 else 0)
                                + (if en3L then c3 else 0)
                                + (if en4L then c4 else 0) ) * 0.22

                            !psgR = masterR * psgGain *
                                ( (if en1R then c1 else 0)
                                + (if en2R then c2 else 0)
                                + (if en3R then c3 else 0)
                                + (if en4R then c4 else 0) ) * 0.22

                            !pcmA = la * gainA
                            !pcmB = lb * gainB

                            !dryL = psgL + (if enAL then pcmA else 0) + (if enBL then pcmB else 0)
                            !dryR = psgR + (if enAR then pcmA else 0) + (if enBR then pcmB else 0)

                            !noDcL    = dryL - prevInL + 0.999 * dcOutL
                            !noDcR    = dryR - prevInR + 0.999 * dcOutR
                            !bassMono = lp1L + 0.021 * (0.5 * (noDcL + noDcR) - lp1L)
                            !highL    = noDcL - bassMono
                            !highR    = noDcR - bassMono
                            !haasIdx  = (xfIdx - 26) .&. 31

                        !haasDelL <- MV.unsafeRead xfeedBufL haasIdx
                        !haasDelR <- MV.unsafeRead xfeedBufR haasIdx
                        MV.unsafeWrite xfeedBufL xfIdx highL
                        MV.unsafeWrite xfeedBufR xfIdx highR

                        let !fusedL  = bassMono + highL + 0.24 * haasDelR
                            !fusedR  = bassMono + highR + 0.24 * haasDelL
                            !absL    = abs fusedL
                            !absR    = abs fusedR
                            !fastL'  = envFastL + 0.018 * (absL - envFastL)
                            !slowL'  = envSlowL + 0.00075 * (absL - envSlowL)
                            !fastR'  = envFastR + 0.018 * (absR - envFastR)
                            !slowR'  = envSlowR + 0.00075 * (absR - envSlowR)
                            !onsetL  = max 0.0 (fastL' - slowL')
                            !onsetR  = max 0.0 (fastR' - slowR')
                            !shapedL = fusedL * (1.0 + 0.45 * onsetL)
                            !shapedR = fusedR * (1.0 + 0.45 * onsetR)
                            !outL    = softClip shapedL
                            !outR    = softClip shapedR
                            !sL      = realToFrac (outL * 0.92) :: Float
                            !sR      = realToFrac (outR * 0.92) :: Float

                        if idx + 1 < 8192
                            then do
                                SMV.unsafeWrite audioBuf idx sL
                                SMV.unsafeWrite audioBuf (idx + 1) sR
                                genOneSample (idx + 2) (n - 1) p1w p2w p3w p4w lfsr' f1A la f1B lb c3 dryL dryR noDcL noDcR bassMono ((xfIdx + 1) .&. 31) fastL' slowL' fastR' slowR'
                            else genOneSample idx 0 p1w p2w p3w p4w lfsr' f1A la f1B lb c3 dryL dryR noDcL noDcR bassMono ((xfIdx + 1) .&. 31) fastL' slowL' fastR' slowR'

                prevLen <- readSlotInt bus slotAudioBufLen
                nextLen <- genOneSample prevLen samples p10 p20 p30 p40 lfsr0 s1A0 s2A0 s1B0 s2B0 prevC30 prevInL0 prevInR0 dcOutL0 dcOutR0 lp1L0 xfIdx0 envFastL0 envSlowL0 envFastR0 envSlowR0
                writeSlotInt bus slotAudioBufLen nextLen

runVBlankDma :: Bus -> IO ()
runVBlankDma bus = forM_ (enumFromTo 0 3) $ \ch -> runDmaChannel bus ch 1

runHBlankDma :: Bus -> IO ()
runHBlankDma bus = forM_ (enumFromTo 0 3) $ \ch -> runDmaChannel bus ch 2

runDmaIfTriggered :: Bus -> Int -> IO ()
runDmaIfTriggered bus ch = runDmaChannel bus ch 0



runDmaChannel :: Bus -> Int -> Word16 -> IO ()
runDmaChannel bus ch expectedTiming = do
    let base = 0x040000B0 + fromIntegral (ch * 12)

    ctrl <- read16 bus (base + 10)
    let enabled = testBit ctrl 15
        timing  = (ctrl `shiftR` 12) .&. 0x3

    when (enabled && timing == expectedTiming) $ do
        curActive <- readIORef (dmaActiveCh bus)
        if ch >= curActive
            then modifyIORef' (dmaPendingMask bus) (`setBit` ch)
            else do
                writeIORef (dmaActiveCh bus) ch
                executeDmaTransfer bus ch base ctrl
                writeIORef (dmaActiveCh bus) curActive
                when (curActive == 4) $ drainPendingDmas bus

drainPendingDmas :: Bus -> IO ()
drainPendingDmas bus = do
    mask <- readIORef (dmaPendingMask bus)
    when (mask /= 0) $ do
        let nextCh = if testBit mask 0 then 0
                     else if testBit mask 1 then 1
                     else if testBit mask 2 then 2
                     else 3
        writeIORef (dmaPendingMask bus) (clearBit mask nextCh)
        let base = 0x040000B0 + fromIntegral (nextCh * 12)
        ctrl <- read16 bus (base + 10)
        when (testBit ctrl 15) $ do
            writeIORef (dmaActiveCh bus) nextCh
            executeDmaTransfer bus nextCh base ctrl
            writeIORef (dmaActiveCh bus) 4
        drainPendingDmas bus

executeDmaTransfer :: Bus -> Int -> Word32 -> Word16 -> IO ()
executeDmaTransfer bus ch base ctrl = do
        rawSrc <- read32 bus base
        rawDst <- read32 bus (base + 4)
        rawCnt <- fromIntegral <$> rdByteArr16 (ioRegs bus) (fromIntegral (base - 0x04000000 + 8))
            :: IO Word32

        let count =
                if rawCnt == 0
                    then if ((ctrl `shiftR` 12) .&. 0x3) == 0 && (ch == 1 || ch == 2)
                         then 0
                         else if ch == 3 then 0x10000 else 0x4000
                    else rawCnt

            is32Bit = testBit ctrl 10
            alignMask = if is32Bit then complement 3 else complement 1
            src = rawSrc .&. alignMask
            dst = rawDst .&. alignMask
            step = (if is32Bit then 4 else 2) :: Int64

            dstAdj = (ctrl `shiftR` 5) .&. 3
            srcAdj = (ctrl `shiftR` 7) .&. 3

            stepFor mode = case mode of
                0 -> step
                1 -> negate step
                2 -> 0
                _ -> step

            dStep = stepFor dstAdj
            sStep = stepFor srcAdj

        let dmaLoop !i !sAddr !dAddr
                | i >= count = pure ()
                | otherwise = do
                    if is32Bit
                        then do
                            v <- read32 bus sAddr
                            writeScalarW64 (busScalars bus) 20 . fromIntegral $ v
                            write32 bus dAddr v
                        else do
                            v <- read16 bus sAddr
                            let v32 = (fromIntegral v .|. (fromIntegral v `shiftL` 16)) :: Word32
                            writeScalarW64 (busScalars bus) 20 . fromIntegral $ v32
                            write16 bus dAddr v
                    dmaLoop (i + 1)
                        (fromIntegral (fromIntegral sAddr + sStep :: Int64))
                        (fromIntegral (fromIntegral dAddr + dStep :: Int64))
        when (cartSaveType bus == SaveEEPROM && (dst `shiftR` 24) == 0x0D && (sizeofByteArray (rom bus) <= 0x01000000 || (dst .&. 0x01FFFF00) == 0x01FFFF00)) $
            if count == 17 || count == 81 then writeIORef (eepromAddrBits bus) 14
            else when (count == 9 || count == 73) $ writeIORef (eepromAddrBits bus) 6
        dmaLoop 0 src dst

        let !nextSrc = fromIntegral (fromIntegral src + fromIntegral count * sStep :: Int64) :: Word32
            !nextDst = fromIntegral (fromIntegral dst + fromIntegral count * dStep :: Int64) :: Word32
        write8Raw bus base       (fromIntegral nextSrc)
        write8Raw bus (base + 1) (fromIntegral (nextSrc `shiftR` 8))
        write8Raw bus (base + 2) (fromIntegral (nextSrc `shiftR` 16))
        write8Raw bus (base + 3) (fromIntegral (nextSrc `shiftR` 24))
        when (dstAdj /= 3) $ do
            write8Raw bus (base + 4) (fromIntegral nextDst)
            write8Raw bus (base + 5) (fromIntegral (nextDst `shiftR` 8))
            write8Raw bus (base + 6) (fromIntegral (nextDst `shiftR` 16))
            write8Raw bus (base + 7) (fromIntegral (nextDst `shiftR` 24))

        let sReg = fromIntegral (src `shiftR` 24) :: Int
            dReg = fromIntegral (dst `shiftR` 24) :: Int
            regWait r
                | r == 0x02 = 2
                | r >= 0x08 && r <= 0x0F =
                    1
                | otherwise = 0
        sWs <- if sReg >= 0x08 && sReg <= 0x0F then MV.unsafeRead (waitStates bus) ((sReg .&. 7) + 8) else pure (regWait sReg)
        dWs <- if dReg >= 0x08 && dReg <= 0x0F then MV.unsafeRead (waitStates bus) ((dReg .&. 7) + 8) else pure (regWait dReg)
        let !busWidthMult = if is32Bit && (sReg >= 0x08 || dReg >= 0x08) then 2 else 1
            !stallCycles  = 2 + fromIntegral count * (1 + busWidthMult * (sWs + dWs) `div` 2)
        do { curS <- readScalarInt (busScalars bus) 11; writeScalarInt (busScalars bus) 11 (curS + stallCycles) }

        when (not (testBit ctrl 9)) $
            write8Raw bus (base + 11)
                (fromIntegral ((ctrl `shiftR` 8) .&. 0x7F))
        when (testBit ctrl 14) $
            raiseIrqFlag bus (8 + ch)


toBcd :: Int -> Word8
toBcd n =
    let tens = (n `div` 10) .&. 0xF
        ones = (n `mod` 10) .&. 0xF
    in fromIntegral ((tens `shiftL` 4) .|. ones)

readLiveRtcBytes :: Bool -> IO [Word8]
readLiveRtcBytes includeDate = do
    now <- getCurrentTime
    tz  <- getCurrentTimeZone
    let local = utcToLocalTime tz now
        day   = localDay local
        tod   = localTimeOfDay local
        (yr, mo, dy) = toGregorian day
        (_, _, dow)  = toWeekDate day
        bcdYr  = toBcd (fromIntegral (yr `mod` 100))
        bcdMo  = toBcd mo
        bcdDy  = toBcd dy
        bcdDow = toBcd (dow `mod` 7)
        bcdHr  = toBcd (todHour tod)
        bcdMn  = toBcd (todMin tod)
        bcdSc  = toBcd (floor (todSec tod))
    pure $ if includeDate
        then [bcdYr, bcdMo, bcdDy, bcdDow, bcdHr, bcdMn, bcdSc]
        else [bcdHr, bcdMn, bcdSc]

writeGpio16 :: Bus -> Word32 -> Word16 -> IO ()
writeGpio16 Bus{..} aligned val = case aligned of
    0x080000C8 -> let !v = val .&. 1 in writeIORef gpioCtrl (fromIntegral v) >> writeScalarInt busScalars 28 (fromIntegral v)
    0x080000C6 -> writeIORef gpioDir  (fromIntegral (val .&. 0xF))
    0x080000C4 -> do
        prev <- readIORef gpioData
        dir  <- readIORef gpioDir
        let raw     = fromIntegral (val .&. 0xF) :: Word8
            next    = (prev .&. complement dir) .|. (raw .&. dir)
            prevCs  = testBit prev 2
            nextCs  = testBit next 2
            prevSck = testBit prev 0
            nextSck = testBit next 0
            sioIn   = testBit next 1
        writeIORef gpioData next
        case cartSensorType of
            SensorSolar -> do
                let prevClk = testBit prev 0
                    nextClk = testBit next 0
                    nextRst = testBit next 1
                if nextRst
                    then do
                        writeIORef solarCounter 0
                        writeIORef gpioData (clearBit next 3)
                    else when (not prevClk && nextClk) $ do
                        c   <- readIORef solarCounter
                        lvl <- readIORef solarLevel
                        let c1  = c + 1
                            flg = c1 >= (255 - lvl)
                        writeIORef solarCounter c1
                        writeIORef gpioData (if flg then setBit next 3 else clearBit next 3)
            SensorGyro -> do
                let prevStart = testBit prev 0
                    nextStart = testBit next 0
                    prevClk   = testBit prev 1
                    nextClk   = testBit next 1
                when (not prevStart && nextStart) $ do
                    smp <- readIORef gyroSample
                    writeIORef gyroShift (smp .&. 0x0FFF)
                when (not prevClk && nextClk) $ do
                    sh <- readIORef gyroShift
                    let outBit = if testBit sh 11 then 4 else 0
                    writeIORef gpioData ((next .&. complement 4) .|. outBit)
                    writeIORef gyroShift ((sh `shiftL` 1) .&. 0x0FFF)
            _ -> if not nextCs
                then do
                    writeIORef rtcState 0
                    writeIORef rtcBits 0
                    writeIORef rtcShift 0
                else do
                    when (not prevCs && nextCs) $ do
                        writeIORef rtcState 1
                        writeIORef rtcBits 0
                        writeIORef rtcShift 0
                    when (not prevSck && nextSck) $ do
                        st   <- readIORef rtcState
                        bits <- readIORef rtcBits
                        sh   <- readIORef rtcShift
                        case st of
                            1 -> do
                                let sh1   = (sh `shiftL` 1) .|. (if sioIn then 1 else 0)
                                    bits1 = bits + 1
                                if bits1 < 8
                                    then writeIORef rtcShift sh1 >> writeIORef rtcBits bits1
                                    else do
                                        let cmdCode = (sh1 `shiftR` 1) .&. 0x7
                                            isRead  = testBit sh1 0
                                        writeIORef rtcCmd cmdCode
                                        writeIORef rtcBits 0
                                        writeIORef rtcShift 0
                                        if isRead
                                            then do
                                                payload <- case cmdCode of
                                                    1 -> pure [0x40]
                                                    2 -> readLiveRtcBytes True
                                                    3 -> readLiveRtcBytes False
                                                    _ -> pure [0x00]
                                                writeIORef rtcData payload
                                                writeIORef rtcState 2
                                                case payload of
                                                    (b0:_) -> do
                                                        let outBit = if testBit b0 0 then 2 else 0
                                                        writeIORef gpioData ((next .&. complement 2) .|. outBit)
                                                    [] -> pure ()
                                            else writeIORef rtcState 3
                            2 -> do
                                payload <- readIORef rtcData
                                case payload of
                                    [] -> pure ()
                                    (curB : rest) -> do
                                        let bits1 = bits + 1
                                        if bits1 < 8
                                            then do
                                                writeIORef rtcBits bits1
                                                let outBit = if testBit curB bits1 then 2 else 0
                                                writeIORef gpioData ((next .&. complement 2) .|. outBit)
                                            else do
                                                writeIORef rtcBits 0
                                                writeIORef rtcData rest
                                                case rest of
                                                    (nxtB : _) -> do
                                                        let outBit = if testBit nxtB 0 then 2 else 0
                                                        writeIORef gpioData ((next .&. complement 2) .|. outBit)
                                                    [] -> writeIORef rtcState 0
                            3 -> do
                                let bits1 = bits + 1
                                writeIORef rtcBits (if bits1 < 8 then bits1 else 0)
                            _ -> pure ()
    _ -> pure ()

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
