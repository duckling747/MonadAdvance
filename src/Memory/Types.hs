{-# LANGUAGE BangPatterns, MagicHash, RecordWildCards, StrictData, UnboxedTuples #-}

module Memory.Types
    ( Bus(..)
    , ScalarSlot(..)
    , slotPrefetchAfterFetch, slotSeqWait, slotOpenBus, slotCurPc, slotPrefetchEn
    , slotBg2RefX, slotBg2RefY, slotBg3RefX, slotBg3RefY
    , slotFifoAHead, slotFifoATail, slotFifoACount
    , slotFifoBHead, slotFifoBTail, slotFifoBCount
    , slotLatchA, slotLatchB, slotDma1Src, slotDma2Src, slotAudioBufLen
    , readSlotInt, writeSlotInt, readSlotI32, writeSlotI32, readSlotW32, writeSlotW32
    , bumpBgGen, modifyIwramGen
    , readScalarW64, writeScalarW64, readScalarInt, writeScalarInt, readScalarDbl, writeScalarDbl
    , rdByteArr16, rdByteArr32, wrByteArr16, wrByteArr32
    , rdRom8, rdRom16, rdRom32
    ) where

import Cartridge (SaveType, SensorType)
import Data.Array.Byte (ByteArray(..), MutableByteArray(..))
import Data.Int (Int8, Int16, Int32)
import Data.IORef (IORef)
import Data.Vector.Primitive.Mutable qualified as PMV
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Vector.Unboxed.Base (MVector(MV_Word8))
import Data.Vector.Unboxed.Mutable (IOVector)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Exts
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import GHC.IO (IO(..))
import GHC.Word (Word8(..), Word16(..), Word32(..))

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
    , rawAudioBuf   :: {-# UNPACK #-} !(SMV.IOVector Int16)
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
