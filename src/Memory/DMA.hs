{-# LANGUAGE BangPatterns, RecordWildCards, StrictData #-}

module Memory.DMA
    ( DmaMemOps(..)
    , serviceFifoDrq
    , runFifoDma
    , runVBlankDma
    , runHBlankDma
    , runDmaIfTriggered
    , runDmaChannel
    ) where

import Cartridge (SaveType(..))
import Control.Monad (when)
import Data.Bits ((.&.), (.|.), clearBit, complement, setBit, shiftL, shiftR, testBit)
import Data.Foldable (forM_)
import Data.Int (Int64)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.Primitive.ByteArray (sizeofByteArray)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32)
import Memory.Types

data DmaMemOps = DmaMemOps
    { dmaRead16   :: !(Word32 -> IO Word16)
    , dmaRead32   :: !(Word32 -> IO Word32)
    , dmaWrite16  :: !(Word32 -> Word16 -> IO ())
    , dmaWrite32  :: !(Word32 -> Word32 -> IO ())
    , dmaWrite8Io :: !(Word32 -> Word8 -> IO ())
    , dmaRaiseIrq :: !(Int -> IO ())
    }

serviceFifoDrq :: DmaMemOps -> Bus -> Int -> IO ()
serviceFifoDrq ops bus ch
    | ch == 1 = do
        c1 <- readSlotInt bus slotFifoACount
        when (c1 <= 16) $ runFifoDma ops bus 1 0x040000A0
        c2 <- readSlotInt bus slotFifoACount
        when (c2 <= 16) $ runFifoDma ops bus 1 0x040000A0
    | ch == 2 = do
        c1 <- readSlotInt bus slotFifoBCount
        when (c1 <= 16) $ runFifoDma ops bus 2 0x040000A4
        c2 <- readSlotInt bus slotFifoBCount
        when (c2 <= 16) $ runFifoDma ops bus 2 0x040000A4
    | otherwise = pure ()

runFifoDma :: DmaMemOps -> Bus -> Int -> Word32 -> IO ()
runFifoDma ops bus ch expectedDst
    | ch /= 1 && ch /= 2 = pure ()
    | otherwise = do
        let base = 0x040000B0 + fromIntegral (ch * 12)
            fifoDst = if ch == 1 then 0x040000A0 else 0x040000A4
            srcSlot = if ch == 1 then slotDma1Src else slotDma2Src

        ctrl <- dmaRead16 ops (base + 10)
        dst  <- dmaRead32 ops (base + 4)

        let enabled = testBit ctrl 15
            timing  = (ctrl `shiftR` 12) .&. 3

        when (enabled && timing == 3 && expectedDst == fifoDst && (dst .&. complement 3) == fifoDst) $ do
            src <- readSlotW32 bus srcSlot
            let region = src `shiftR` 24
                validSrc = region == 0x02 || region == 0x03
                           || (region >= 0x08 && region <= 0x0D)
            if not validSrc
                then pure ()
                else do
                v0 <- dmaRead32 ops src
                v1 <- dmaRead32 ops (src + 4)
                v2 <- dmaRead32 ops (src + 8)
                v3 <- dmaRead32 ops (src + 12)
                dmaWrite32 ops fifoDst v0
                dmaWrite32 ops fifoDst v1
                dmaWrite32 ops fifoDst v2
                dmaWrite32 ops fifoDst v3
                let srcAdj = (ctrl `shiftR` 7) .&. 3
                    nextSrc = case srcAdj of
                        1 -> src - 16
                        2 -> src
                        _ -> src + 16
                writeSlotW32 bus srcSlot nextSrc
                when (not (testBit ctrl 9)) $
                    dmaWrite8Io ops (base + 11) (fromIntegral ((ctrl `shiftR` 8) .&. 0x7F))

runVBlankDma :: DmaMemOps -> Bus -> IO ()
runVBlankDma ops bus = forM_ (enumFromTo 0 3) $ \ch -> runDmaChannel ops bus ch 1

runHBlankDma :: DmaMemOps -> Bus -> IO ()
runHBlankDma ops bus = forM_ (enumFromTo 0 3) $ \ch -> runDmaChannel ops bus ch 2

runDmaIfTriggered :: DmaMemOps -> Bus -> Int -> IO ()
runDmaIfTriggered ops bus ch = runDmaChannel ops bus ch 0



runDmaChannel :: DmaMemOps -> Bus -> Int -> Word16 -> IO ()
runDmaChannel ops bus ch expectedTiming = do
    let base = 0x040000B0 + fromIntegral (ch * 12)

    ctrl <- dmaRead16 ops (base + 10)
    let enabled = testBit ctrl 15
        timing  = (ctrl `shiftR` 12) .&. 0x3

    when (enabled && timing == expectedTiming) $ do
        curActive <- readIORef (dmaActiveCh bus)
        if ch >= curActive
            then modifyIORef' (dmaPendingMask bus) (`setBit` ch)
            else do
                writeIORef (dmaActiveCh bus) ch
                executeDmaTransfer ops bus ch base ctrl
                writeIORef (dmaActiveCh bus) curActive
                when (curActive == 4) $ drainPendingDmas ops bus

drainPendingDmas :: DmaMemOps -> Bus -> IO ()
drainPendingDmas ops bus = do
    mask <- readIORef (dmaPendingMask bus)
    when (mask /= 0) $ do
        let nextCh = if testBit mask 0 then 0
                     else if testBit mask 1 then 1
                     else if testBit mask 2 then 2
                     else 3
        writeIORef (dmaPendingMask bus) (clearBit mask nextCh)
        let base = 0x040000B0 + fromIntegral (nextCh * 12)
        ctrl <- dmaRead16 ops (base + 10)
        when (testBit ctrl 15) $ do
            writeIORef (dmaActiveCh bus) nextCh
            executeDmaTransfer ops bus nextCh base ctrl
            writeIORef (dmaActiveCh bus) 4
        drainPendingDmas ops bus

executeDmaTransfer :: DmaMemOps -> Bus -> Int -> Word32 -> Word16 -> IO ()
executeDmaTransfer ops bus ch base ctrl = do
        rawSrc <- dmaRead32 ops base
        rawDst <- dmaRead32 ops (base + 4)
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
                            v <- if (sAddr `shiftR` 24) < 2 then pure 0 else dmaRead32 ops sAddr
                            writeScalarW64 (busScalars bus) 20 . fromIntegral $ v
                            dmaWrite32 ops dAddr v
                        else do
                            v <- if (sAddr `shiftR` 24) < 2 then pure 0 else dmaRead16 ops sAddr
                            let v32 = (fromIntegral v .|. (fromIntegral v `shiftL` 16)) :: Word32
                            writeScalarW64 (busScalars bus) 20 . fromIntegral $ v32
                            dmaWrite16 ops dAddr v
                    dmaLoop (i + 1)
                        (fromIntegral (fromIntegral sAddr + sStep :: Int64))
                        (fromIntegral (fromIntegral dAddr + dStep :: Int64))
        when (cartSaveType bus == SaveEEPROM && (dst `shiftR` 24) == 0x0D && (sizeofByteArray (rom bus) <= 0x01000000 || (dst .&. 0x01FFFF00) == 0x01FFFF00)) $
            if count == 17 || count == 81 then writeIORef (eepromAddrBits bus) 14
            else when (count == 9 || count == 73) $ writeIORef (eepromAddrBits bus) 6
        dmaLoop 0 src dst

        let !nextSrc = fromIntegral (fromIntegral src + fromIntegral count * sStep :: Int64) :: Word32
            !nextDst = fromIntegral (fromIntegral dst + fromIntegral count * dStep :: Int64) :: Word32
        dmaWrite8Io ops base       (fromIntegral nextSrc)
        dmaWrite8Io ops (base + 1) (fromIntegral (nextSrc `shiftR` 8))
        dmaWrite8Io ops (base + 2) (fromIntegral (nextSrc `shiftR` 16))
        dmaWrite8Io ops (base + 3) (fromIntegral (nextSrc `shiftR` 24))
        when (dstAdj /= 3) $ do
            dmaWrite8Io ops (base + 4) (fromIntegral nextDst)
            dmaWrite8Io ops (base + 5) (fromIntegral (nextDst `shiftR` 8))
            dmaWrite8Io ops (base + 6) (fromIntegral (nextDst `shiftR` 16))
            dmaWrite8Io ops (base + 7) (fromIntegral (nextDst `shiftR` 24))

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
            dmaWrite8Io ops (base + 11)
                (fromIntegral ((ctrl `shiftR` 8) .&. 0x7F))
        when (testBit ctrl 14) $
            dmaRaiseIrq ops (8 + ch)
