{-# LANGUAGE BangPatterns, StrictData #-}

module CPU.SWI
    ( SwiCpuOps(..)
    , executeSwi
    ) where

import Control.Monad (forM_, when)
import Data.Bits ((.&.), (.|.), clearBit, complement, shiftL, shiftR, testBit)
import Data.Int (Int8, Int16, Int32, Int64)
import Data.IORef (writeIORef)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32)
import Memory.Bus
    ( Bus(..)
    , read8, read16, read32
    , write8, write16, write32
    , resetRam
    , writeScalarInt
    )

data SwiCpuOps = SwiCpuOps
    { swiGetReg       :: !(Int -> IO Word32)
    , swiSetReg       :: !(Int -> Word32 -> IO ())
    , swiGetCpsr      :: !(IO Word32)
    , swiWriteCpsr    :: !(Word32 -> IO ())
    , swiResetBanks   :: !(IO ())
    , swiShowHexWord  :: !(Word32 -> String)
    }

{-# NOINLINE executeSwi #-}
executeSwi :: SwiCpuOps -> Bus -> Word32 -> Word32 -> Word8 -> IO ()
executeSwi ops bus pc instrLen num = do
    let nextPc = pc + instrLen
    case num of
        -- SoftReset
        0x00 -> do
            bootFlag <- read8 bus 0x03007FFA
            MV.set (MV.slice 0x7E00 0x200 (iwram bus)) 0
            swiWriteCpsr ops 0x0000001F
            forM_ [0..12] $ \r -> swiSetReg ops r 0
            swiSetReg ops 13 0x03007F00
            swiSetReg ops 14 0
            swiResetBanks ops
            swiSetReg ops 15 (if bootFlag /= 0 then 0x02000000 else 0x08000000)

        -- RegisterRamReset
        0x01 -> do
            flags <- swiGetReg ops 0
            resetRam bus (fromIntegral flags)
            swiSetReg ops 15 nextPc

        -- Halt
        0x02 -> do
            writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1
            swiSetReg ops 15 nextPc

        -- IntrWait
        0x04 -> do
            discard <- swiGetReg ops 0
            mask <- fromIntegral <$> swiGetReg ops 1 :: IO Word16
            when (discard /= 0) $ do
                biosIf <- read16 bus 0x03007FF8
                write16 bus 0x03007FF8 (biosIf .&. complement mask)
                swiSetReg ops 0 0
            curBiosIf <- read16 bus 0x03007FF8
            if (curBiosIf .&. mask) /= 0
                then do
                    write16 bus 0x03007FF8 (curBiosIf .&. complement mask)
                    swiSetReg ops 15 nextPc
                else do
                    flags <- swiGetCpsr ops
                    swiWriteCpsr ops (clearBit flags 7)
                    write16 bus 0x04000208 1
                    writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1

        -- VBlankIntrWait
        0x05 -> do
            curBiosIf <- read16 bus 0x03007FF8
            if testBit curBiosIf 0
                then do
                    write16 bus 0x03007FF8 (clearBit curBiosIf 0)
                    swiSetReg ops 15 nextPc
                else do
                    flags <- swiGetCpsr ops
                    swiWriteCpsr ops (clearBit flags 7)
                    write16 bus 0x04000208 1
                    writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1

        -- Div
        0x06 -> do
            numerator <- fromIntegral <$> swiGetReg ops 0 :: IO Int32
            denominator <- fromIntegral <$> swiGetReg ops 1 :: IO Int32
            if denominator /= 0
                then do
                    let quotient = numerator `quot` denominator
                        remainder = numerator `rem` denominator
                    swiSetReg ops 0 (fromIntegral quotient)
                    swiSetReg ops 1 (fromIntegral remainder)
                    swiSetReg ops 3 (fromIntegral (abs quotient))
                else do
                    swiSetReg ops 0 0
                    swiSetReg ops 1 (fromIntegral numerator)
                    swiSetReg ops 3 0
            swiSetReg ops 15 nextPc

        -- DivArm
        0x07 -> do
            denominator <- fromIntegral <$> swiGetReg ops 0 :: IO Int32
            numerator <- fromIntegral <$> swiGetReg ops 1 :: IO Int32
            if denominator /= 0
                then do
                    let quotient = numerator `quot` denominator
                        remainder = numerator `rem` denominator
                    swiSetReg ops 0 (fromIntegral quotient)
                    swiSetReg ops 1 (fromIntegral remainder)
                    swiSetReg ops 3 (fromIntegral (abs quotient))
                else pure ()
            swiSetReg ops 15 nextPc

        -- Sqrt
        0x08 -> do
            value <- swiGetReg ops 0
            let root = floor (sqrt (fromIntegral value :: Double)) :: Word32
            swiSetReg ops 0 root
            swiSetReg ops 15 nextPc

        -- CpuSet
        0x0B -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            ctrl <- swiGetReg ops 2
            let count = ctrl .&. 0x1FFFFF
                fixedSrc = testBit ctrl 24
                is32Bit = testBit ctrl 26
                step = if is32Bit then 4 else 2
            when (count > 0) $
                forM_ [0 .. count - 1] $ \i -> do
                    let srcAddress = if fixedSrc then src else src + i * step
                        dstAddress = dst + i * step
                    if is32Bit
                        then read32 bus srcAddress >>= write32 bus dstAddress
                        else read16 bus srcAddress >>= write16 bus dstAddress
            swiSetReg ops 15 nextPc

        -- CpuFastSet
        0x0C -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            ctrl <- swiGetReg ops 2
            let count = (ctrl .&. 0x1FFFFF) .&. complement 7
                fixedSrc = testBit ctrl 24
            when (count > 0) $
                forM_ [0 .. count - 1] $ \i -> do
                    let srcAddress = if fixedSrc then src else src + i * 4
                        dstAddress = dst + i * 4
                    read32 bus srcAddress >>= write32 bus dstAddress
            swiSetReg ops 15 nextPc

        -- BgAffineSet
        0x0E -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            count <- swiGetReg ops 2
            when (count > 0) $
                forM_ [0 .. count - 1] $ \i -> do
                    let s = src + i * 20
                        d = dst + i * 16
                    origX <- fromIntegral <$> read32 bus s :: IO Int32
                    origY <- fromIntegral <$> read32 bus (s + 4) :: IO Int32
                    dispX <- fromIntegral <$> read16 bus (s + 8) :: IO Int16
                    dispY <- fromIntegral <$> read16 bus (s + 10) :: IO Int16
                    sxRaw <- fromIntegral <$> read16 bus (s + 12) :: IO Int16
                    syRaw <- fromIntegral <$> read16 bus (s + 14) :: IO Int16
                    theta <- read16 bus (s + 16)
                    let sx = fromIntegral sxRaw / 256.0 :: Double
                        sy = fromIntegral syRaw / 256.0 :: Double
                        radians = (fromIntegral theta / 65536.0) * 2.0 * pi
                        pa = round (sx * cos radians * 256.0) :: Int16
                        pb = round (negate sx * sin radians * 256.0) :: Int16
                        pcValue = round (sy * sin radians * 256.0) :: Int16
                        pd = round (sy * cos radians * 256.0) :: Int16
                        dx = fromIntegral dispX :: Int32
                        dy = fromIntegral dispY :: Int32
                        startX = origX - (fromIntegral pa * dx + fromIntegral pb * dy)
                        startY = origY - (fromIntegral pcValue * dx + fromIntegral pd * dy)
                    write16 bus d (fromIntegral pa)
                    write16 bus (d + 2) (fromIntegral pb)
                    write16 bus (d + 4) (fromIntegral pcValue)
                    write16 bus (d + 6) (fromIntegral pd)
                    write32 bus (d + 8) (fromIntegral startX)
                    write32 bus (d + 12) (fromIntegral startY)
            swiSetReg ops 15 nextPc

        -- ObjAffineSet
        0x0F -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            count <- swiGetReg ops 2
            stride <- swiGetReg ops 3
            when (count > 0) $
                forM_ [0 .. count - 1] $ \i -> do
                    let s = src + i * 8
                        d = dst + i * stride * 4
                    sxRaw <- fromIntegral <$> read16 bus s :: IO Int16
                    syRaw <- fromIntegral <$> read16 bus (s + 2) :: IO Int16
                    theta <- read16 bus (s + 4)
                    let sx = fromIntegral sxRaw / 256.0 :: Double
                        sy = fromIntegral syRaw / 256.0 :: Double
                        radians = (fromIntegral theta / 65536.0) * 2.0 * pi
                        pa = round (sx * cos radians * 256.0) :: Int16
                        pb = round (negate sx * sin radians * 256.0) :: Int16
                        pcValue = round (sy * sin radians * 256.0) :: Int16
                        pd = round (sy * cos radians * 256.0) :: Int16
                    write16 bus d (fromIntegral pa)
                    write16 bus (d + stride) (fromIntegral pb)
                    write16 bus (d + stride * 2) (fromIntegral pcValue)
                    write16 bus (d + stride * 3) (fromIntegral pd)
            swiSetReg ops 15 nextPc

        -- SoundBias
        0x19 -> do
            level <- swiGetReg ops 0
            let target = if level == 0 then 0x0000 else 0x0200 :: Word16
            write16 bus 0x04000088 target
            swiSetReg ops 15 nextPc

        -- ArcTan (0x09) & ArcTan2 (0x0A)
        0x09 -> do
            tanVal <- fromIntegral <$> swiGetReg ops 0 :: IO Int16
            let rad = atan (fromIntegral tanVal / 16384.0 :: Double)
                res = round ((rad / (2.0 * pi)) * 65536.0) :: Int16
            swiSetReg ops 0 (fromIntegral res)
            swiSetReg ops 15 nextPc

        0x0A -> do
            xVal <- fromIntegral <$> swiGetReg ops 0 :: IO Int16
            yVal <- fromIntegral <$> swiGetReg ops 1 :: IO Int16
            let rad = atan2 (fromIntegral yVal :: Double) (fromIntegral xVal :: Double)
                res = round ((rad / (2.0 * pi)) * 65536.0) :: Word16
            swiSetReg ops 0 (fromIntegral res)
            swiSetReg ops 15 nextPc

        -- MidiKey2Freq
        0x1F -> do
            waveAddr <- swiGetReg ops 0
            mk       <- swiGetReg ops 1
            fp       <- swiGetReg ops 2
            freq     <- read32 bus (waveAddr + 4)
            let semitones = ((fromIntegral mk - 180.0) + (fromIntegral fp / 256.0)) / 12.0 :: Double
                scaled    = (fromIntegral freq :: Double) * (2.0 ** semitones)
            swiSetReg ops 0 (truncate scaled :: Word32)
            swiSetReg ops 15 nextPc

        -- Stop (low power mode; wakes on Keypad/GamePak/Serial IRQ)
        0x03 -> do
            writeIORef (halted bus) True >> writeScalarInt (busScalars bus) 27 1
            swiSetReg ops 15 nextPc

        -- GetBiosChecksum
        0x0D -> do
            swiSetReg ops 0 0xBAAE187F
            swiSetReg ops 15 nextPc

        -- SoundDriverInit (0x1A) / SoundDriverMode (0x1B) / SoundDriverMain (0x1C) / SoundDriverVSync (0x1D) / SoundChannelClear (0x1E)
        0x1A -> do
            sa <- swiGetReg ops 0
            hleSoundDriverInit bus sa
            swiSetReg ops 15 nextPc

        0x1B -> do
            mode <- swiGetReg ops 0
            hleSoundDriverMode bus mode
            swiSetReg ops 15 nextPc

        0x1C -> do
            hleSoundDriverMain bus
            swiSetReg ops 15 nextPc

        0x1D -> do
            hleSoundDriverVSync bus
            swiSetReg ops 15 nextPc

        0x1E -> do
            hleSoundChannelClear bus
            swiSetReg ops 15 nextPc

        -- SoundWhatever0..5 (0x20..0x24)
        0x20 -> swiSetReg ops 15 nextPc
        0x21 -> swiSetReg ops 15 nextPc
        0x22 -> swiSetReg ops 15 nextPc
        0x23 -> swiSetReg ops 15 nextPc
        0x24 -> swiSetReg ops 15 nextPc

        -- MultiBoot (returns 1 = failure/no slave connected)
        0x25 -> do
            swiSetReg ops 0 1
            swiSetReg ops 15 nextPc

        -- HardReset
        0x26 -> do
            resetRam bus 0x1F
            swiWriteCpsr ops 0x0000001F
            swiSetReg ops 13 0x03007F00
            swiSetReg ops 14 0
            swiSetReg ops 15 0x08000000

        -- CustomHalt (writes r2 to HALTCNT 0x04000301)
        0x27 -> do
            val <- fromIntegral <$> swiGetReg ops 2 :: IO Word8
            write8 bus 0x04000301 val
            swiSetReg ops 15 nextPc

        -- SoundDriverVSyncOff (0x28) / SoundDriverVSyncOn (0x29) / SoundGetJumpList (0x2A)
        0x28 -> do
            hleSoundDriverVSyncOff bus
            swiSetReg ops 15 nextPc
        0x29 -> do
            hleSoundDriverVSyncOn bus
            swiSetReg ops 15 nextPc
        0x2A -> do
            dst <- swiGetReg ops 0
            when (dst /= 0) $
                forM_ [0 .. 35 :: Word32] $ \i ->
                    write32 bus (dst + i * 4) (0x00000100 + i * 8)
            swiSetReg ops 15 nextPc

        -- BitUnPack
        0x10 -> do
            src  <- swiGetReg ops 0
            dst  <- swiGetReg ops 1
            info <- swiGetReg ops 2
            srcLen   <- fromIntegral <$> read16 bus info :: IO Word32
            srcWidth <- fromIntegral <$> read8 bus (info + 2) :: IO Int
            dstWidth <- fromIntegral <$> read8 bus (info + 3) :: IO Int
            dataOffRaw <- read32 bus (info + 4)
            let dataOffset = dataOffRaw .&. 0x7FFFFFFF
                zeroFlag   = testBit dataOffRaw 31
                srcMask    = (1 `shiftL` srcWidth) - 1 :: Word32
                go sOff dAddr outWord outBits
                    | sOff >= srcLen = do
                        when (outBits > 0) $
                            write32 bus dAddr outWord
                    | otherwise = do
                        b <- fromIntegral <$> read8 bus (src + sOff) :: IO Word32
                        let stepBits bitPos dA wA oB
                                | bitPos >= 8 = go (sOff + 1) dA wA oB
                                | otherwise = do
                                    let unit = (b `shiftR` bitPos) .&. srcMask
                                        val  = if unit == 0 && not zeroFlag
                                               then 0
                                               else unit + dataOffset
                                        wA'  = wA .|. (val `shiftL` oB)
                                        oB'  = oB + dstWidth
                                    if oB' >= 32
                                        then do
                                            write32 bus dA wA'
                                            stepBits (bitPos + srcWidth) (dA + 4) 0 0
                                        else stepBits (bitPos + srcWidth) dA wA' oB'
                        stepBits 0 dAddr outWord outBits
            go 0 dst 0 0
            swiSetReg ops 15 nextPc

        -- LZ77UnCompWram / LZ77UnCompVram
        0x11 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            lz77Decompress bus src dst False
            swiSetReg ops 15 nextPc

        0x12 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            lz77Decompress bus src dst True
            swiSetReg ops 15 nextPc

        -- HuffUnComp
        0x13 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            huffDecompress bus src dst
            swiSetReg ops 15 nextPc

        -- RLUnCompWram / RLUnCompVram
        0x14 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            rlDecompress bus src dst False
            swiSetReg ops 15 nextPc

        0x15 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            rlDecompress bus src dst True
            swiSetReg ops 15 nextPc

        -- Diff8bitUnFilterWram / Diff8bitUnFilterVram / Diff16bitUnFilter
        0x16 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            diff8Unfilter bus src dst False
            swiSetReg ops 15 nextPc

        0x17 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            diff8Unfilter bus src dst True
            swiSetReg ops 15 nextPc

        0x18 -> do
            src <- swiGetReg ops 0
            dst <- swiGetReg ops 1
            diff16Unfilter bus src dst
            swiSetReg ops 15 nextPc

        n | n >= 0x80 && n <= 0xA3 ->
            swiSetReg ops 15 nextPc

        _ -> do
            putStrLn ("Unimplemented SWI 0x" <> swiShowHexWord ops (fromIntegral num) <> " at PC=0x" <> swiShowHexWord ops pc)
            swiSetReg ops 15 nextPc

lz77Decompress :: Bus -> Word32 -> Word32 -> Bool -> IO ()
lz77Decompress bus src0 dst0 _isVram16 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        endDst = dst0 + totalLen

        go :: Word32 -> Word32 -> Int -> Word8 -> IO ()
        go src dst bitsLeft flags
            | dst >= endDst = pure ()
            | bitsLeft == 0 = do
                newFlags <- read8 bus src
                go (src + 1) dst 8 newFlags
            | otherwise = do
                let bitIdx = bitsLeft - 1
                if not (testBit flags bitIdx)
                    then do
                        byte <- read8 bus src
                        writeLzByte dst byte
                        go (src + 1) (dst + 1) bitIdx flags
                    else do
                        b1 <- read8 bus src
                        b2 <- read8 bus (src + 1)
                        let copyLen = fromIntegral (b1 `shiftR` 4) + 3 :: Word32
                            displacement =
                                ((fromIntegral (b1 .&. 0x0F) `shiftL` 8)
                                    .|. fromIntegral b2) + 1 :: Word32
                            actual = min copyLen (endDst - dst)
                        forM_ [0 .. actual - 1] $ \i -> do
                            byte <- read8 bus (dst - displacement + i)
                            writeLzByte (dst + i) byte
                        go (src + 2) (dst + actual) bitIdx flags

        writeLzByte :: Word32 -> Word8 -> IO ()
        writeLzByte address byte
            | (address `shiftR` 24) == 0x06 = do
                let rawOffset = fromIntegral (address .&. 0x1FFFF)
                    offset =
                        if rawOffset >= 0x18000
                            then rawOffset - 0x8000
                            else rawOffset
                MV.unsafeWrite (vram bus) offset byte
            | otherwise = write8 bus address byte

    go (src0 + 4) dst0 0 0


writeDecompByte :: Bus -> Bool -> Word32 -> Word8 -> IO ()
writeDecompByte bus _isVram16 address byte
    | (address `shiftR` 24) == 0x06 = do
        let rawOffset = fromIntegral (address .&. 0x1FFFF)
            offset = if rawOffset >= 0x18000 then rawOffset - 0x8000 else rawOffset
        MV.unsafeWrite (vram bus) offset byte
    | otherwise = write8 bus address byte

rlDecompress :: Bus -> Word32 -> Word32 -> Bool -> IO ()
rlDecompress bus src0 dst0 isVram16 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        endDst   = dst0 + totalLen
        go src dst
            | dst >= endDst = pure ()
            | otherwise = do
                flag <- read8 bus src
                if testBit flag 7
                    then do
                        let runLen = min (fromIntegral (flag .&. 0x7F) + 3 :: Word32) (endDst - dst)
                        val <- read8 bus (src + 1)
                        forM_ [0 .. runLen - 1] $ \i ->
                            writeDecompByte bus isVram16 (dst + i) val
                        go (src + 2) (dst + runLen)
                    else do
                        let runLen = min (fromIntegral (flag .&. 0x7F) + 1 :: Word32) (endDst - dst)
                        forM_ [0 .. runLen - 1] $ \i -> do
                            val <- read8 bus (src + 1 + i)
                            writeDecompByte bus isVram16 (dst + i) val
                        go (src + 1 + runLen) (dst + runLen)
    go (src0 + 4) dst0

diff8Unfilter :: Bus -> Word32 -> Word32 -> Bool -> IO ()
diff8Unfilter bus src0 dst0 isVram16 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        go i acc
            | i >= totalLen = pure ()
            | otherwise = do
                d <- read8 bus (src0 + 4 + i)
                let next = acc + d
                writeDecompByte bus isVram16 (dst0 + i) next
                go (i + 1) next
    when (totalLen > 0) $ do
        first <- read8 bus (src0 + 4)
        writeDecompByte bus isVram16 dst0 first
        go 1 first

diff16Unfilter :: Bus -> Word32 -> Word32 -> IO ()
diff16Unfilter bus src0 dst0 = do
    header <- read32 bus src0
    let totalLen = header `shiftR` 8
        go off acc
            | off >= totalLen = pure ()
            | otherwise = do
                d <- read16 bus (src0 + 4 + off)
                let next = acc + d
                write16 bus (dst0 + off) next
                go (off + 2) next
    when (totalLen >= 2) $ do
        first <- read16 bus (src0 + 4)
        write16 bus dst0 first
        go 2 first

huffDecompress :: Bus -> Word32 -> Word32 -> IO ()
huffDecompress bus src0 dst0 = do
    header <- read32 bus src0
    let bitSize  = fromIntegral (header .&. 0x0F) :: Int
        totalLen = header `shiftR` 8
        endDst   = dst0 + totalLen
    treeLenByte <- read8 bus (src0 + 4)
    let treeSize = (fromIntegral treeLenByte + 1) * 2 :: Word32
        rootAddr = src0 + 5
        dataStart = src0 + 4 + treeSize

        emitByte :: Word32 -> Word32 -> Int -> Word8 -> IO (Word32, Word32, Int)
        emitByte dst wordAcc byteCnt b = do
            let nextWord = wordAcc .|. (fromIntegral b `shiftL` (byteCnt * 8))
                nextCnt  = byteCnt + 1
            if nextCnt == 4
                then do
                    write32 bus dst nextWord
                    pure (dst + 4, 0, 0)
                else pure (dst, nextWord, nextCnt)

        go :: Word32 -> Int -> Word32 -> Word32 -> Word32 -> Word32 -> Int -> Maybe Word8 -> IO ()
        go dataPtr bitPos curWord nodeAddr dst wordAcc byteCnt halfNib
            | dst >= endDst = pure ()
            | bitPos < 0 = do
                w <- read32 bus dataPtr
                go (dataPtr + 4) 31 w nodeAddr dst wordAcc byteCnt halfNib
            | otherwise = do
                nodeByte <- read8 bus nodeAddr
                let branchRight = testBit curWord bitPos
                    isLeaf = if branchRight then testBit nodeByte 6 else testBit nodeByte 7
                    offset = fromIntegral (nodeByte .&. 0x3F) :: Word32
                    childAddr = (nodeAddr .&. complement 1) + 2 + offset * 2 + (if branchRight then 1 else 0)
                if not isLeaf
                    then go dataPtr (bitPos - 1) curWord childAddr dst wordAcc byteCnt halfNib
                    else do
                        leafVal <- read8 bus childAddr
                        if bitSize == 8
                            then do
                                (dst1, w1, c1) <- emitByte dst wordAcc byteCnt leafVal
                                go dataPtr (bitPos - 1) curWord rootAddr dst1 w1 c1 Nothing
                            else case halfNib of
                                Nothing ->
                                    go dataPtr (bitPos - 1) curWord rootAddr dst wordAcc byteCnt (Just (leafVal .&. 0x0F))
                                Just lo -> do
                                    let packed = lo .|. ((leafVal .&. 0x0F) `shiftL` 4)
                                    (dst1, w1, c1) <- emitByte dst wordAcc byteCnt packed
                                    go dataPtr (bitPos - 1) curWord rootAddr dst1 w1 c1 Nothing

    when (totalLen > 0) $ do
        w0 <- read32 bus dataStart
        go (dataStart + 4) 31 w0 rootAddr dst0 0 0 Nothing



-- ============================================================================
-- HLE GBA BIOS MusicPlayer2000 (M4A) Sound Driver (SWI 0x1A..0x1E, 0x28..0x29)
-- ============================================================================

pcmSamplesTable :: [Int]
pcmSamplesTable = [96, 132, 176, 224, 264, 304, 352, 448, 528, 608, 672, 704]

hleSoundDriverInit :: Bus -> Word32 -> IO ()
hleSoundDriverInit bus sa = do
    write32 bus 0x03007FF0 sa
    forM_ [0, 4 .. 0x34C :: Word32] $ \off ->
        write32 bus (sa + off) 0
    write8  bus (sa + 0x06) 8
    write8  bus (sa + 0x07) 15
    write8  bus (sa + 0x0B) 1
    write16 bus 0x04000084 0x008F
    write16 bus 0x04000082 0x9A0E
    write16 bus 0x04000088 0x0200
    let pcmBuf = sa + 0x350
    write32 bus 0x040000BC pcmBuf
    write32 bus 0x040000C0 0x040000A0
    write32 bus 0x040000C8 (pcmBuf + 0x630)
    write32 bus 0x040000CC 0x040000A4
    hleSoundDriverMode bus 0x00040000
    write32 bus sa 0x68736D53

hleSoundDriverMode :: Bus -> Word32 -> IO ()
hleSoundDriverMode bus mode = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        let reverb   = fromIntegral (mode .&. 0x7F) :: Word8
            revOn    = testBit mode 7
            maxCh    = fromIntegral ((mode `shiftR` 8) .&. 0x0F) :: Word8
            mVol     = fromIntegral ((mode `shiftR` 12) .&. 0x0F) :: Word8
            freqCode = fromIntegral ((mode `shiftR` 16) .&. 0x0F) :: Int
            dacBits  = fromIntegral ((mode `shiftR` 20) .&. 0x0F) :: Word8
        write8 bus (sa + 0x05) (if revOn then reverb .|. 0x80 else reverb)
        when (maxCh > 0 && maxCh <= 12) $ write8 bus (sa + 0x06) maxCh
        when (mVol > 0) $ write8 bus (sa + 0x07) mVol
        when (dacBits > 0) $ do
            bias <- read16 bus 0x04000088
            let resBits = (fromIntegral (dacBits - 8) .&. 3) `shiftL` 14
            write16 bus 0x04000088 ((bias .&. 0x3FFF) .|. resBits)
        when (freqCode >= 1 && freqCode <= 12) $ do
            let samplesPerVb = pcmSamplesTable !! (freqCode - 1)
                dmaPeriod    = max 1 (0x630 `div` samplesPerVb)
                pcmFreq      = (597275 * samplesPerVb + 5000) `div` 10000
                divFreq      = (16777216 `div` max 1 pcmFreq + 1) `shiftR` 1
                timerReload  = fromIntegral (65536 - divFreq) :: Word16
            write8  bus (sa + 0x08) (fromIntegral freqCode)
            write8  bus (sa + 0x0B) (fromIntegral dmaPeriod)
            write32 bus (sa + 0x10) (fromIntegral samplesPerVb)
            write32 bus (sa + 0x14) (fromIntegral pcmFreq)
            write32 bus (sa + 0x18) (fromIntegral divFreq)
            write16 bus 0x04000102 0x0000
            write16 bus 0x04000100 timerReload
            write16 bus 0x04000102 0x0080

hleSoundDriverVSyncOff :: Bus -> IO ()
hleSoundDriverVSyncOff bus = do
    c1 <- read16 bus 0x040000C6
    c2 <- read16 bus 0x040000D2
    write16 bus 0x040000C6 (clearBit c1 15)
    write16 bus 0x040000D2 (clearBit c2 15)

hleSoundDriverVSyncOn :: Bus -> IO ()
hleSoundDriverVSyncOn bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        period <- read8 bus (sa + 0x0B)
        write8 bus (sa + 0x04) (max 1 period)
        hleSoundDriverVSync bus

hleSoundDriverVSync :: Bus -> IO ()
hleSoundDriverVSync bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        ident <- read32 bus sa
        when (ident == 0x68736D53) $ do
            cnt    <- read8 bus (sa + 0x04)
            period <- max 1 <$> read8 bus (sa + 0x0B)
            let nextCnt = cnt + 1
            if nextCnt < period
                then write8 bus (sa + 0x04) nextCnt
                else do
                    write8 bus (sa + 0x04) 0
                    let pcmBuf = sa + 0x350
                    write16 bus 0x040000C6 0x0400
                    write16 bus 0x040000D2 0x0400
                    scH <- read16 bus 0x04000082
                    write16 bus 0x04000082 (scH .|. 0x8800)
                    write32 bus 0x040000BC pcmBuf
                    write32 bus 0x040000C0 0x040000A0
                    write16 bus 0x040000C4 4
                    write16 bus 0x040000C6 0xB600
                    write32 bus 0x040000C8 (pcmBuf + 0x630)
                    write32 bus 0x040000CC 0x040000A4
                    write16 bus 0x040000D0 4
                    write16 bus 0x040000D2 0xB600

hleSoundChannelClear :: Bus -> IO ()
hleSoundChannelClear bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        maxCh <- fromIntegral <$> read8 bus (sa + 0x06) :: IO Int
        forM_ [0 .. min 11 (maxCh - 1)] $ \i -> do
            let chAddr = sa + 0x50 + fromIntegral (i * 0x40)
            write8 bus chAddr 0
        let pcmBuf = sa + 0x350
        forM_ [0, 4 .. 0xC5C :: Word32] $ \off ->
            write32 bus (pcmBuf + off) 0

hleSoundDriverMain :: Bus -> IO ()
hleSoundDriverMain bus = do
    sa <- read32 bus 0x03007FF0
    when (sa /= 0) $ do
        ident <- read32 bus sa
        when (ident == 0x68736D53) $ do
            write32 bus sa (ident + 1)
            samplesPerVb <- fromIntegral <$> read32 bus (sa + 0x10) :: IO Int
            pcmFreq      <- fromIntegral <$> read32 bus (sa + 0x14) :: IO Int
            dmaCnt       <- fromIntegral <$> read8 bus (sa + 0x04) :: IO Int
            maxCh        <- fromIntegral <$> read8 bus (sa + 0x06) :: IO Int
            masterVol    <- fromIntegral <$> read8 bus (sa + 0x07) :: IO Int
            revRaw       <- read8 bus (sa + 0x05)
            let revAmt   = fromIntegral (revRaw .&. 0x7F) :: Int
                bufOff   = fromIntegral (dmaCnt * samplesPerVb) :: Word32
                rightDst = sa + 0x350 + bufOff
                leftDst  = sa + 0x350 + 0x630 + bufOff

            when (samplesPerVb > 0 && samplesPerVb <= 0x630) $ do
                let mixL = MV.slice 0 samplesPerVb (hleMixL bus)
                    mixR = MV.slice 0 samplesPerVb (hleMixR bus)
                MV.set mixL 0
                MV.set mixR 0

                when (revAmt > 0) $
                    forM_ [0 .. samplesPerVb - 1] $ \i -> do
                        oldR <- fromIntegral <$> (fromIntegral <$> read8 bus (rightDst + fromIntegral i) :: IO Int8) :: IO Int32
                        oldL <- fromIntegral <$> (fromIntegral <$> read8 bus (leftDst + fromIntegral i) :: IO Int8) :: IO Int32
                        let avg = ((oldR + oldL) * fromIntegral revAmt) `shiftR` 8
                        MV.unsafeWrite mixR i avg
                        MV.unsafeWrite mixL i avg

                forM_ [0 .. min 11 (maxCh - 1)] $ \chIdx -> do
                    let ch = sa + 0x50 + fromIntegral (chIdx * 0x40)
                    st <- read8 bus ch
                    when ((st .&. 0xC7) /= 0) $ do
                        chType  <- read8 bus (ch + 0x01)
                        rVol    <- fromIntegral <$> read8 bus (ch + 0x02) :: IO Int
                        lVol    <- fromIntegral <$> read8 bus (ch + 0x03) :: IO Int
                        att     <- fromIntegral <$> read8 bus (ch + 0x04) :: IO Int
                        dec     <- fromIntegral <$> read8 bus (ch + 0x05) :: IO Int
                        sus     <- fromIntegral <$> read8 bus (ch + 0x06) :: IO Int
                        rel     <- fromIntegral <$> read8 bus (ch + 0x07) :: IO Int
                        envVol0 <- fromIntegral <$> read8 bus (ch + 0x09) :: IO Int
                        wavAddr <- read32 bus (ch + 0x28)

                        let (st1, envVol1)
                                | testBit st 6 =
                                    let v' = (envVol0 * rel) `shiftR` 8
                                    in if v' <= 1 then (0, 0) else (st, v')
                                | testBit st 7 =
                                    let v' = min 255 (envVol0 + att)
                                    in if v' >= 255
                                        then ((st .&. complement 0x83) .|. 0x02, 255)
                                        else ((st .&. complement 0x83) .|. 0x03, v')
                                | (st .&. 0x03) == 0x02 =
                                    let v' = (envVol0 * dec) `shiftR` 8
                                    in if v' <= sus
                                        then ((st .&. complement 0x03) .|. 0x01, sus)
                                        else (st, v')
                                | (st .&. 0x03) == 0x01 =
                                    (st, envVol0)
                                | otherwise =
                                    let v' = (envVol0 * rel) `shiftR` 8
                                    in if v' <= 1 then (0, 0) else (st, v')

                        if st1 == 0 || wavAddr == 0
                            then write8 bus ch 0
                            else do
                                let amp   = (envVol1 * (masterVol + 1)) `shiftR` 4
                                    gainR = fromIntegral ((amp * rVol) `shiftR` 8) :: Int32
                                    gainL = fromIntegral ((amp * lVol) `shiftR` 8) :: Int32
                                write8 bus ch st1
                                write8 bus (ch + 0x09) (fromIntegral envVol1)
                                write8 bus (ch + 0x0A) (fromIntegral gainR)
                                write8 bus (ch + 0x0B) (fromIntegral gainL)

                                count0 <- read32 bus (ch + 0x1C)
                                fw0    <- read32 bus (ch + 0x20)
                                freq   <- read32 bus (ch + 0x24)
                                curPtr <- read32 bus (ch + 0x2C)

                                wavType   <- read8 bus wavAddr
                                loopFlag  <- read8 bus (wavAddr + 0x03)
                                loopStart <- read32 bus (wavAddr + 0x08)
                                wavSize   <- read32 bus (wavAddr + 0x0C)
                                let dataStart = wavAddr + 0x10
                                    dataEnd   = dataStart + wavSize
                                    isLooped  = testBit loopFlag 6 || testBit st1 4
                                    fixedRate = testBit chType 3 || testBit wavType 3
                                    fw :: Word32
                                    fw
                                        | fixedRate = 0x00800000
                                        | pcmFreq > 0 =
                                            fromIntegral (((fromIntegral freq :: Int64) `shiftL` 23) `div` fromIntegral pcmFreq)
                                        | otherwise = fw0

                                write32 bus (ch + 0x20) fw

                                let initPtr = if curPtr < dataStart || curPtr >= dataEnd then dataStart else curPtr
                                    loopTarget = dataStart + loopStart

                                    mixLoop !i !ptr !cnt
                                        | i >= samplesPerVb = pure (ptr, cnt, True)
                                        | ptr >= dataEnd =
                                            if isLooped && loopStart < wavSize
                                                then mixLoop i loopTarget cnt
                                                else pure (ptr, cnt, False)
                                        | otherwise = do
                                            rawS <- fromIntegral <$> (fromIntegral <$> read8 bus ptr :: IO Int8) :: IO Int32
                                            curR <- MV.unsafeRead mixR i
                                            curL <- MV.unsafeRead mixL i
                                            MV.unsafeWrite mixR i (curR + ((rawS * gainR) `shiftR` 8))
                                            MV.unsafeWrite mixL i (curL + ((rawS * gainL) `shiftR` 8))
                                            let !nextCnt = cnt + fw
                                                !adv     = nextCnt `shiftR` 23
                                                !remCnt  = nextCnt .&. 0x007FFFFF
                                            mixLoop (i + 1) (ptr + adv) remCnt

                                (endPtr, endCnt, alive) <- mixLoop 0 initPtr (count0 .&. 0x007FFFFF)
                                if alive
                                    then do
                                        write32 bus (ch + 0x1C) endCnt
                                        write32 bus (ch + 0x2C) endPtr
                                    else write8 bus ch 0

                let clamp8 x = fromIntegral (max (-128) (min 127 x) :: Int32) :: Word8
                forM_ [0 .. samplesPerVb - 1] $ \i -> do
                    rVal <- MV.unsafeRead mixR i
                    lVal <- MV.unsafeRead mixL i
                    write8 bus (rightDst + fromIntegral i) (clamp8 rVal)
                    write8 bus (leftDst  + fromIntegral i) (clamp8 lVal)

            write32 bus sa ident
