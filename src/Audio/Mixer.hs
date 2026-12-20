{-# LANGUAGE BangPatterns, RecordWildCards, StrictData, UnboxedTuples #-}

module Audio.Mixer
    ( onTimerAudioOverflow
    , stepPsgEnvelopes
    , stepAudioMixer
    ) where

import Control.Monad (when)
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR, testBit, xor)
import Data.Int (Int8, Int16, Int32)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word16, Word32)
import Memory.Types

writeIORef' :: IORef a -> a -> IO ()
writeIORef' ref !val = writeIORef ref val

rdIo16 :: Bus -> Int -> IO Word16
rdIo16 Bus{..} off = rdByteArr16 ioRegs off

onTimerAudioOverflow :: (Int -> Word32 -> IO ()) -> Bus -> Int -> IO ()
onTimerAudioOverflow refillFifo bus@Bus{..} timerIdx = do
    sndCntH <- rdIo16 bus 0x82

    let timerA = if testBit sndCntH 10 then 1 else 0
        timerB = if testBit sndCntH 14 then 1 else 0

        consumeFifo buf headSlot cntSlot latchSlot _histVec dst = do
            cnt <- readSlotInt bus cntSlot
            if cnt > 0
                then do
                    hd <- readSlotInt bus headSlot
                    s  <- MV.unsafeRead buf hd
                    writeSlotInt bus latchSlot (fromIntegral s)
                    writeSlotInt bus headSlot ((hd + 1) .&. 31)
                    let !cnt' = cnt - 1
                    writeSlotInt bus cntSlot cnt'
                    when (cnt' <= 4) $
                        refillFifo (if dst == 0x040000A0 then 1 else 2) dst
                else do
                    refillFifo (if dst == 0x040000A0 then 1 else 2) dst
                    cnt2 <- readSlotInt bus cntSlot
                    if cnt2 > 0
                        then do
                            hd <- readSlotInt bus headSlot
                            s  <- MV.unsafeRead buf hd
                            writeSlotInt bus latchSlot (fromIntegral s)
                            writeSlotInt bus headSlot ((hd + 1) .&. 31)
                            writeSlotInt bus cntSlot (cnt2 - 1)
                        else writeSlotInt bus latchSlot 0

    when (timerA == timerIdx) $
        consumeFifo fifoABuf slotFifoAHead slotFifoACount slotLatchA dsHistA 0x040000A0

    when (timerB == timerIdx) $
        consumeFifo fifoBBuf slotFifoBHead slotFifoBCount slotLatchB dsHistB 0x040000A4

stepPsgEnvelopes :: Bus -> Word32 -> IO ()
stepPsgEnvelopes bus@Bus{..} cycles = do
    lSub <- fromIntegral <$> readScalarW64 busScalars 24 :: IO Word32
    let lTotal = lSub + cycles
    writeScalarW64 busScalars 24 (fromIntegral (lTotal `mod` 65536))
    when (lTotal >= 65536) $ do
        s1CntX <- rdIo16 bus 0x64
        s2CntH <- rdIo16 bus 0x6C
        s3CntX <- rdIo16 bus 0x74
        s4CntH <- rdIo16 bus 0x7C
        let tickLen reg lenRef envRef actIdx =
                when (testBit reg 14) $ do
                    l <- readIORef lenRef
                    if l > 1
                        then writeIORef' lenRef (l - 1)
                        else writeIORef' lenRef 0 >> writeIORef' envRef 0 >> MV.unsafeWrite hleLastWav actIdx 0
        tickLen s1CntX psgLen1 psgEnv1 4
        tickLen s2CntH psgLen2 psgEnv2 5
        tickLen s4CntH psgLen4 psgEnv4 6
        when (testBit s3CntX 14) $ do
            l3 <- readIORef psgLen3
            writeIORef' psgLen3 (if l3 > 1 then l3 - 1 else 0)

    -- 128 Hz Sweep clock (131,072 cycles) for Channel 1
    swSub <- fromIntegral <$> readScalarW64 busScalars 25 :: IO Word32
    let swTotal = swSub + cycles
    writeScalarW64 busScalars 25 (fromIntegral (swTotal `mod` 131072))
    when (swTotal >= 131072) $ do
        s1CntL <- rdIo16 bus 0x60
        s1CntX <- rdIo16 bus 0x64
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
                        then writeIORef' psgEnv1 0 >> MV.unsafeWrite hleLastWav 4 0
                        else when (newFreq >= 0) $ do
                            let nextX = (s1CntX .&. complement 0x7FF) .|. (fromIntegral newFreq .&. 0x7FF)
                            MV.unsafeWrite ioRegs 0x64 (fromIntegral nextX)
                            MV.unsafeWrite ioRegs 0x65 (fromIntegral (nextX `shiftR` 8))
                            let next2 = if swNeg then newFreq - (newFreq `shiftR` swShift) else newFreq + (newFreq `shiftR` swShift)
                            when (not swNeg && next2 > 2047) $
                                writeIORef' psgEnv1 0 >> MV.unsafeWrite hleLastWav 4 0
                else MV.unsafeWrite hleLastWav 3 (swCnt + 1)

    sub <- fromIntegral <$> readScalarW64 busScalars 26 :: IO Word32
    let total = sub + cycles
    writeScalarW64 busScalars 26 (fromIntegral (total `mod` 262144))
    when (total >= 262144) $ do
        s1CntH <- rdIo16 bus 0x62
        s2CntL <- rdIo16 bus 0x68
        s4CntL <- rdIo16 bus 0x78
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

data HaasState = HaasState
    !Double !Double !Double !Double !Double !Int
    !Double !Double !Double !Double

data HaasOut = HaasOut !Float !Float !HaasState

data GbaSampleOut = GbaSampleOut !Double !Double !Double !Double !Double !Double !Word16 !Double !Double !Double !Double !Double !Double !Double

-- | Stage 2: Haas cochlear spatial postprocessing applied cleanly on top of raw GBA stereo (dryL, dryR).
{-# INLINE applyHaasCochlear #-}
applyHaasCochlear :: MV.IOVector Double -> MV.IOVector Double -> Double -> Double -> HaasState -> IO HaasOut
applyHaasCochlear xfeedBufL xfeedBufR !dryL !dryR (HaasState !prevInL !prevInR !dcOutL !dcOutR !lp1L !xfIdx !envFastL !envSlowL !envFastR !envSlowR) = do
    let !noDcL    = dryL - prevInL + 0.999 * dcOutL
        !noDcR    = dryR - prevInR + 0.999 * dcOutR
        !bassMono = lp1L + 0.021 * (0.5 * (noDcL + noDcR) - lp1L)
        !highL    = noDcL - bassMono
        !highR    = noDcR - bassMono
        !haasIdx  = (xfIdx - 26) .&. 31

    !haasDelL <- MV.unsafeRead xfeedBufL haasIdx
    !haasDelR <- MV.unsafeRead xfeedBufR haasIdx
    MV.unsafeWrite xfeedBufL xfIdx highL
    MV.unsafeWrite xfeedBufR xfIdx highR

    let softClip x
            | x >  0.88 = let !y = (x - 0.88) / 0.12 in  0.88 + 0.12 * (y / (1.0 + y))
            | x < -0.88 = let !y = (-x - 0.88) / 0.12 in -0.88 - 0.12 * (y / (1.0 + y))
            | otherwise = x

        !fusedL  = bassMono + highL + 0.24 * haasDelR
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
    pure (HaasOut sL sR (HaasState dryL dryR noDcL noDcR bassMono ((xfIdx + 1) .&. 31) fastL' slowL' fastR' slowR'))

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
        sndCntX <- rdIo16 bus 0x84

        if not (testBit sndCntX 7)
            then writeSlotInt bus slotAudioBufLen 0
            else do
                sndCntL <- rdIo16 bus 0x80
                sndCntH <- rdIo16 bus 0x82

                s1CntH <- rdIo16 bus 0x62
                s1CntX <- rdIo16 bus 0x64
                s2CntL <- rdIo16 bus 0x68
                s2CntH <- rdIo16 bus 0x6C
                s3CntL <- rdIo16 bus 0x70
                s3CntH <- rdIo16 bus 0x72
                s3CntX <- rdIo16 bus 0x74
                s4CntH <- rdIo16 bus 0x7C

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
                    ch3Dim64 = testBit s3CntL 5
                    vol3Code = (s3CntH `shiftR` 13) .&. 0x7
                    rate3    = fromIntegral (s3CntX .&. 0x7FF) :: Double
                    freq3    = if rate3 < 2048 then (if ch3Dim64 then 32768.0 else 65536.0) / (2048.0 - rate3) else 0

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

                rawA0     <- (fromIntegral <$> readSlotInt bus slotLatchA) :: IO Int8
                rawB0     <- (fromIntegral <$> readSlotInt bus slotLatchB) :: IO Int8
                psgLpL0   <- MV.unsafeRead dsHistA 6
                psgLpR0   <- MV.unsafeRead dsHistB 6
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

                let !inA       = fromIntegral rawA0 / 128.0 :: Double
                    !inB       = fromIntegral rawB0 / 128.0 :: Double
                    !dp3       = freq3 / sampleRate
                    !dp4       = freq4 / sampleRate
                    !playBank  = if testBit s3CntL 6 then 1 else 0
                    !volScale3 = if vol3Code >= 4
                        then 0.75
                        else case vol3Code of
                            1 -> 1.0
                            2 -> 0.5
                            3 -> 0.25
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

                    -- Stage 1: Hardware-accurate GBA sample synthesis (mGBA reference stage)
                    synthesizeGbaSample !p1 !p2 !p3 !p4 !lfsr !psgLpL !psgLpR !s1A !s2A !s1B !s2B !prevC3 = do
                        let !(# p1w, c1 #) = evalSquare8x p1 freq1 duty1 vol1
                            !(# p2w, c2 #) = evalSquare8x p2 freq2 duty2 vol2
                            !p3' = p3 + dp3
                            !p3w = if p3' >= 1.0 then p3' - 1.0 else p3'

                        c3 <- if ch3Active
                            then do
                                let !steps = if ch3Dim64 then 64 else 32
                                    !mask  = steps - 1
                                    !pos   = p3w * fromIntegral steps
                                    !ipos  = floor pos :: Int
                                    !idx0  = ipos .&. mask
                                    !idx1  = (idx0 + 1) .&. mask
                                    !frac  = pos - fromIntegral ipos
                                    readNib i = do
                                        let !bank = if ch3Dim64 then ((playBank + (i `shiftR` 5)) .&. 1) else playBank
                                            !off  = (i .&. 31) `shiftR` 1
                                        wb <- MV.unsafeRead waveRam (bank * 16 + off)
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

                        let !(# p4w, lfsr', c4 #) =
                                if vol4 > 0 && dp4 > 0
                                    then
                                        let !invDp = 1.0 / dp4
                                            bitVal !x = if not (testBit x 0) then 1.0 else -1.0
                                            integrate !remPhase !curLfsr !acc
                                                | remPhase >= 1.0 =
                                                    let !nxt = noiseStep curLfsr
                                                    in integrate (remPhase - 1.0) nxt (acc + bitVal curLfsr * invDp)
                                                | otherwise =
                                                    (# remPhase, curLfsr, (acc + bitVal curLfsr * remPhase * invDp) * (vol4 / 15.0) #)
                                        in if p4 + dp4 < 1.0
                                            then (# p4 + dp4, lfsr, bitVal lfsr * (vol4 / 15.0) #)
                                            else
                                                let !firstDur = (1.0 - p4) * invDp
                                                    !nxt0     = noiseStep lfsr
                                                in integrate (p4 + dp4 - 1.0) nxt0 (bitVal lfsr * firstDur)
                                    else (# p4, lfsr, 0.0 #)

                            !f1A = s1A + 0.52 * (inA - s1A)
                            !la  = s2A + 0.52 * (f1A - s2A)
                            !f1B = s1B + 0.52 * (inB - s1B)
                            !lb  = s2B + 0.52 * (f1B - s2B)

                            !rawPsgL = masterL * psgGain *
                                ( (if en1L then c1 else 0)
                                + (if en2L then c2 else 0)
                                + (if en3L then c3 else 0)
                                + (if en4L then c4 else 0) ) * 0.22

                            !rawPsgR = masterR * psgGain *
                                ( (if en1R then c1 else 0)
                                + (if en2R then c2 else 0)
                                + (if en3R then c3 else 0)
                                + (if en4R then c4 else 0) ) * 0.22

                            !psgL = psgLpL + 0.35 * (rawPsgL - psgLpL)
                            !psgR = psgLpR + 0.35 * (rawPsgR - psgLpR)

                            !pcmA = la * gainA
                            !pcmB = lb * gainB

                            !dryL = psgL + (if enAL then pcmA else 0) + (if enBL then pcmB else 0)
                            !dryR = psgR + (if enAR then pcmA else 0) + (if enBR then pcmB else 0)
                        pure (GbaSampleOut dryL dryR p1w p2w p3w p4w lfsr' psgL psgR f1A la f1B lb c3)

                    genOneSample
                        :: Int -> Word32
                        -> Double -> Double -> Double -> Double -> Word16
                        -> Double -> Double -> Double -> Double -> Double -> Double -> Double
                        -> Double -> Double -> Double -> Double -> Double -> Int
                        -> Double -> Double -> Double -> Double
                        -> IO Int
                    genOneSample !idx 0 !p1 !p2 !p3 !p4 !lfsr !psgLpL !psgLpR !s1A !s2A !s1B !s2B !prevC3 !prevInL !prevInR !dcOutL !dcOutR !lp1L !xfIdx !envFastL !envSlowL !envFastR !envSlowR = do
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
                        MV.unsafeWrite dsHistA 6 psgLpL
                        MV.unsafeWrite dsHistB 6 psgLpR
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
                    genOneSample !idx n !p1 !p2 !p3 !p4 !lfsr !psgLpL !psgLpR !s1A !s2A !s1B !s2B !prevC3 !prevInL !prevInR !dcOutL !dcOutR !lp1L !xfIdx !envFastL !envSlowL !envFastR !envSlowR = do
                        GbaSampleOut dryL dryR p1w p2w p3w p4w lfsr' psgL psgR f1A la f1B lb c3 <-
                            synthesizeGbaSample p1 p2 p3 p4 lfsr psgLpL psgLpR s1A s2A s1B s2B prevC3
                        HaasOut sL sR (HaasState prevInL' prevInR' dcOutL' dcOutR' lp1L' xfIdx' fastL' slowL' fastR' slowR') <-
                            applyHaasCochlear xfeedBufL xfeedBufR dryL dryR (HaasState prevInL prevInR dcOutL dcOutR lp1L xfIdx envFastL envSlowL envFastR envSlowR)

                        if idx + 1 < 8192
                            then do
                                let !rawL16 = round (max (-1.0) (min 1.0 dryL) * 32767.0) :: Int16
                                    !rawR16 = round (max (-1.0) (min 1.0 dryR) * 32767.0) :: Int16
                                SMV.unsafeWrite rawAudioBuf idx rawL16
                                SMV.unsafeWrite rawAudioBuf (idx + 1) rawR16
                                SMV.unsafeWrite audioBuf idx sL
                                SMV.unsafeWrite audioBuf (idx + 1) sR
                                genOneSample (idx + 2) (n - 1) p1w p2w p3w p4w lfsr' psgL psgR f1A la f1B lb c3 prevInL' prevInR' dcOutL' dcOutR' lp1L' xfIdx' fastL' slowL' fastR' slowR'
                            else genOneSample idx 0 p1w p2w p3w p4w lfsr' psgL psgR f1A la f1B lb c3 prevInL' prevInR' dcOutL' dcOutR' lp1L' xfIdx' fastL' slowL' fastR' slowR'

                prevLen <- readSlotInt bus slotAudioBufLen
                nextLen <- genOneSample prevLen samples p10 p20 p30 p40 lfsr0 psgLpL0 psgLpR0 s1A0 s2A0 s1B0 s2B0 prevC30 prevInL0 prevInR0 dcOutL0 dcOutR0 lp1L0 xfIdx0 envFastL0 envSlowL0 envFastR0 envSlowR0
                writeSlotInt bus slotAudioBufLen nextLen
