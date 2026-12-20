{-# LANGUAGE StrictData, UnboxedTuples, BangPatterns #-}

{-# LANGUAGE RecordWildCards #-}

module PPU.Render
    ( RenderBuffers(..)
    , newRenderBuffers
    , renderScanline
    , renderScanlineRange
    ) where

import Control.Monad (when)
import Data.Bits ((.&.), (.|.), complement, shiftL, shiftR, testBit)
import Data.Foldable (forM_)
import Data.Int (Int16, Int32)
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Vector.Unboxed.Mutable (IOVector)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32, Word64)
import Memory.Bus (Bus(..), slotBg2RefX, slotBg2RefY, slotBg3RefX, slotBg3RefY, readSlotI32, readScalarW64, rdByteArr16, rdByteArr32)
import qualified Data.Vector.Unboxed as UV


data RenderBuffers = RenderBuffers
    { rbBgPacked  :: {-# UNPACK #-} !(IOVector Word32)
    , rbBgCache   :: {-# UNPACK #-} !(IOVector Word32)
    , rbBgLineSig :: {-# UNPACK #-} !(IOVector Word64)
    , rbObjColor  :: {-# UNPACK #-} !(IOVector Word16)
    , rbObjPrio   :: {-# UNPACK #-} !(IOVector Word8)
    , rbObjSemi   :: {-# UNPACK #-} !(IOVector Word8)
    , rbObjWin    :: {-# UNPACK #-} !(IOVector Word8)
    , rbWinMask   :: {-# UNPACK #-} !(IOVector Word8)
    , rbRawFb     :: {-# UNPACK #-} !(SMV.IOVector Word16)
    }

emptyBgPacked :: Word32
emptyBgPacked = 0x00200000

newRenderBuffers :: IO RenderBuffers
newRenderBuffers = RenderBuffers
    <$> MV.replicate (4 * 240) emptyBgPacked
    <*> MV.replicate (4 * 160 * 240) emptyBgPacked
    <*> MV.replicate (4 * 160) 0xFFFFFFFFFFFFFFFF
    <*> MV.replicate 240 0
    <*> MV.replicate 240 4
    <*> MV.replicate 240 0
    <*> MV.replicate 240 0
    <*> MV.replicate 240 0x3F
    <*> SMV.replicate (240 * 160) 0

-- | Precomputed 32,768-entry OKLab cone-response LUT (O(1) per pixel, zero runtime pow).
{-# NOINLINE oklabLut #-}
oklabLut :: UV.Vector Word32
oklabLut = UV.generate 32768 $ \idx ->
    let bgr  = fromIntegral idx :: Word16
        r0   = fromIntegral (bgr .&. 0x1F) / 31.0 :: Double
        g0   = fromIntegral ((bgr `shiftR` 5) .&. 0x1F) / 31.0 :: Double
        b0   = fromIntegral ((bgr `shiftR` 10) .&. 0x1F) / 31.0 :: Double

        rLin = (r0 * 0.90 + g0 * 0.08 + b0 * 0.02) ** 1.65
        gLin = (r0 * 0.05 + g0 * 0.88 + b0 * 0.07) ** 1.65
        bLin = (r0 * 0.02 + g0 * 0.10 + b0 * 0.88) ** 1.65

        lCone = (0.4122214708 * rLin + 0.5363325363 * gLin + 0.0514459929 * bLin) ** (1.0 / 3.0)
        mCone = (0.2119034982 * rLin + 0.6806995451 * gLin + 0.1073969566 * bLin) ** (1.0 / 3.0)
        sCone = (0.0883024619 * rLin + 0.2817188376 * gLin + 0.6299787005 * bLin) ** (1.0 / 3.0)

        okL = 0.2104542553 * lCone + 0.7936177850 * mCone - 0.0040720468 * sCone
        okA = (1.9779984951 * lCone - 2.4285922050 * mCone + 0.4505937099 * sCone) * 0.94
        okB = (0.0259040371 * lCone + 0.7827717662 * mCone - 0.8086757660 * sCone) * 0.94

        l' = (okL + 0.3963377774 * okA + 0.2158037573 * okB) ** 3
        m' = (okL - 0.1055613458 * okA - 0.0638541728 * okB) ** 3
        s' = (okL - 0.0894841775 * okA - 1.2914855480 * okB) ** 3

        rOut = max 0.0 (min 1.0 ( 4.0767416621 * l' - 3.3077115913 * m' + 0.2309699292 * s')) ** (1.0 / 2.2)
        gOut = max 0.0 (min 1.0 (-1.2684380046 * l' + 2.6097574011 * m' - 0.3413193965 * s')) ** (1.0 / 2.2)
        bOut = max 0.0 (min 1.0 (-0.0041960863 * l' - 0.7034186147 * m' + 1.7076147010 * s')) ** (1.0 / 2.2)

        r8 = round (rOut * 255.0) :: Word32
        g8 = round (gOut * 255.0) :: Word32
        b8 = round (bOut * 255.0) :: Word32
    in 0xFF000000 .|. (r8 `shiftL` 16) .|. (g8 `shiftL` 8) .|. b8

{-# INLINE bgr555ToArgb #-}
bgr555ToArgb :: Word16 -> Word32
bgr555ToArgb bgr = UV.unsafeIndex oklabLut (fromIntegral (bgr .&. 0x7FFF))

readIo16 :: Bus -> Int -> IO Word16
readIo16 Bus{..} off = do
    lo <- fromIntegral <$> MV.unsafeRead ioRegs off
    hi <- fromIntegral <$> MV.unsafeRead ioRegs (off + 1)
    pure (lo .|. (hi `shiftL` 8))

{-# INLINE readPal16 #-}
readPal16 :: Bus -> Int -> IO Word16
readPal16 Bus{..} idx = rdByteArr16 palette ((idx .&. 0x1FF) * 2)

readVram16 :: Bus -> Int -> IO Word16
readVram16 Bus{..} off = do
    let m = off .&. 0x1FFFE
        a = if m >= 0x18000 then m - 0x8000 else m
    lo <- fromIntegral <$> MV.unsafeRead vram a
    hi <- fromIntegral <$> MV.unsafeRead vram (a + 1)
    pure (lo .|. (hi `shiftL` 8))

readOam16 :: Bus -> Int -> IO Word16
readOam16 Bus{..} off = do
    let a = off .&. 0x3FE
    lo <- fromIntegral <$> MV.unsafeRead oam a
    hi <- fromIntegral <$> MV.unsafeRead oam (a + 1)
    pure (lo .|. (hi `shiftL` 8))

-- | Render one visible scanline.
renderScanline :: Bus -> RenderBuffers -> SMV.IOVector Word32 -> Int -> IO ()
renderScanline bus rbufs fb y = renderScanlineRange bus rbufs fb y 0 240

-- | Render a horizontal pixel span [xStart, xEnd) on visible scanline y.
renderScanlineRange :: Bus -> RenderBuffers -> SMV.IOVector Word32 -> Int -> Int -> Int -> IO ()
renderScanlineRange bus RenderBuffers{..} fb y xStart xEnd =
    when (xStart < xEnd && xStart >= 0 && xEnd <= 240) $ do
        dispcnt <- readIo16 bus 0x00
        let rowBase = y * 240
        if testBit dispcnt 7
            then forM_ [xStart .. xEnd - 1] $ \x -> do
                SMV.write fb (rowBase + x) 0xFFFFFFFF
                SMV.write rbRawFb (rowBase + x) 0x7FFF
        else do
            backdrop <- (.&. 0x7FFF) <$> readPal16 bus 0
            let !hasObjOrWin = testBit dispcnt 12 || testBit dispcnt 15
                !bgMode = dispcnt .&. 0x7
            when (bgMode /= 0 && bgMode /= 1) $ do
                when (testBit dispcnt 8)  $ MV.set (MV.slice 0   240 rbBgPacked) emptyBgPacked
                when (testBit dispcnt 9)  $ MV.set (MV.slice 240 240 rbBgPacked) emptyBgPacked
            when (bgMode /= 0) $ do
                when (testBit dispcnt 10) $ MV.set (MV.slice 480 240 rbBgPacked) emptyBgPacked
                when (testBit dispcnt 11) $ MV.set (MV.slice 720 240 rbBgPacked) emptyBgPacked
            when hasObjOrWin $ do
                MV.set rbObjPrio 4
                MV.set rbObjSemi 0
                MV.set rbObjWin 0
            let bgPacked = rbBgPacked; objColor = rbObjColor; objPrio = rbObjPrio
                objSemi = rbObjSemi; objWin = rbObjWin; winMask = rbWinMask
            computeWindowMask bus dispcnt y winMask
            when hasObjOrWin $ do
                renderObjLine bus objColor objPrio objSemi objWin dispcnt y
                when (testBit dispcnt 15) $ applyObjWindowMask bus dispcnt y winMask objWin
            let renderCachedRegBg !bg = do
                    let !cacheIdx = bg * 160 + y
                        !cacheOff = cacheIdx * 240
                        !dstSlice = MV.slice (bg * 240) 240 bgPacked
                        !srcSlice = MV.slice cacheOff 240 rbBgCache
                    cnt  <- readIo16 bus (0x08 + bg * 2)
                    hofs <- readIo16 bus (0x10 + bg * 4)
                    vofs <- readIo16 bus (0x12 + bg * 4)
                    mos  <- if testBit cnt 6 then readIo16 bus 0x4C else pure 0
                    vGen <- readScalarW64 (busScalars bus) 15
                    let !sig = (vGen `shiftL` 42)
                           .|. ((fromIntegral cnt :: Word64) `shiftL` 26)
                           .|. ((fromIntegral (mos .&. 0xFF) :: Word64) `shiftL` 18)
                           .|. ((fromIntegral (hofs .&. 0x1FF) :: Word64) `shiftL` 9)
                           .|. fromIntegral (vofs .&. 0x1FF)
                    prevSig <- MV.unsafeRead rbBgLineSig cacheIdx
                    if prevSig == sig
                        then MV.unsafeCopy dstSlice srcSlice
                        else do
                            MV.set dstSlice emptyBgPacked
                            renderRegularBgLineFull bus bgPacked y bg
                            MV.unsafeCopy srcSlice dstSlice
                            MV.unsafeWrite rbBgLineSig cacheIdx sig
            case bgMode of
                0 -> do
                    when (testBit dispcnt 8)  $ renderCachedRegBg 0
                    when (testBit dispcnt 9)  $ renderCachedRegBg 1
                    when (testBit dispcnt 10) $ renderCachedRegBg 2
                    when (testBit dispcnt 11) $ renderCachedRegBg 3
                1 -> do
                    when (testBit dispcnt 8)  $ renderCachedRegBg 0
                    when (testBit dispcnt 9)  $ renderCachedRegBg 1
                    when (testBit dispcnt 10) $ renderAffineBgLine bus bgPacked winMask y 2
                2 -> do
                    when (testBit dispcnt 10) $ renderAffineBgLine bus bgPacked winMask y 2
                    when (testBit dispcnt 11) $ renderAffineBgLine bus bgPacked winMask y 3
                3 -> when (testBit dispcnt 10) $ renderBitmapBgLine bus bgPacked winMask y 3 240 160 0
                4 -> when (testBit dispcnt 10) $ renderBitmapBgLine bus bgPacked winMask y 4 240 160 (if testBit dispcnt 4 then 0xA000 else 0)
                5 -> when (testBit dispcnt 10) $ renderBitmapBgLine bus bgPacked winMask y 5 160 128 (if testBit dispcnt 4 then 0xA000 else 0)
                _ -> pure ()
            bldcnt <- readIo16 bus 0x50; bldalpha <- readIo16 bus 0x52; bldyRaw <- readIo16 bus 0x54
            let !bldMode = (bldcnt `shiftR` 6) .&. 0x3
                !eva = min 16 (fromIntegral (bldalpha .&. 0x1F) :: Int)
                !evb = min 16 (fromIntegral ((bldalpha `shiftR` 8) .&. 0x1F) :: Int)
                !evy = min 16 (fromIntegral (bldyRaw .&. 0x1F) :: Int)
                !enBg0 = testBit dispcnt 8; !enBg1 = testBit dispcnt 9; !enBg2 = testBit dispcnt 10; !enBg3 = testBit dispcnt 11; !enObj = testBit dispcnt 12
            let !hasWin = testBit dispcnt 13 || testBit dispcnt 14 || testBit dispcnt 15
                goCompOpaqueNoWin !x !prevBgr !prevArgb
                  | x >= xEnd = pure ()
                  | otherwise = do
                    !pk0 <- if enBg0 then MV.unsafeRead bgPacked x else pure emptyBgPacked
                    !pk1 <- if enBg1 then MV.unsafeRead bgPacked (240 + x) else pure emptyBgPacked
                    !pk2 <- if enBg2 then MV.unsafeRead bgPacked (480 + x) else pure emptyBgPacked
                    !pk3 <- if enBg3 then MV.unsafeRead bgPacked (720 + x) else pure emptyBgPacked
                    let !pr0 = fromIntegral (pk0 `shiftR` 18) :: Word8; !c0 = fromIntegral (pk0 .&. 0x7FFF) :: Word16
                        !pr1 = fromIntegral (pk1 `shiftR` 18) :: Word8; !c1 = fromIntegral (pk1 .&. 0x7FFF) :: Word16
                        !pr2 = fromIntegral (pk2 `shiftR` 18) :: Word8; !c2 = fromIntegral (pk2 .&. 0x7FFF) :: Word16
                        !pr3 = fromIntegral (pk3 `shiftR` 18) :: Word8; !c3 = fromIntegral (pk3 .&. 0x7FFF) :: Word16
                        !win0 = pr0 < 4
                        !tp1 = if win0 then pr0 else 4; !topC1 = if win0 then c0 else backdrop
                        !win1 = pr1 < tp1
                        !tp2 = if win1 then pr1 else tp1; !topC2 = if win1 then c1 else topC1
                        !win2 = pr2 < tp2
                        !tp3 = if win2 then pr2 else tp2; !topC3 = if win2 then c2 else topC2
                        !blended = if pr3 < tp3 then c3 else topC3
                        !argb = if blended == prevBgr then prevArgb else bgr555ToArgb blended
                    SMV.unsafeWrite rbRawFb (rowBase + x) (blended .&. 0x7FFF)
                    SMV.unsafeWrite fb (rowBase + x) argb
                    goCompOpaqueNoWin (x + 1) blended argb
                goCompFull !x !prevBgr !prevArgb
                  | x >= xEnd = pure ()
                  | otherwise = do
                    m  <- MV.unsafeRead winMask x
                    oP <- if enObj && testBit m 4 then MV.unsafeRead objPrio x else pure 4
                    oC <- if oP < 4 then MV.unsafeRead objColor x else pure 0
                    oS <- if oP < 4 then MV.unsafeRead objSemi x else pure 0
                    !pk0 <- if enBg0 && testBit m 0 then MV.unsafeRead bgPacked x else pure emptyBgPacked
                    !pk1 <- if enBg1 && testBit m 1 then MV.unsafeRead bgPacked (240 + x) else pure emptyBgPacked
                    !pk2 <- if enBg2 && testBit m 2 then MV.unsafeRead bgPacked (480 + x) else pure emptyBgPacked
                    !pk3 <- if enBg3 && testBit m 3 then MV.unsafeRead bgPacked (720 + x) else pure emptyBgPacked
                    let !pr0 = fromIntegral (pk0 `shiftR` 18) :: Word8; !c0 = fromIntegral (pk0 .&. 0x7FFF) :: Word16
                        !pr1 = fromIntegral (pk1 `shiftR` 18) :: Word8; !c1 = fromIntegral (pk1 .&. 0x7FFF) :: Word16
                        !pr2 = fromIntegral (pk2 `shiftR` 18) :: Word8; !c2 = fromIntegral (pk2 .&. 0x7FFF) :: Word16
                        !pr3 = fromIntegral (pk3 `shiftR` 18) :: Word8; !c3 = fromIntegral (pk3 .&. 0x7FFF) :: Word16
                        !objVis = enObj && oP < 4 && testBit m 4
                        !tp0 = if objVis then oP else 4; !tt0 = if objVis then (-1 :: Int) else 6; !topBit0 = if objVis then (4 :: Int) else 5; !topC0 = if objVis then oC else backdrop; !topSemi0 = objVis && (oS /= 0)
                        !win0 = pr0 < tp0 || (pr0 == tp0 && 0 < tt0)
                        !tp1 = if win0 then pr0 else tp0; !tt1 = if win0 then 0 else tt0; !topBit1 = if win0 then 0 else topBit0; !topC1 = if win0 then c0 else topC0; !topSemi1 = not win0 && topSemi0
                        !win1 = pr1 < tp1 || (pr1 == tp1 && 1 < tt1)
                        !tp2 = if win1 then pr1 else tp1; !tt2 = if win1 then 1 else tt1; !topBit2 = if win1 then 1 else topBit1; !topC2 = if win1 then c1 else topC1; !topSemi2 = not win1 && topSemi1
                        !win2 = pr2 < tp2 || (pr2 == tp2 && 2 < tt2)
                        !tp3 = if win2 then pr2 else tp2; !tt3 = if win2 then 2 else tt2; !topBit3 = if win2 then 2 else topBit2; !topC3 = if win2 then c2 else topC2; !topSemi3 = not win2 && topSemi2
                        !win3 = pr3 < tp3 || (pr3 == tp3 && 3 < tt3)
                        !tp = if win3 then pr3 else tp3; !tt = if win3 then 3 else tt3; !topBit = if win3 then 3 else topBit3; !topC = if win3 then c3 else topC3; !topSemi = not win3 && topSemi3
                        !needSecond = topBit /= 5 && ((topBit == 4 && topSemi) || (testBit m 5 && bldMode == 1 && testBit bldcnt topBit))
                        !blended
                            | needSecond =
                                let !objSec = topBit /= 4 && objVis && (oP > tp || (oP == tp && -1 > tt))
                                    !sp0 = if objSec then oP else 4; !st0 = if objSec then (-1 :: Int) else 6; !secBit0 = if objSec then (4 :: Int) else 5; !secC0 = if objSec then oC else backdrop
                                    !swin0 = pr0 < 4 && (pr0 > tp || (pr0 == tp && 0 > tt)) && (pr0 < sp0 || (pr0 == sp0 && 0 < st0))
                                    !sp1 = if swin0 then pr0 else sp0; !st1 = if swin0 then 0 else st0; !secBit1 = if swin0 then 0 else secBit0; !secC1 = if swin0 then c0 else secC0
                                    !swin1 = pr1 < 4 && (pr1 > tp || (pr1 == tp && 1 > tt)) && (pr1 < sp1 || (pr1 == sp1 && 1 < st1))
                                    !sp2 = if swin1 then pr1 else sp1; !st2 = if swin1 then 1 else st1; !secBit2 = if swin1 then 1 else secBit1; !secC2 = if swin1 then c1 else secC1
                                    !swin2 = pr2 < 4 && (pr2 > tp || (pr2 == tp && 2 > tt)) && (pr2 < sp2 || (pr2 == sp2 && 2 < st2))
                                    !sp3 = if swin2 then pr2 else sp2; !st3 = if swin2 then 2 else st2; !secBit3 = if swin2 then 2 else secBit2; !secC3 = if swin2 then c2 else secC2
                                    !swin3 = pr3 < 4 && (pr3 > tp || (pr3 == tp && 3 > tt)) && (pr3 < sp3 || (pr3 == sp3 && 3 < st3))
                                    !secBit = if swin3 then 3 else secBit3; !secC = if swin3 then c3 else secC3
                                in if secBit <= 5 && testBit bldcnt (8 + secBit) then applyAlpha eva evb topC secC else if (testBit m 5 && (bldMode == 2 || bldMode == 3) && evy > 0 && testBit bldcnt topBit) then applyFade (bldMode == 2) evy topC else topC
                            | testBit m 5 && (bldMode == 2 || bldMode == 3) && evy > 0 && testBit bldcnt topBit = applyFade (bldMode == 2) evy topC
                            | otherwise = topC
                    let !argb = if blended == prevBgr then prevArgb else bgr555ToArgb blended
                    SMV.unsafeWrite rbRawFb (rowBase + x) (blended .&. 0x7FFF)
                    SMV.unsafeWrite fb (rowBase + x) argb
                    goCompFull (x + 1) blended argb
            if not hasWin && not enObj && bldMode == 0
                then goCompOpaqueNoWin xStart 0xFFFF 0
                else goCompFull xStart 0xFFFF 0
            greenswap <- readIo16 bus 0x02
            when (testBit greenswap 0) $ do
                let pairStart = (xStart + 1) .&. complement 1; pairEnd = xEnd .&. complement 1
                    swapPair px | px >= pairEnd = pure () | otherwise = do
                        c0 <- SMV.unsafeRead fb (rowBase + px); c1 <- SMV.unsafeRead fb (rowBase + px + 1)
                        r0 <- SMV.unsafeRead rbRawFb (rowBase + px); r1 <- SMV.unsafeRead rbRawFb (rowBase + px + 1)
                        SMV.unsafeWrite rbRawFb (rowBase + px) ((r0 .&. complement 0x03E0) .|. (r1 .&. 0x03E0))
                        SMV.unsafeWrite rbRawFb (rowBase + px + 1) ((r1 .&. complement 0x03E0) .|. (r0 .&. 0x03E0))
                        SMV.unsafeWrite fb (rowBase + px) ((c0 .&. complement 0x0000FF00) .|. (c1 .&. 0x0000FF00))
                        SMV.unsafeWrite fb (rowBase + px + 1) ((c1 .&. complement 0x0000FF00) .|. (c0 .&. 0x0000FF00))
                        swapPair (px + 2)
                swapPair pairStart

{-# INLINE pushBgPixel #-}
pushBgPixel :: IOVector Word32 -> Int -> Word16 -> Word8 -> Int -> IO ()
pushBgPixel bgPacked x col prio layer = do
    let !i = layer * 240 + x
        !packed = ((fromIntegral prio :: Word32) `shiftL` 18) .|. ((fromIntegral layer :: Word32) `shiftL` 16) .|. fromIntegral col
    MV.unsafeWrite bgPacked i packed

computeWindowMask :: Bus -> Word16 -> Int -> IOVector Word8 -> IO ()
computeWindowMask bus dispcnt y mask = do
    let win0En = testBit dispcnt 13
        win1En = testBit dispcnt 14
        objWEn = testBit dispcnt 15

    if not (win0En || win1En || objWEn)
        then MV.set mask 0x3F
        else do
            winin  <- readIo16 bus 0x48
            winout <- readIo16 bus 0x4A

            let w0Mask  = fromIntegral (winin .&. 0x3F) :: Word8
                w1Mask  = fromIntegral ((winin `shiftR` 8) .&. 0x3F) :: Word8
                outMask = fromIntegral (winout .&. 0x3F) :: Word8

            MV.set mask outMask

            w0h <- readIo16 bus 0x40
            w0v <- readIo16 bus 0x44
            w1h <- readIo16 bus 0x42
            w1v <- readIo16 bus 0x46

            let inRangeX a b v = if a == b then False else if a < b then v >= a && v < b else v >= a || v < b
                inRangeY a b v = if a == b then False else if a < b then v >= a && v < b else v >= a || v < b
                y0T = fromIntegral ((w0v `shiftR` 8) .&. 0xFF) :: Int
                y0B = fromIntegral (w0v .&. 0xFF) :: Int
                x0L = fromIntegral ((w0h `shiftR` 8) .&. 0xFF) :: Int
                x0R = fromIntegral (w0h .&. 0xFF) :: Int
                y1T = fromIntegral ((w1v `shiftR` 8) .&. 0xFF) :: Int
                y1B = fromIntegral (w1v .&. 0xFF) :: Int
                x1L = fromIntegral ((w1h `shiftR` 8) .&. 0xFF) :: Int
                x1R = fromIntegral (w1h .&. 0xFF) :: Int

            let fillWin !x !xl !xr !wm
                    | x >= 240 = pure ()
                    | otherwise = do
                        when (inRangeX xl xr x) $ MV.unsafeWrite mask x wm
                        fillWin (x + 1) xl xr wm
            when (win1En && inRangeY y1T y1B y) $ fillWin 0 x1L x1R w1Mask
            when (win0En && inRangeY y0T y0B y) $ fillWin 0 x0L x0R w0Mask

applyObjWindowMask :: Bus -> Word16 -> Int -> IOVector Word8 -> IOVector Word8 -> IO ()
applyObjWindowMask bus dispcnt y mask objWin = do
    winout <- readIo16 bus 0x4A

    w0h <- readIo16 bus 0x40
    w1h <- readIo16 bus 0x42
    w0v <- readIo16 bus 0x44
    w1v <- readIo16 bus 0x46

    let objWMask = fromIntegral ((winout `shiftR` 8) .&. 0x3F) :: Word8

        win0En = testBit dispcnt 13
        win1En = testBit dispcnt 14

        inRangeX a b v
            | a == b    = False
            | a < b     = v >= a && v < b
            | otherwise = v >= a || v < b
        inRangeY a b v
            | a == b    = False
            | a < b     = v >= a && v < b
            | otherwise = v >= a || v < b

        x0L = fromIntegral ((w0h `shiftR` 8) .&. 0xFF) :: Int
        x0R = fromIntegral (w0h .&. 0xFF) :: Int
        x1L = fromIntegral ((w1h `shiftR` 8) .&. 0xFF) :: Int
        x1R = fromIntegral (w1h .&. 0xFF) :: Int

        y0T = fromIntegral ((w0v `shiftR` 8) .&. 0xFF) :: Int
        y0B = fromIntegral (w0v .&. 0xFF) :: Int
        y1T = fromIntegral ((w1v `shiftR` 8) .&. 0xFF) :: Int
        y1B = fromIntegral (w1v .&. 0xFF) :: Int

        inW0 = win0En && inRangeY y0T y0B y
        inW1 = win1En && inRangeY y1T y1B y

    let goOw !x
            | x >= 240 = pure ()
            | otherwise = do
                isOw <- MV.unsafeRead objWin x
                let insideW0 = inW0 && inRangeX x0L x0R x
                    insideW1 = inW1 && inRangeX x1L x1R x
                when (isOw /= 0 && not insideW0 && not insideW1) $
                    MV.unsafeWrite mask x objWMask
                goOw (x + 1)
    goOw 0

renderRegularBgLineFull :: Bus -> IOVector Word32 -> Int -> Int -> IO ()
renderRegularBgLineFull bus bgPacked y bg = do
    cnt  <- readIo16 bus (0x08 + bg * 2)
    hofs <- fromIntegral <$> readIo16 bus (0x10 + bg * 4) :: IO Int
    vofs <- fromIntegral <$> readIo16 bus (0x12 + bg * 4) :: IO Int

    mos <- readIo16 bus 0x4C
    let prio       = fromIntegral (cnt .&. 0x3) :: Word8
        mosEn      = testBit cnt 6
        bgMosH     = fromIntegral (mos .&. 0xF) + 1 :: Int
        bgMosV     = fromIntegral ((mos `shiftR` 4) .&. 0xF) + 1 :: Int
        charBase   = fromIntegral ((cnt `shiftR` 2) .&. 0x3) * 0x4000
        is8bpp     = testBit cnt 7
        screenBase = fromIntegral ((cnt `shiftR` 8) .&. 0x1F) * 0x800
        sizeCode   = (cnt `shiftR` 14) .&. 0x3

        (wMask, hMask) = case sizeCode of
            0 -> (255, 255)
            1 -> (511, 255)
            2 -> (255, 511)
            _ -> (511, 511)

        useMosH = mosEn && bgMosH > 1
        effY    = if mosEn && bgMosV > 1 then y - (y `mod` bgMosV) else y
        sy      = (effY + vofs) .&. hMask
        tileY   = sy `shiftR` 3
        inTileY = sy .&. 7

    let sbOffY = case sizeCode of
            2 -> if tileY >= 32 then 0x800 else 0
            3 -> if tileY >= 32 then 0x1000 else 0
            _ -> 0
        rowMapBase = screenBase + sbOffY + ((tileY .&. 31) * 32) * 2
        goReg !x !cachedTileX !cachedEntry
            | x >= 240 = pure ()
            | otherwise = do
                        let effX    = if useMosH then x - (x `mod` bgMosH) else x
                            sx      = (effX + hofs) .&. wMask
                            tileX   = sx `shiftR` 3
                            inTileX = sx .&. 7
                        entry <- if tileX == cachedTileX
                            then pure cachedEntry
                            else do
                                let sbOffX = case sizeCode of
                                        1 -> if tileX >= 32 then 0x800 else 0
                                        3 -> if tileX >= 32 then 0x800 else 0
                                        _ -> 0
                                    entryAddr = (rowMapBase + sbOffX + ((tileX .&. 31) * 2)) .&. 0xFFFE
                                readVram16 bus entryAddr
                        let tileNum = fromIntegral (entry .&. 0x3FF) :: Int
                            hFlip   = testBit entry 10
                            vFlip   = testBit entry 11
                            palBank = fromIntegral ((entry `shiftR` 12) .&. 0xF) :: Int
                            px = if hFlip then 7 - inTileX else inTileX
                            py = if vFlip then 7 - inTileY else inTileY
                        colorIdx <- if is8bpp
                            then do
                                let addr = (charBase + tileNum * 64 + py * 8 + px) .&. 0xFFFF
                                fromIntegral <$> MV.unsafeRead (vram bus) addr
                            else do
                                let addr = (charBase + tileNum * 32 + py * 4 + (px `shiftR` 1)) .&. 0xFFFF
                                byte <- MV.unsafeRead (vram bus) addr
                                let nibble = if testBit px 0 then byte `shiftR` 4 else byte .&. 0xF
                                pure (if nibble == 0 then 0 else palBank * 16 + fromIntegral nibble)
                        if not useMosH && not hFlip && is8bpp && inTileX == 0 && x <= 232
                            then do
                                let !rowAddr = (charBase + tileNum * 64 + py * 8) .&. 0xFFF8
                                wLo <- rdByteArr32 (vram bus) rowAddr
                                wHi <- rdByteArr32 (vram bus) (rowAddr + 4)
                                let emit8Bpp !k !w
                                        | k == 4 = pure ()
                                        | otherwise = do
                                            let !cIdx = fromIntegral (w .&. 0xFF) :: Int
                                            when (cIdx /= 0) $ do
                                                bgr <- (.&. 0x7FFF) <$> readPal16 bus cIdx
                                                pushBgPixel bgPacked (x + k) bgr prio bg
                                            emit8Bpp (k + 1) (w `shiftR` 8)
                                    emit8BppHi !k !w
                                        | k == 8 = pure ()
                                        | otherwise = do
                                            let !cIdx = fromIntegral (w .&. 0xFF) :: Int
                                            when (cIdx /= 0) $ do
                                                bgr <- (.&. 0x7FFF) <$> readPal16 bus cIdx
                                                pushBgPixel bgPacked (x + k) bgr prio bg
                                            emit8BppHi (k + 1) (w `shiftR` 8)
                                emit8Bpp 0 wLo
                                emit8BppHi 4 wHi
                                goReg (x + 8) tileX entry
                            else if not useMosH && not hFlip && not is8bpp && inTileX == 0 && x <= 232
                            then do
                                let !rowAddr = (charBase + tileNum * 32 + py * 4) .&. 0xFFFC
                                    !palBase = palBank * 16
                                rowWord <- rdByteArr32 (vram bus) rowAddr
                                let emit8 !k !w
                                        | k == 8 = pure ()
                                        | otherwise = do
                                            let !nib = fromIntegral (w .&. 0xF) :: Int
                                            when (nib /= 0) $ do
                                                bgr <- (.&. 0x7FFF) <$> readPal16 bus (palBase + nib)
                                                pushBgPixel bgPacked (x + k) bgr prio bg
                                            emit8 (k + 1) (w `shiftR` 4)
                                emit8 0 rowWord
                                goReg (x + 8) tileX entry
                            else do
                                when (colorIdx /= 0) $ do
                                    bgr <- (.&. 0x7FFF) <$> readPal16 bus colorIdx
                                    pushBgPixel bgPacked x bgr prio bg
                                goReg (x + 1) tileX entry
    goReg 0 (-1) 0

renderAffineBgLine :: Bus -> IOVector Word32 -> IOVector Word8 -> Int -> Int -> IO ()
renderAffineBgLine bus bgPacked winMask y bg = do
    cnt <- readIo16 bus (0x08 + bg * 2)
    mos <- readIo16 bus 0x4C

    let prio       = fromIntegral (cnt .&. 0x3) :: Word8
        mosEn      = testBit cnt 6
        bgMosH     = fromIntegral (mos .&. 0xF) + 1 :: Int
        bgMosV     = fromIntegral ((mos `shiftR` 4) .&. 0xF) + 1 :: Int
        charBase   = fromIntegral ((cnt `shiftR` 2) .&. 0x3) * 0x4000
        screenBase = fromIntegral ((cnt `shiftR` 8) .&. 0x1F) * 0x800
        wrapAround = testBit cnt 13
        sizeCode   = (cnt `shiftR` 14) .&. 0x3
        dim        = 128 `shiftL` fromIntegral sizeCode :: Int
        tilesDim   = dim `shiftR` 3
        regBase    = if bg == 2 then 0x20 else 0x30
        refXSlot   = if bg == 2 then slotBg2RefX else slotBg3RefX
        refYSlot   = if bg == 2 then slotBg2RefY else slotBg3RefY

    pa <- fromIntegral <$> readIo16 bus regBase       :: IO Int16
    pb <- fromIntegral <$> readIo16 bus (regBase + 2) :: IO Int16
    pc <- fromIntegral <$> readIo16 bus (regBase + 4) :: IO Int16
    pd <- fromIntegral <$> readIo16 bus (regBase + 6) :: IO Int16

    startX0 <- readSlotI32 bus refXSlot
    startY0 <- readSlotI32 bus refYSlot
    let useMosH = mosEn && bgMosH > 1
        yBack   = if mosEn && bgMosV > 1 then fromIntegral (y `mod` bgMosV) :: Int32 else 0
        startX = startX0 - fromIntegral pb * yBack
        startY = startY0 - fromIntegral pd * yBack

    let goAff !x
            | x >= 240 = pure ()
            | otherwise = do
                m <- MV.unsafeRead winMask x
                when (testBit m bg) $ do
                    let effX = if useMosH then x - (x `mod` bgMosH) else x
                        x32  = fromIntegral effX :: Int32
                        tx0 = fromIntegral ((startX + fromIntegral pa * x32) `shiftR` 8) :: Int
                        ty0 = fromIntegral ((startY + fromIntegral pc * x32) `shiftR` 8) :: Int
                        inBounds = wrapAround || (tx0 >= 0 && tx0 < dim && ty0 >= 0 && ty0 < dim)
                    when inBounds $ do
                        let tx      = tx0 .&. (dim - 1)
                            ty      = ty0 .&. (dim - 1)
                            tileX   = tx `shiftR` 3
                            tileY   = ty `shiftR` 3
                            inTileX = tx .&. 7
                            inTileY = ty .&. 7
                            mapAddr = (screenBase + tileY * tilesDim + tileX) .&. 0xFFFF
                        tileNum <- fromIntegral <$> MV.unsafeRead (vram bus) mapAddr
                        let pixAddr = (charBase + tileNum * 64 + inTileY * 8 + inTileX) .&. 0xFFFF
                        cIdx <- fromIntegral <$> MV.unsafeRead (vram bus) pixAddr
                        when (cIdx /= 0) $ do
                            bgr <- (.&. 0x7FFF) <$> readPal16 bus cIdx
                            pushBgPixel bgPacked x bgr prio bg
                goAff (x + 1)
    goAff 0


renderObjLine
    :: Bus -> IOVector Word16 -> IOVector Word8
    -> IOVector Word8 -> IOVector Word8 -> Word16 -> Int -> IO ()
renderObjLine bus objColor objPrio objSemi objWin dispcnt y = do
    mos <- readIo16 bus 0x4C
    let is1D      = testBit dispcnt 6
        maxCycles = if testBit dispcnt 5 then 954 else 1210 :: Int
        objMosH   = fromIntegral ((mos `shiftR` 8) .&. 0xF) + 1 :: Int
        objMosV   = fromIntegral ((mos `shiftR` 12) .&. 0xF) + 1 :: Int

        findCutoff !i !used
            | i >= 128 = pure 127
            | otherwise = do
                let b = i * 8
                a0 <- readOam16 bus b
                let om = (a0 `shiftR` 8) .&. 0x3
                if om == 2
                    then findCutoff (i + 1) used
                    else do
                        a1 <- readOam16 bus (b + 2)
                        let rY = fromIntegral (a0 .&. 0xFF) :: Int
                            oY = if rY >= 160 then rY - 256 else rY
                            sh = (a0 `shiftR` 14) .&. 0x3
                            sz = (a1 `shiftR` 14) .&. 0x3
                            (ow, oh) = objDimensions sh sz
                            aff = testBit om 0
                            dbl = om == 3
                            bW  = if dbl then ow * 2 else ow
                            bH  = if dbl then oh * 2 else oh
                        if y >= oY && y < oY + bH
                            then do
                                let cost  = if aff then 10 + bW * 2 else bW
                                    used' = used + cost
                                if used' > maxCycles
                                    then pure (i - 1)
                                    else findCutoff (i + 1) used'
                            else findCutoff (i + 1) used

        goObj !idx
            | idx < 0 = pure ()
            | otherwise = do
                let base = idx * 8
                attr0 <- readOam16 bus base
                let objMode = (attr0 `shiftR` 8) .&. 0x3
                when (objMode /= 2) $ do
                    attr1 <- readOam16 bus (base + 2)
                    attr2 <- readOam16 bus (base + 4)
                    let rawY = fromIntegral (attr0 .&. 0xFF) :: Int
                        objY = if rawY >= 160 then rawY - 256 else rawY
                        shape = (attr0 `shiftR` 14) .&. 0x3
                        size  = (attr1 `shiftR` 14) .&. 0x3
                        (w, h) = objDimensions shape size
                        isAffine = testBit objMode 0
                        isDouble = objMode == 3
                        boxW = if isDouble then w * 2 else w
                        boxH = if isDouble then h * 2 else h
                    when (y >= objY && y < objY + boxH) $ do
                        let rawX = fromIntegral (attr1 .&. 0x1FF) :: Int
                            objX = if rawX >= 240 then rawX - 512 else rawX
                            gfxMode = (attr0 `shiftR` 10) .&. 0x3
                            is8bpp  = testBit attr0 13
                            baseTile = let n = fromIntegral (attr2 .&. 0x3FF) in if is8bpp then n .&. complement 1 else n
                            prio = fromIntegral ((attr2 `shiftR` 10) .&. 0x3) :: Word8
                            palBank = fromIntegral ((attr2 `shiftR` 12) .&. 0xF) :: Int
                            tilesPerRow = w `shiftR` 3
                        (pa, pb, pc, pd) <-
                            if isAffine
                                then do
                                    let matIdx = fromIntegral ((attr1 `shiftR` 9) .&. 0x1F) :: Int
                                        mBase = matIdx * 32
                                    a <- fromIntegral <$> readOam16 bus (mBase + 6) :: IO Int16
                                    b <- fromIntegral <$> readOam16 bus (mBase + 14) :: IO Int16
                                    c <- fromIntegral <$> readOam16 bus (mBase + 22) :: IO Int16
                                    d <- fromIntegral <$> readOam16 bus (mBase + 30) :: IO Int16
                                    pure (fromIntegral a :: Int, fromIntegral b :: Int, fromIntegral c :: Int, fromIntegral d :: Int)
                                else do
                                    let hFlip = testBit attr1 12
                                        vFlip = testBit attr1 13
                                    pure (if hFlip then -256 else 256, 0, 0, if vFlip then -256 else 256)
                        let objMosEn = testBit attr0 12
                            effObjY  = if objMosEn && objMosV > 1 then max objY (y - (y `mod` objMosV)) else y
                            halfBoxW = boxW `shiftR` 1
                            halfBoxH = boxH `shiftR` 1
                            halfW    = w `shiftR` 1
                            halfH    = h `shiftR` 1
                            relY     = (effObjY - objY) - halfBoxH
                            goDx !dx
                                | dx >= boxW = pure ()
                                | otherwise = do
                                    let screenX = objX + dx
                                    when (screenX >= 0 && screenX < 240) $ do
                                        let effScreenX = if objMosEn && objMosH > 1 then screenX - (screenX `mod` objMosH) else screenX
                                            effDx      = max 0 (effScreenX - objX)
                                            relX       = effDx - halfBoxW
                                            texX = ((pa * relX + pb * relY) `shiftR` 8) + halfW - if not isAffine && pa < 0 then 1 else 0
                                            texY = ((pc * relX + pd * relY) `shiftR` 8) + halfH - if not isAffine && pd < 0 then 1 else 0
                                        when (texX >= 0 && texX < w && texY >= 0 && texY < h) $ do
                                            let tileCol = texX `shiftR` 3
                                                tileRow = texY `shiftR` 3
                                                inTileX = texX .&. 7
                                                inTileY = texY .&. 7
                                                tileOffset =
                                                    if is1D
                                                        then (tileRow * tilesPerRow + tileCol) * (if is8bpp then 2 else 1)
                                                        else tileRow * 32 + tileCol * (if is8bpp then 2 else 1)
                                                tileNum = (baseTile + tileOffset) .&. 0x3FF
                                                charAddr = 0x10000 + tileNum * 32
                                            when ((dispcnt .&. 0x7) < 3 || charAddr >= 0x14000) $ do
                                                cIdx <- if is8bpp
                                                    then do
                                                        let a = (charAddr + inTileY * 8 + inTileX) .&. 0x17FFF
                                                        b <- fromIntegral <$> MV.unsafeRead (vram bus) a
                                                        pure (if b == 0 then 0 else 256 + b)
                                                    else do
                                                        let a = (charAddr + inTileY * 4 + (inTileX `shiftR` 1)) .&. 0x17FFF
                                                        byte <- MV.unsafeRead (vram bus) a
                                                        let nib = if testBit inTileX 0 then byte `shiftR` 4 else byte .&. 0xF
                                                        pure (if nib == 0 then 0 else 256 + palBank * 16 + fromIntegral nib)
                                                when (cIdx /= 0) $
                                                    if gfxMode == 2
                                                        then MV.unsafeWrite objWin screenX 1
                                                        else do
                                                            curP <- MV.unsafeRead objPrio screenX
                                                            when (prio <= curP) $ do
                                                                bgr <- (.&. 0x7FFF) <$> readPal16 bus cIdx
                                                                MV.unsafeWrite objColor screenX bgr
                                                                MV.unsafeWrite objPrio screenX prio
                                                                MV.unsafeWrite objSemi screenX (if gfxMode == 1 then 1 else 0)
                                    goDx (dx + 1)
                        goDx 0
                goObj (idx - 1)
    startIdx <- findCutoff 0 0
    goObj startIdx

objDimensions :: Word16 -> Word16 -> (Int, Int)
objDimensions shape size = case (shape, size) of
    (0, 0) -> (8, 8)
    (0, 1) -> (16, 16)
    (0, 2) -> (32, 32)
    (0, 3) -> (64, 64)
    (1, 0) -> (16, 8)
    (1, 1) -> (32, 8)
    (1, 2) -> (32, 16)
    (1, 3) -> (64, 32)
    (2, 0) -> (8, 16)
    (2, 1) -> (8, 32)
    (2, 2) -> (16, 32)
    (2, 3) -> (32, 64)
    _      -> (8, 8)

applyAlpha :: Int -> Int -> Word16 -> Word16 -> Word16
applyAlpha eva evb top bot =
    let r1 = fromIntegral (top .&. 0x1F) :: Int
        g1 = fromIntegral ((top `shiftR` 5) .&. 0x1F) :: Int
        b1 = fromIntegral ((top `shiftR` 10) .&. 0x1F) :: Int

        r2 = fromIntegral (bot .&. 0x1F) :: Int
        g2 = fromIntegral ((bot `shiftR` 5) .&. 0x1F) :: Int
        b2 = fromIntegral ((bot `shiftR` 10) .&. 0x1F) :: Int

        blend c1 c2 = min 31 ((c1 * eva + c2 * evb) `shiftR` 4)

        r = fromIntegral (blend r1 r2) :: Word16
        g = fromIntegral (blend g1 g2) :: Word16
        b = fromIntegral (blend b1 b2) :: Word16
    in r .|. (g `shiftL` 5) .|. (b `shiftL` 10)

applyFade :: Bool -> Int -> Word16 -> Word16
applyFade toWhite evy bgr =
    let r0 = fromIntegral (bgr .&. 0x1F) :: Int
        g0 = fromIntegral ((bgr `shiftR` 5) .&. 0x1F) :: Int
        b0 = fromIntegral ((bgr `shiftR` 10) .&. 0x1F) :: Int

        fade c =
            let v = if toWhite
                    then c + (((31 - c) * evy) `shiftR` 4)
                    else c - ((c * evy) `shiftR` 4)
            in max 0 (min 31 v)

        r = fromIntegral (fade r0) :: Word16
        g = fromIntegral (fade g0) :: Word16
        b = fromIntegral (fade b0) :: Word16
    in r .|. (g `shiftL` 5) .|. (b `shiftL` 10)

renderBitmapBgLine :: Bus -> IOVector Word32 -> IOVector Word8 -> Int -> Int -> Int -> Int -> Int -> IO ()
renderBitmapBgLine bus bgPacked winMask y mode width height pageBase = do
    cnt <- readIo16 bus 0x0C
    mos <- readIo16 bus 0x4C
    let prio    = fromIntegral (cnt .&. 0x3) :: Word8
        mosEn   = testBit cnt 6
        bgMosH  = fromIntegral (mos .&. 0xF) + 1 :: Int
        bgMosV  = fromIntegral ((mos `shiftR` 4) .&. 0xF) + 1 :: Int
        useMosH = mosEn && bgMosH > 1
        yBack   = if mosEn && bgMosV > 1 then fromIntegral (y `mod` bgMosV) :: Int32 else 0
    pa <- fromIntegral <$> readIo16 bus 0x20 :: IO Int16
    pb <- fromIntegral <$> readIo16 bus 0x22 :: IO Int16
    pc <- fromIntegral <$> readIo16 bus 0x24 :: IO Int16
    pd <- fromIntegral <$> readIo16 bus 0x26 :: IO Int16
    startX0 <- readSlotI32 bus slotBg2RefX
    startY0 <- readSlotI32 bus slotBg2RefY
    let !startX = startX0 - fromIntegral pb * yBack
        !startY = startY0 - fromIntegral pd * yBack
        goBmp !x
            | x >= 240 = pure ()
            | otherwise = do
                m <- MV.unsafeRead winMask x
                when (testBit m 2) $ do
                    let effX = if useMosH then x - (x `mod` bgMosH) else x
                        x32  = fromIntegral effX :: Int32
                        tx   = fromIntegral ((startX + fromIntegral pa * x32) `shiftR` 8) :: Int
                        ty   = fromIntegral ((startY + fromIntegral pc * x32) `shiftR` 8) :: Int
                    when (tx >= 0 && tx < width && ty >= 0 && ty < height) $
                        if mode == 4
                            then do
                                idx <- fromIntegral <$> MV.unsafeRead (vram bus) (pageBase + ty * width + tx)
                                when (idx /= 0) $ do
                                    c <- (.&. 0x7FFF) <$> readPal16 bus idx
                                    pushBgPixel bgPacked x c prio 2
                            else do
                                c <- (.&. 0x7FFF) <$> readVram16 bus (pageBase + (ty * width + tx) * 2)
                                pushBgPixel bgPacked x c prio 2
                goBmp (x + 1)
    goBmp 0
