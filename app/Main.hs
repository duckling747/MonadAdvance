{-# LANGUAGE CPP, OverloadedStrings, RecordWildCards, BangPatterns, UnboxedTuples #-}

module Main (main) where

import Cartridge (Cartridge(..), SensorType(..), loadCartridge)
import CPU.Core (CPU, newCPU, runCycles)
import Control.Concurrent (forkOn, newEmptyMVar, newMVar, putMVar, takeMVar)
import Data.Vector.Unboxed.Mutable qualified as UMV
import Control.Exception (SomeException, catch)
import Control.Monad (forever, when, void)
import Data.Bits ((.&.), (.|.), clearBit, complement, setBit, shiftL, shiftR, testBit)
import Data.ByteString.Unsafe (unsafePackCStringLen, unsafeUseAsCString)
import IconData (iconRgba64)
import SDL.Internal.Types qualified as InternalTypes
import SDL.Raw.Video qualified as RawVideo
import Data.Int (Int32)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text qualified as T
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Vector.Unboxed qualified as UV
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32, Word64)
import Foreign.C.String (peekCString)
import Foreign.Marshal.Alloc (mallocBytes, free)
import Foreign.Marshal.Utils (copyBytes, with)
import Foreign.Ptr (Ptr, castPtr, nullFunPtr, nullPtr, plusPtr)
import Foreign.Storable (pokeElemOff)
import Memory.Bus (Bus(..), slotAudioBufLen, readSlotInt, writeSlotInt, readScalarInt, writeScalarInt, loadSaveFile, newBus, raiseIrqFlag, writeSaveFile, writeScalarW64)
import PPU.PPU (beginScanline, enterHBlank, beginScanlineDeferred, enterHBlankDeferred, renderDeferredFrame)
import PPU.Render (RenderBuffers, newRenderBuffers)
import SDL qualified
import SDL.Raw.Audio qualified as RawAudio
import SDL.Raw.Enum qualified as RawEnum
import SDL.Raw.Types qualified as RawTypes
import SDL.Raw.Timer qualified as RawTimer
import Foreign.C.String (withCString)
import System.Environment (getArgs)
import UI (Rect(..), UiInput(..), drawButton, drawFileDialog, drawPanel, drawText, initFileDialog)

#if defined(mingw32_HOST_OS)
import Foreign.C.Types (CUInt(..))
foreign import ccall unsafe "timeBeginPeriod"
    c_timeBeginPeriod :: CUInt -> IO CUInt
foreign import ccall unsafe "timeEndPeriod"
    c_timeEndPeriod :: CUInt -> IO CUInt
#endif

foreign import ccall unsafe "SDL_SetHint"
    c_sdlSetHint :: Ptr a -> Ptr a -> IO Int

enableHighResTimer :: IO ()
enableHighResTimer = do
    withCString "SDL_TIMER_RESOLUTION" $ \k ->
        withCString "1" $ \v ->
            void $ c_sdlSetHint (castPtr k) (castPtr v)
#if defined(mingw32_HOST_OS)
    void $ c_timeBeginPeriod 1
#endif

disableHighResTimer :: IO ()
disableHighResTimer = do
#if defined(mingw32_HOST_OS)
    void $ c_timeEndPeriod 1
#else
    pure ()
#endif

{-# NOINLINE sqrtLut #-}
sqrtLut :: UV.Vector Word32
sqrtLut = UV.generate 65026 (\i -> round (sqrt (fromIntegral i :: Double)))

joypadKeys :: [(SDL.Scancode, Int)]
joypadKeys =
    [ (SDL.ScancodeZ, 0), (SDL.ScancodeX, 1), (SDL.ScancodeBackspace, 2), (SDL.ScancodeReturn, 3)
    , (SDL.ScancodeRight, 4), (SDL.ScancodeLeft, 5), (SDL.ScancodeUp, 6), (SDL.ScancodeDown, 7)
    , (SDL.ScancodeS, 8), (SDL.ScancodeA, 9)
    ]

data EmuSession = EmuSession
    { sessSavPath :: !FilePath
    , sessCart    :: !Cartridge
    , sessBus     :: !Bus
    , sessCpu     :: !CPU
    }

main :: IO ()
main = do
    args <- getArgs
    let initialRom = case args of
            (p:_) | take 5 p /= "-psn_" -> Just p
            _                           -> Nothing
    runEmulatorApp initialRom

savPathFor :: FilePath -> FilePath
savPathFor path
    | reverse (take 4 (reverse path)) == ".gba" = take (length path - 4) path <> ".sav"
    | otherwise = path <> ".sav"

startSession :: FilePath -> IO (Either String EmuSession)
startSession romPath = do
    res <- loadCartridge romPath
        `catch` (\(e :: SomeException) -> pure (Left (show e)))
    case res of
        Left err -> pure (Left err)
        Right cart -> do
            let savPath = savPathFor romPath
            bus <- newBus cart
            loadSaveFile bus savPath
            cpu <- newCPU cart
            pure (Right (EmuSession savPath cart bus cpu))

setAppWindowIcon :: SDL.Window -> IO ()
setAppWindowIcon (InternalTypes.Window winPtr) =
    unsafeUseAsCString iconRgba64 $ \ptr -> do
        surf <- RawVideo.createRGBSurfaceFrom
            (castPtr ptr)
            64 64
            32
            (64 * 4)
            0x000000FF
            0x0000FF00
            0x00FF0000
            0xFF000000
        when (surf /= nullPtr) $ do
            RawVideo.setWindowIcon winPtr surf
            RawVideo.freeSurface surf

runEmulatorApp :: Maybe FilePath -> IO ()
runEmulatorApp initialRomPath = do
    enableHighResTimer
    SDL.initialize [SDL.InitVideo, SDL.InitAudio]

    let desiredSpec = RawTypes.AudioSpec
            { RawTypes.audioSpecFreq     = 48000
            , RawTypes.audioSpecFormat   = RawEnum.SDL_AUDIO_F32LSB
            , RawTypes.audioSpecChannels = 2
            , RawTypes.audioSpecSilence  = 0
            , RawTypes.audioSpecSamples  = 512
            , RawTypes.audioSpecSize     = 0
            , RawTypes.audioSpecCallback = nullFunPtr
            , RawTypes.audioSpecUserdata = nullPtr
            }
    audioDev <- with desiredSpec $ \specPtr ->
        RawAudio.openAudioDevice nullPtr 0 specPtr nullPtr 0
    when (audioDev > 0) $
        RawAudio.pauseAudioDevice audioDev 0

    window <- SDL.createWindow
        "MonadAdvance"
        SDL.defaultWindow
            { SDL.windowInitialSize = SDL.V2 720 480
            , SDL.windowResizable   = True
            }
    setAppWindowIcon window
    renderer <- SDL.createRenderer window (-1) SDL.defaultRenderer
        { SDL.rendererType = SDL.AcceleratedRenderer }
    SDL.rendererLogicalSize renderer SDL.$= Just (SDL.V2 720 480)

    texture <- SDL.createTexture renderer SDL.ARGB8888 SDL.TextureAccessStreaming (SDL.V2 240 160)
    gridTex <- SDL.createTexture renderer SDL.ARGB8888 SDL.TextureAccessStatic (SDL.V2 720 480)
    SDL.textureBlendMode gridTex SDL.$= SDL.BlendAlphaBlend
    gridPtr <- mallocBytes (720 * 480 * 4)
    let fillGrid !y
            | y == 480 = pure ()
            | otherwise =
                let fillRow !x
                        | x == 720 = pure ()
                        | otherwise = do
                            let !px = if (x `mod` 3 == 2) || (y `mod` 3 == 2)
                                      then 0x1C000000 :: Word32
                                      else 0x00000000 :: Word32
                            pokeElemOff (castPtr gridPtr :: Ptr Word32) (y * 720 + x) px
                            fillRow (x + 1)
                in fillRow 0 >> fillGrid (y + 1)
    fillGrid 0
    gridBytes <- unsafePackCStringLen (gridPtr, 720 * 480 * 4)
    SDL.updateTexture gridTex Nothing gridBytes (720 * 4)
    free gridPtr

    showGridRef    <- newIORef True
    showPerfRef    <- newIORef True
    subTimesRef    <- newIORef (0 :: Word64, 0 :: Word64)
    forceUploadRef <- newIORef True
    sessionRef     <- newIORef Nothing
    menuOpenRef   <- newIORef True
    fileDialogRef <- newIORef Nothing
    statusRef   <- newIORef "DROP A .GBA FILE OR CLICK OPEN ROM"

    let loadRomIntoSession :: FilePath -> IO ()
        loadRomIntoSession path = do
            oldSess <- readIORef sessionRef
            case oldSess of
                Just s  -> writeSaveFile (sessBus s) (sessSavPath s)
                Nothing -> pure ()
            res <- startSession path
            case res of
                Left err -> do
                    writeIORef statusRef ("LOAD FAILED: " <> take 38 err)
                    writeIORef menuOpenRef True
                Right newSess -> do
                    writeIORef forceUploadRef True
                    writeIORef sessionRef (Just newSess)
                    writeIORef menuOpenRef False
                    writeIORef statusRef ("LOADED: " <> gameTitle (sessCart newSess))
                    SDL.windowTitle window SDL.$= ("MonadAdvance - " <> T.pack (gameTitle (sessCart newSess)))

    case initialRomPath of
        Just p  -> loadRomIntoSession p
        Nothing -> pure ()

    fb         <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
    blendInFb  <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
    prevFb     <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
    prevFb2    <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
    outFb      <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
    rbufs      <- newRenderBuffers

    ppuStartVar    <- newEmptyMVar
    ppuDoneVar     <- newMVar ()
    ppuAffSnap     <- UMV.replicate (160 * 4) (0 :: Int32)
    ppuMidDirty    <- newIORef False
    ppuSyncCooldown <- newIORef (0 :: Int)
    ppuSnapVram    <- UMV.replicate 0x18000 (0 :: Word8)
    ppuSnapPal     <- UMV.replicate 0x400 (0 :: Word8)
    ppuSnapOam     <- UMV.replicate 0x400 (0 :: Word8)
    ppuSnapIo      <- UMV.replicate 0x400 (0 :: Word8)
    ppuSnapScalars <- UMV.replicate 64 (0 :: Word64)

    void $ forkOn 1 $ forever $ do
        snapBus <- takeMVar ppuStartVar
        renderDeferredFrame snapBus rbufs fb ppuAffSnap
        putMVar ppuDoneVar ()

    blendStartVar <- newEmptyMVar
    blendDoneVar  <- newMVar (True, 0 :: Word64)
    prevDirtyRef  <- newIORef True

    void $ forkOn 2 $ forever $ do
        () <- takeMVar blendStartVar
        tB0 <- RawTimer.getPerformanceCounter
        let countChanged !i !acc
                | i >= 38400 = pure acc
                | otherwise = do
                    c <- SMV.unsafeRead blendInFb i
                    p <- SMV.unsafeRead prevFb i
                    countChanged (i + 16) (if c /= p then acc + 1 else acc)
        changedSamples <- countChanged 0 (0 :: Int)
        let !isPanning = changedSamples > 360
            perceptualBlend !idx !anyDiff
                | idx == 38400 = pure anyDiff
                | otherwise = do
                    cur   <- SMV.unsafeRead blendInFb idx
                    prev1 <- SMV.unsafeRead prevFb idx
                    prev2 <- SMV.unsafeRead prevFb2 idx
                    if cur == prev1 && prev1 == prev2
                        then do
                            SMV.unsafeWrite outFb idx cur
                            perceptualBlend (idx + 1) anyDiff
                        else do
                            let !cR  = fromIntegral ((cur   `shiftR` 16) .&. 0xFF) :: Int
                                !cG  = fromIntegral ((cur   `shiftR` 8)  .&. 0xFF) :: Int
                                !cB  = fromIntegral (cur   .&. 0xFF) :: Int
                                !p1R = fromIntegral ((prev1 `shiftR` 16) .&. 0xFF) :: Int
                                !p1G = fromIntegral ((prev1 `shiftR` 8)  .&. 0xFF) :: Int
                                !p1B = fromIntegral (prev1 .&. 0xFF) :: Int
                                !p2R = fromIntegral ((prev2 `shiftR` 16) .&. 0xFF) :: Int
                                !p2G = fromIntegral ((prev2 `shiftR` 8)  .&. 0xFF) :: Int
                                !p2B = fromIntegral (prev2 .&. 0xFF) :: Int
                                !diff = abs (cR - p1R) + abs (cG - p1G) + abs (cB - p1B)
                                !(# w0, w1, w2 #)
                                    | isPanning  = (# 14, 2, 0 #)
                                    | diff > 180 = (# 8, 8, 0 #)
                                    | otherwise  = (# 6, 7, 3 #)
                                !oR = UV.unsafeIndex sqrtLut (((cR * cR * w0 + p1R * p1R * w1 + p2R * p2R * w2) + 8) `shiftR` 4)
                                !oG = UV.unsafeIndex sqrtLut (((cG * cG * w0 + p1G * p1G * w1 + p2G * p2G * w2) + 8) `shiftR` 4)
                                !oB = UV.unsafeIndex sqrtLut (((cB * cB * w0 + p1B * p1B * w1 + p2B * p2B * w2) + 8) `shiftR` 4)
                                !outPx = 0xFF000000 .|. (oR `shiftL` 16) .|. (oG `shiftL` 8) .|. oB
                            SMV.unsafeWrite prevFb2 idx prev1
                            SMV.unsafeWrite prevFb idx cur
                            SMV.unsafeWrite outFb idx outPx
                            perceptualBlend (idx + 1) True
        frameDirty <- perceptualBlend 0 False
        wasDirty   <- readIORef prevDirtyRef
        writeIORef prevDirtyRef frameDirty
        tB1 <- RawTimer.getPerformanceCounter
        putMVar blendDoneVar (frameDirty || wasDirty, tB1 - tB0)

    let extractDroppedFile :: SDL.Event -> IO (Maybe FilePath)
        extractDroppedFile ev = case SDL.eventPayload ev of
            SDL.DropEvent (SDL.DropEventData cstr) -> Just <$> peekCString cstr
            _                                      -> pure Nothing

        hasToggleMenu :: [SDL.Event] -> Bool
        hasToggleMenu = any $ \ev -> case SDL.eventPayload ev of
            SDL.KeyboardEvent ke ->
                SDL.keyboardEventKeyMotion ke == SDL.Pressed
                && not (SDL.keyboardEventRepeat ke)
                && SDL.keysymScancode (SDL.keyboardEventKeysym ke) == SDL.ScancodeEscape
            _ -> False

        hasLeftClickRelease :: [SDL.Event] -> Bool
        hasLeftClickRelease = any $ \ev -> case SDL.eventPayload ev of
            SDL.MouseButtonEvent mbe ->
                SDL.mouseButtonEventMotion mbe == SDL.Released
                && SDL.mouseButtonEventButton mbe == SDL.ButtonLeft
            _ -> False

        frameLoop :: Int -> Word64 -> Word64 -> IO ()
        frameLoop frame perfFreq nextDeadline = do
            t0 <- RawTimer.getPerformanceCounter
            events <- SDL.pollEvents
            let toggledPerf = any (\ev -> case SDL.eventPayload ev of
                    SDL.KeyboardEvent ke ->
                        SDL.keyboardEventKeyMotion ke == SDL.Pressed
                        && not (SDL.keyboardEventRepeat ke)
                        && SDL.keysymScancode (SDL.keyboardEventKeysym ke) == SDL.ScancodeP
                    _ -> False) events
            when toggledPerf $ do
                cur <- readIORef showPerfRef
                let !next = not cur
                writeIORef showPerfRef next
                when (not next) $ do
                    ms <- readIORef sessionRef
                    let baseTitle = case ms of
                            Just s  -> "MonadAdvance - " <> T.pack (gameTitle (sessCart s))
                            Nothing -> "MonadAdvance"
                    SDL.windowTitle window SDL.$= baseTitle
            let quit = any (isQuitEvent . SDL.eventPayload) events

            dropped <- concatMap maybeToList <$> mapM extractDroppedFile events
            case dropped of
                (path:_) -> loadRomIntoSession path
                []       -> pure ()

            mFdNow <- readIORef fileDialogRef
            mSess <- readIORef sessionRef
            case (mFdNow, mSess) of
                (Nothing, Just _) | hasToggleMenu events -> do
                    cur <- readIORef menuOpenRef
                    writeIORef menuOpenRef (not cur)
                _ -> pure ()

            menuOpen <- readIORef menuOpenRef
            mSessNow <- readIORef sessionRef

            SDL.rendererDrawColor renderer SDL.$= SDL.V4 20 18 32 255
            SDL.clear renderer

            case mSessNow of
                Just EmuSession{..} -> do
                    when (not menuOpen) $ do
                        () <- takeMVar ppuDoneVar
                        (dirtyFrame, tBlend) <- takeMVar blendDoneVar
                        forceUp <- readIORef forceUploadRef
                        when (dirtyFrame || forceUp) $ do
                            writeIORef forceUploadRef False
                            (texPtr, pitch) <- SDL.lockTexture texture Nothing
                            let !rowBytes   = 240 * 4 :: Int
                                !pitchBytes = fromIntegral pitch :: Int
                            SMV.unsafeWith outFb $ \srcPtr ->
                                if pitchBytes == rowBytes
                                    then copyBytes (castPtr texPtr) srcPtr (rowBytes * 160)
                                    else
                                        let copyRows !y
                                                | y == 160 = pure ()
                                                | otherwise = do
                                                    copyBytes
                                                        (castPtr texPtr `plusPtr` (y * pitchBytes))
                                                        (srcPtr `plusPtr` (y * rowBytes))
                                                        rowBytes
                                                    copyRows (y + 1)
                                        in copyRows 0
                            SDL.unlockTexture texture
                        SMV.unsafeWith fb $ \srcFb ->
                            SMV.unsafeWith blendInFb $ \dstFb ->
                                copyBytes dstFb srcFb (240 * 160 * 4)
                        putMVar blendStartVar ()

                        d0 <- MV.unsafeRead (ioRegs sessBus) 0xBB
                        d1 <- MV.unsafeRead (ioRegs sessBus) 0xC7
                        d2 <- MV.unsafeRead (ioRegs sessBus) 0xD3
                        d3 <- MV.unsafeRead (ioRegs sessBus) 0xDF
                        let hasHBlankDma = any (\c -> testBit c 7 && ((c `shiftR` 4) .&. 3) == 2) [d0, d1, d2, d3]
                        wasDirty <- readIORef ppuMidDirty
                        cool <- readIORef ppuSyncCooldown
                        let !cool' = if hasHBlankDma || wasDirty then 10 else max 0 (cool - 1)
                        writeIORef ppuSyncCooldown cool'
                        if cool' > 0
                            then do
                                writeIORef ppuMidDirty False
                                tCpuPpu <- stepEmulatorFrameSync sessCpu sessBus sessSavPath rbufs fb ppuMidDirty showGridRef events
                                writeIORef subTimesRef (tCpuPpu, tBlend)
                                putMVar ppuDoneVar ()
                            else do
                                let snapBus = sessBus
                                        { vram = ppuSnapVram
                                        , palette = ppuSnapPal
                                        , oam = ppuSnapOam
                                        , ioRegs = ppuSnapIo
                                        , busScalars = ppuSnapScalars
                                        }
                                tCpuPpu <- stepEmulatorFrame sessCpu sessBus snapBus sessSavPath rbufs fb ppuAffSnap ppuMidDirty showGridRef events
                                writeIORef subTimesRef (tCpuPpu, tBlend)
                                wasMidDirty <- readIORef ppuMidDirty
                                if wasMidDirty
                                    then putMVar ppuDoneVar ()
                                    else do
                                        UMV.unsafeCopy ppuSnapVram (vram sessBus)
                                        UMV.unsafeCopy ppuSnapPal (palette sessBus)
                                        UMV.unsafeCopy ppuSnapOam (oam sessBus)
                                        UMV.unsafeCopy ppuSnapIo (ioRegs sessBus)
                                        putMVar ppuStartVar snapBus
                    SDL.copy renderer texture Nothing Nothing
                    showGrid <- readIORef showGridRef
                    when showGrid $
                        SDL.copy renderer gridTex Nothing Nothing
                Nothing -> pure ()

            let showOverlay = menuOpen || case mSessNow of { Nothing -> True; Just _ -> False }
            when showOverlay $ do
                SDL.P (SDL.V2 rawMx rawMy) <- SDL.getAbsoluteMouseLocation
                SDL.V2 winW winH <- SDL.get (SDL.windowSize window)
                mouseBtns <- SDL.getMouseButtons
                let scaleX = fromIntegral (max 1 winW) / 720.0 :: Double
                    scaleY = fromIntegral (max 1 winH) / 480.0 :: Double
                    scale  = min scaleX scaleY
                    offX   = (fromIntegral winW - 720.0 * scale) * 0.5
                    offY   = (fromIntegral winH - 480.0 * scale) * 0.5
                    mx     = round ((fromIntegral rawMx - offX) / scale)
                    my     = round ((fromIntegral rawMy - offY) / scale)
                    inp = UiInput
                        { uiMouseX    = mx
                        , uiMouseY    = my
                        , uiMouseDown = mouseBtns SDL.ButtonLeft
                        , uiClicked   = hasLeftClickRelease events
                        }
                    wheelY = sum
                        [ fromIntegral y
                        | ev <- events
                        , SDL.MouseWheelEvent mwe <- [SDL.eventPayload ev]
                        , let SDL.V2 _ y = SDL.mouseWheelEventPos mwe
                        ]
                    pressedKeys =
                        [ SDL.keysymScancode (SDL.keyboardEventKeysym ke)
                        | ev <- events
                        , SDL.KeyboardEvent ke <- [SDL.eventPayload ev]
                        , SDL.keyboardEventKeyMotion ke == SDL.Pressed
                        ]
                mFd <- readIORef fileDialogRef
                case mFd of
                    Just fdState -> do
                        (nextFd, mChosen, shouldClose) <- drawFileDialog renderer inp wheelY pressedKeys fdState
                        if shouldClose
                            then do
                                writeIORef fileDialogRef Nothing
                                case mChosen of
                                    Just path -> loadRomIntoSession path
                                    Nothing   -> pure ()
                            else writeIORef fileDialogRef (Just nextFd)
                    Nothing -> do
                        let panel = Rect 90 95 540 290
                        drawPanel renderer panel "MONADADVANCE"

                        statusMsg <- readIORef statusRef
                        drawText renderer 114 146 1 (SDL.V4 210 205 240 255) statusMsg

                        openClicked <- drawButton renderer inp (Rect 114 182 230 44) "OPEN ROM..."
                        when openClicked $ do
                            fd <- initFileDialog
                            writeIORef fileDialogRef (Just fd)

                        case mSessNow of
                            Just _ -> do
                                resumeClicked <- drawButton renderer inp (Rect 364 182 230 44) "RESUME (ESC)"
                                when resumeClicked $
                                    writeIORef menuOpenRef False
                            Nothing -> pure ()

                        drawText renderer 114 256 1 (SDL.V4 165 160 195 255) "CONTROLS: Z=A  X=B  ENTER=START  BACKSPACE=SELECT"
                        drawText renderer 114 278 1 (SDL.V4 165 160 195 255) "          A/S=L/R   G=GRID   ESC=MENU"
                        drawText renderer 114 316 1 (SDL.V4 130 125 160 255) "TIP: DRAG AND DROP ANY .GBA FILE ONTO THIS WINDOW"

            tBeforePresent <- RawTimer.getPerformanceCounter
            SDL.present renderer

            case (mSessNow, menuOpen) of
                (Just EmuSession{..}, False) -> do
                    sampleCount <- readSlotInt sessBus slotAudioBufLen
                    writeSlotInt sessBus slotAudioBufLen 0
                    if audioDev > 0
                        then do
                            when (sampleCount > 0) $
                                SMV.unsafeWith (audioBuf sessBus) $ \ptr ->
                                    void $ RawAudio.queueAudio audioDev (castPtr ptr) (fromIntegral (sampleCount * 4))
                            let syncLoop = do
                                    q <- RawAudio.getQueuedAudioSize audioDev
                                    when (q > 24576) $ do
                                        SDL.delay 1
                                        syncLoop
                            syncLoop
                            qNow <- RawAudio.getQueuedAudioSize audioDev
                            let !targetBytes = 16384 :: Int
                                !errBytes    = fromIntegral qNow - targetBytes
                                !adj         = max (-6) (min 6 (errBytes `div` 2048))
                            writeScalarW64 (busScalars sessBus) 22 (fromIntegral (375 - adj))
                            waitUntilDeadline perfFreq nextDeadline
                        else waitUntilDeadline perfFreq nextDeadline
                _ -> waitUntilDeadline perfFreq nextDeadline

            showPerf <- readIORef showPerfRef
            when (showPerf && frame `mod` 30 == 0) $ do
                qDbg <- if audioDev > 0 then RawAudio.getQueuedAudioSize audioDev else pure 0
                (dtC, dtB) <- readIORef subTimesRef
                let !emuMs = (fromIntegral (tBeforePresent - t0) * 1000.0 :: Double) / fromIntegral perfFreq
                    !cMs   = (fromIntegral dtC * 1000.0 :: Double) / fromIntegral perfFreq
                    !bMs   = (fromIntegral dtB * 1000.0 :: Double) / fromIntegral perfFreq
                SDL.windowTitle window SDL.$= T.pack
                    ("EMU:" <> take 4 (show emuMs) <> " (CORE+PPU:" <> take 4 (show cMs) <> " BLEND:" <> take 4 (show bMs) <> ") Q:" <> show qDbg)

            now <- RawTimer.getPerformanceCounter
            let !stepTicks = (perfFreq * 4389) `div` 262144
                !nextTarget =
                    if now > nextDeadline + stepTicks * 2
                        then now + stepTicks
                        else nextDeadline + stepTicks

            if quit then pure () else frameLoop (frame + 1) perfFreq nextTarget

        waitUntilDeadline freq target = do
            now <- RawTimer.getPerformanceCounter
            when (now < target) $ do
                let !remTicks = target - now
                    !remMs    = (remTicks * 1000) `div` freq
                if remMs > 2
                    then do
                        SDL.delay (fromIntegral (remMs - 1))
                        waitUntilDeadline freq target
                    else waitUntilDeadline freq target

    perfFreq0 <- max 1 <$> RawTimer.getPerformanceFrequency
    now0      <- RawTimer.getPerformanceCounter
    frameLoop 0 perfFreq0 (now0 + (perfFreq0 * 4389) `div` 262144)

    finalSess <- readIORef sessionRef
    case finalSess of
        Just EmuSession{..} -> writeSaveFile sessBus sessSavPath
        Nothing             -> pure ()

    SDL.destroyTexture gridTex
    SDL.destroyTexture texture
    SDL.destroyRenderer renderer
    SDL.destroyWindow window
    SDL.quit
    disableHighResTimer

maybeToList :: Maybe a -> [a]
maybeToList (Just x) = [x]
maybeToList Nothing  = []

stepEmulatorFrame
    :: CPU -> Bus -> Bus -> FilePath -> RenderBuffers
    -> SMV.IOVector Word32 -> UMV.IOVector Int32 -> IORef Bool
    -> IORef Bool -> [SDL.Event] -> IO Word64
stepEmulatorFrame cpu bus snapBus savPath rbufs fb affSnap midDirtyRef showGridRef events = do
    tStep0 <- RawTimer.getPerformanceCounter
    writeIORef midDirtyRef False
    let activeLoop !ln
            | ln >= 160 = pure ()
            | otherwise = do
                beginScanlineDeferred cpu bus snapBus rbufs fb affSnap midDirtyRef (fromIntegral ln)
                runCycles cpu bus True 1006
                enterHBlankDeferred cpu bus snapBus rbufs fb affSnap midDirtyRef (fromIntegral ln)
                runCycles cpu bus False 226
                activeLoop (ln + 1)
    activeLoop (0 :: Int)

    updateJoypad bus showGridRef events

    let vblankLoop !ln
            | ln >= 228 = pure ()
            | otherwise = do
                beginScanline cpu bus rbufs fb (fromIntegral ln)
                runCycles cpu bus False 960
                enterHBlank cpu bus rbufs fb (fromIntegral ln)
                runCycles cpu bus False 272
                vblankLoop (ln + 1)
    vblankLoop (160 :: Int)

    dirty <- readIORef (saveDirty bus)
    when (dirty > 0) $
        if dirty == 1
            then writeIORef (saveDirty bus) 0 >> writeSaveFile bus savPath
            else writeIORef (saveDirty bus) (dirty - 1)

    tEndStep <- RawTimer.getPerformanceCounter
    pure (tEndStep - tStep0)

stepEmulatorFrameSync
    :: CPU -> Bus -> FilePath -> RenderBuffers
    -> SMV.IOVector Word32 -> IORef Bool -> IORef Bool -> [SDL.Event] -> IO Word64
stepEmulatorFrameSync cpu bus savPath rbufs fb midDirtyRef showGridRef events = do
    tStep0 <- RawTimer.getPerformanceCounter
    let activeLoop !ln
            | ln >= 160 = pure ()
            | otherwise = do
                beginScanline cpu bus rbufs fb (fromIntegral ln)
                origHook <- readIORef (ppuFlushHook bus)
                writeIORef (ppuFlushHook bus) $ \dot -> do
                    writeIORef midDirtyRef True
                    origHook dot
                runCycles cpu bus True 1006
                writeIORef (ppuFlushHook bus) $ \_ -> writeIORef midDirtyRef True
                enterHBlank cpu bus rbufs fb (fromIntegral ln)
                writeIORef (ppuFlushHook bus) (\_ -> pure ())
                runCycles cpu bus False 226
                activeLoop (ln + 1)
    activeLoop (0 :: Int)

    updateJoypad bus showGridRef events

    let vblankLoop !ln
            | ln >= 228 = pure ()
            | otherwise = do
                beginScanline cpu bus rbufs fb (fromIntegral ln)
                runCycles cpu bus False 960
                enterHBlank cpu bus rbufs fb (fromIntegral ln)
                runCycles cpu bus False 272
                vblankLoop (ln + 1)
    vblankLoop (160 :: Int)

    flushInterval <- readScalarInt (busScalars bus) 12
    when (flushInterval > 0) $ do
        let nextFlush = flushInterval - 1
        writeScalarInt (busScalars bus) 12 nextFlush
        when (nextFlush == 0) $
            writeSaveFile bus savPath

    tEndStep <- RawTimer.getPerformanceCounter
    pure (tEndStep - tStep0)

isQuitEvent :: SDL.EventPayload -> Bool
isQuitEvent SDL.QuitEvent = True
isQuitEvent _             = False

updateJoypad :: Bus -> IORef Bool -> [SDL.Event] -> IO ()
updateJoypad Bus{..} showGridRef events = do
    keyState <- SDL.getKeyboardState
    let pressedScancodes =
            [ SDL.keysymScancode (SDL.keyboardEventKeysym ke)
            | ev <- events
            , SDL.KeyboardEvent ke <- [SDL.eventPayload ev]
            , SDL.keyboardEventKeyMotion ke == SDL.Pressed
            ]
        isDown sc = keyState sc || elem sc pressedScancodes
        val = foldr (\(sc, bitIdx) acc -> if isDown sc then clearBit acc bitIdx else setBit acc bitIdx) (0x03FF :: Word16) joypadKeys
    MV.write ioRegs 0x130 (fromIntegral val :: Word8)
    MV.write ioRegs 0x131 (fromIntegral (val `div` 256) :: Word8)
    keyCntLo <- fromIntegral <$> MV.read ioRegs 0x132 :: IO Word16
    keyCntHi <- fromIntegral <$> MV.read ioRegs 0x133 :: IO Word16
    let keyCnt  = keyCntLo .|. (keyCntHi `shiftL` 8)
        irqEn   = testBit keyCnt 14
        andMode = testBit keyCnt 15
        selMask = keyCnt .&. 0x03FF
        pressed = complement val .&. 0x03FF
        matched = if andMode
                    then selMask /= 0 && (pressed .&. selMask) == selMask
                    else (pressed .&. selMask) /= 0
    when (irqEn && matched) $
        raiseIrqFlag Bus{..} 12
    when (elem SDL.ScancodeG pressedScancodes) $ do
        curGrid <- readIORef showGridRef
        writeIORef showGridRef (not curGrid)


    case cartSensorType of
        SensorSolar -> do
            when (elem SDL.ScancodeLeftBracket pressedScancodes) $ do
                lvl <- readIORef solarLevel
                writeIORef solarLevel (max 0 (lvl - 16))
            when (elem SDL.ScancodeRightBracket pressedScancodes) $ do
                lvl <- readIORef solarLevel
                writeIORef solarLevel (min 255 (lvl + 16))
        SensorGyro -> do
            let gVal
                    | isDown SDL.ScancodeQ = 0x06C0 + 0x0260
                    | isDown SDL.ScancodeW = 0x06C0 - 0x0260
                    | otherwise            = 0x06C0
            writeIORef gyroSample gVal
        SensorTilt -> do
            let tx
                    | isDown SDL.ScancodeJ = 0x03A0 - 0x0140
                    | isDown SDL.ScancodeL = 0x03A0 + 0x0140
                    | otherwise            = 0x03A0
                ty
                    | isDown SDL.ScancodeI = 0x03A0 - 0x0140
                    | isDown SDL.ScancodeK = 0x03A0 + 0x0140
                    | otherwise            = 0x03A0
            writeIORef tiltX tx
            writeIORef tiltY ty
        SensorNone -> pure ()
