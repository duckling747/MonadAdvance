{-# LANGUAGE OverloadedStrings, RecordWildCards #-}

module Main (main) where


import Cartridge (Cartridge(..), SensorType(..), loadCartridge)
import CPU.Core (newCPU, stepCPU)
import Data.Bits ((.&.), (.|.), clearBit, complement, setBit, shiftL, shiftR, testBit)
import Data.ByteString.Unsafe (unsafePackCStringLen)
import Foreign.Marshal.Alloc (mallocBytes, free)
import Control.Monad (when, void)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Vector.Storable.Mutable qualified as SMV
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32)
import Foreign.Marshal.Utils (with)
import Foreign.Storable (pokeElemOff)
import Foreign.Ptr (Ptr, castPtr, nullFunPtr, nullPtr)
import Memory.Bus (readScalarInt, writeScalarInt)
import Memory.Bus (halted, Bus(..), loadSaveFile, newBus, raiseIrqFlag, writeSaveFile, stepTimers)
import PPU.PPU (beginScanline, enterHBlank)
import PPU.Render (newRenderBuffers)
import SDL qualified
import SDL.Raw.Audio qualified as RawAudio
import SDL.Raw.Enum qualified as RawEnum
import SDL.Raw.Types qualified as RawTypes
import System.Environment (getArgs)

main :: IO ()
main = do
    args <- getArgs
    case args of
        [romPath] -> do
            result <- loadCartridge romPath
            case result of
                Left err   -> putStrLn ("Error: " <> err)
                Right cart -> runSdlEmulator (savPathFor romPath) cart
        _ -> putStrLn "Usage: cabal run monadadvance -- <path-to-rom.gba>"

savPathFor :: FilePath -> FilePath
savPathFor path
    | reverse (take 4 (reverse path)) == ".gba" = take (length path - 4) path <> ".sav"
    | otherwise = path <> ".sav"

runSdlEmulator :: FilePath -> Cartridge -> IO ()
runSdlEmulator savPath cart = do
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
    putStrLn ("SDL2 Audio Device ID: " <> show audioDev)
    when (audioDev > 0) $
        RawAudio.pauseAudioDevice audioDev 0

    window <- SDL.createWindow
        "MonadAdvance"
        SDL.defaultWindow { SDL.windowInitialSize = SDL.V2 720 480 }
    renderer <- SDL.createRenderer window (-1) SDL.defaultRenderer
        { SDL.rendererType = SDL.AcceleratedRenderer }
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
    showGridRef <- newIORef True

    bus   <- newBus cart
    loadSaveFile bus savPath
    cpu   <- newCPU cart
    fb    <- SMV.replicate (240 * 160) (0xFF000000 :: Word32)
    prevFb <- SMV.replicate (240 * 160) 0
    prevFb2 <- SMV.replicate (240 * 160) 0
    rbufs <- newRenderBuffers
    fbBytesPtr <- mallocBytes (240 * 160 * 4)
    fbBytes    <- unsafePackCStringLen (fbBytesPtr, 240 * 160 * 4)

    let frameLoop :: Int -> IO ()
        frameLoop frame = do
            frameStart <- SDL.ticks
            let activeLoop !ln
                    | ln >= 160 = pure ()
                    | otherwise = do
                        beginScanline cpu bus rbufs fb (fromIntegral ln)
                        runLine True 1006
                        enterHBlank cpu bus rbufs fb (fromIntegral ln)
                        runLine False 226
                        activeLoop (ln + 1)
            activeLoop (0 :: Int)

            events <- SDL.pollEvents
            let quit = any (isQuitEvent . SDL.eventPayload) events
            updateJoypad bus showGridRef events

            let vblankLoop !ln
                    | ln >= 228 = pure ()
                    | otherwise = do
                        beginScanline cpu bus rbufs fb (fromIntegral ln)
                        runLine False 960
                        enterHBlank cpu bus rbufs fb (fromIntegral ln)
                        runLine False 272
                        vblankLoop (ln + 1)
            vblankLoop (160 :: Int)

            dirty <- readIORef (saveDirty bus)
            when (dirty > 0) $
                if dirty == 1
                    then writeIORef (saveDirty bus) 0 >> writeSaveFile bus savPath
                    else writeIORef (saveDirty bus) (dirty - 1)

            -- Neuro-perceptual 3-frame contrast-masked Gamma 2.0 temporal filter
            let countChanged !i !acc
                    | i >= 38400 = pure acc
                    | otherwise = do
                        c <- SMV.unsafeRead fb i
                        p <- SMV.unsafeRead prevFb i
                        countChanged (i + 16) (if c /= p then acc + 1 else acc)
            changedSamples <- countChanged 0 (0 :: Int)
            let !isPanning = changedSamples > 360

            let perceptualBlend !idx
                    | idx == 38400 = pure ()
                    | otherwise = do
                        cur   <- SMV.unsafeRead fb idx
                        prev1 <- SMV.unsafeRead prevFb idx
                        prev2 <- SMV.unsafeRead prevFb2 idx
                        SMV.unsafeWrite prevFb2 idx prev1
                        SMV.unsafeWrite prevFb idx cur
                        let !outPx
                                | cur == prev1 && prev1 == prev2 = cur
                                | otherwise =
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
                                        (!w0, !w1, !w2)
                                            | isPanning = (0.875 :: Double, 0.125 :: Double, 0.0 :: Double)
                                            | diff > 180 = (0.5, 0.5, 0.0)
                                            | otherwise = (0.375, 0.4375, 0.1875)
                                        !oR = round (sqrt (fromIntegral (cR * cR) * w0 + fromIntegral (p1R * p1R) * w1 + fromIntegral (p2R * p2R) * w2)) :: Word32
                                        !oG = round (sqrt (fromIntegral (cG * cG) * w0 + fromIntegral (p1G * p1G) * w1 + fromIntegral (p2G * p2G) * w2)) :: Word32
                                        !oB = round (sqrt (fromIntegral (cB * cB) * w0 + fromIntegral (p1B * p1B) * w1 + fromIntegral (p2B * p2B) * w2)) :: Word32
                                    in 0xFF000000 .|. (oR `shiftL` 16) .|. (oG `shiftL` 8) .|. oB
                        pokeElemOff (castPtr fbBytesPtr :: Ptr Word32) idx outPx
                        perceptualBlend (idx + 1)
            perceptualBlend 0
            SDL.updateTexture texture Nothing fbBytes (240 * 4)
            SDL.clear renderer
            SDL.copy renderer texture Nothing Nothing
            showGrid <- readIORef showGridRef
            when showGrid $
                SDL.copy renderer gridTex Nothing Nothing
            SDL.present renderer

            -- Drain audio samples strictly every frame (zero-copy Storable buffer)
            sampleCount <- readIORef (audioBufLen bus)
            writeIORef (audioBufLen bus) 0

            if audioDev > 0
                then do
                    when (sampleCount > 0) $
                        SMV.unsafeWith (audioBuf bus) $ \ptr ->
                            void $ RawAudio.queueAudio audioDev (castPtr ptr) (fromIntegral (sampleCount * 4))
                    -- Dynamic Rate Control (DRC): steer audio resampling ratio to lock 59.73 Hz GBA to 48 kHz DAC
                    writeIORef (audioRateNum bus) 375
                    let syncLoop = do
                            q <- RawAudio.getQueuedAudioSize audioDev
                            when (q > 32768) $ do
                                SDL.delay 1
                                syncLoop
                    syncLoop
                else do
                    frameEnd <- SDL.ticks
                    let elapsed = frameEnd - frameStart
                    when (elapsed < 16) $
                        SDL.delay (16 - elapsed)

            if quit then pure () else frameLoop (frame + 1)

        runLine :: Bool -> Int -> IO ()
        runLine isDraw totalCycles = go totalCycles 0
          where
            go remaining acc
                | remaining <= 0 =
                    when (acc > 0) $ void $ stepTimers bus (fromIntegral acc)
                | otherwise = do
                    stalls <- readScalarInt (busScalars bus) 11
                    if stalls > 0
                        then do
                            let takeStall = min remaining stalls
                                acc'      = acc + takeStall
                            writeScalarInt (busScalars bus) 11 (stalls - takeStall)
                            if acc' >= 16
                                then do
                                    _ <- stepTimers bus (fromIntegral acc')
                                    go (remaining - takeStall) 0
                                else go (remaining - takeStall) acc'
                        else do
                            isHalted <- readIORef (halted bus)
                            if isHalted
                                then void $ stepTimers bus (fromIntegral (acc + remaining))
                                else do
                                    when isDraw $ writeScalarInt (busScalars bus) 13 (totalCycles - remaining)
                                    stepCPU cpu bus
                                    okInt <- readScalarInt (busScalars bus) 14
                                    cycles <- readScalarInt (busScalars bus) 15
                                    if okInt == 0
                                        then when (acc > 0) $ void $ stepTimers bus (fromIntegral acc)
                                        else do
                                            let used = max 1 cycles
                                                acc' = acc + used
                                            if acc' >= 16
                                                then do
                                                    _ <- stepTimers bus (fromIntegral acc')
                                                    go (remaining - used) 0
                                                else go (remaining - used) acc'

    frameLoop 0
    writeSaveFile bus savPath
    SDL.destroyTexture gridTex
    SDL.destroyTexture texture
    SDL.destroyRenderer renderer
    SDL.destroyWindow window
    free fbBytesPtr
    SDL.quit

isQuitEvent :: SDL.EventPayload -> Bool
isQuitEvent SDL.QuitEvent = True
isQuitEvent _             = False

-- | Poll live keyboard state + latch any KeyDown events from this frame so fast taps never drop.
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
        keys =
            [ (SDL.ScancodeZ,         0) -- A
            , (SDL.ScancodeX,         1) -- B
            , (SDL.ScancodeBackspace, 2) -- Select
            , (SDL.ScancodeReturn,    3) -- Start
            , (SDL.ScancodeRight,     4) -- Right
            , (SDL.ScancodeLeft,      5) -- Left
            , (SDL.ScancodeUp,        6) -- Up
            , (SDL.ScancodeDown,      7) -- Down
            , (SDL.ScancodeS,         8) -- R
            , (SDL.ScancodeA,         9) -- L
            ]
        val = foldr (\(sc, bitIdx) acc -> if isDown sc then clearBit acc bitIdx else setBit acc bitIdx) (0x03FF :: Word16) keys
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
