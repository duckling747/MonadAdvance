{-# LANGUAGE OverloadedStrings, BangPatterns #-}

module UI
    ( UiInput(..)
    , Rect(..)
    , pointInRect
    , drawPanel
    , drawButton
    , drawText
    , FileDialogState
    , initFileDialog
    , drawFileDialog
    ) where

import Control.Exception (SomeException, catch)
import Control.Monad (foldM, when)
import Data.Bits (testBit)
import Data.Char (ord, toLower, toUpper)
import Data.Foldable (forM_)
import Data.List (isSuffixOf, sortOn)
import System.Directory (doesDirectoryExist, getCurrentDirectory, listDirectory)
import System.FilePath ((</>), isDrive, pathSeparator, takeDirectory)
import Data.Word (Word8)
import Foreign.C.Types (CInt)
import SDL qualified

data Rect = Rect
    { rectX :: !CInt
    , rectY :: !CInt
    , rectW :: !CInt
    , rectH :: !CInt
    } deriving (Eq, Show)

data UiInput = UiInput
    { uiMouseX   :: !CInt
    , uiMouseY   :: !CInt
    , uiMouseDown :: !Bool
    , uiClicked  :: !Bool
    } deriving (Eq, Show)

pointInRect :: CInt -> CInt -> Rect -> Bool
pointInRect px py (Rect x y w h) =
    px >= x && px < x + w && py >= y && py < y + h

toSdlRect :: Rect -> SDL.Rectangle CInt
toSdlRect (Rect x y w h) = SDL.Rectangle (SDL.P (SDL.V2 x y)) (SDL.V2 w h)

drawPanel :: SDL.Renderer -> Rect -> String -> IO ()
drawPanel r box@(Rect x y w _h) title = do
    SDL.rendererDrawBlendMode r SDL.$= SDL.BlendAlphaBlend
    -- Backdrop shadow & card fill
    SDL.rendererDrawColor r SDL.$= SDL.V4 12 12 18 235
    SDL.fillRect r (Just (toSdlRect box))
    -- Header bar
    SDL.rendererDrawColor r SDL.$= SDL.V4 58 46 112 255
    SDL.fillRect r (Just (toSdlRect (Rect x y w 32)))
    -- Border
    SDL.rendererDrawColor r SDL.$= SDL.V4 115 95 195 255
    SDL.drawRect r (Just (toSdlRect box))
    drawText r (x + 12) (y + 8) 2 (SDL.V4 245 245 255 255) title

-- | Draws a clickable button and returns True if clicked this frame.
drawButton :: SDL.Renderer -> UiInput -> Rect -> String -> IO Bool
drawButton r inp box@(Rect x y w h) label = do
    let hovered = pointInRect (uiMouseX inp) (uiMouseY inp) box
        pressed = hovered && uiMouseDown inp
        bg = if pressed then SDL.V4 75 58 145 255
             else if hovered then SDL.V4 98 78 180 255
             else SDL.V4 64 52 120 255
        border = if hovered then SDL.V4 195 180 255 255
                 else SDL.V4 125 108 200 255
    SDL.rendererDrawColor r SDL.$= bg
    SDL.fillRect r (Just (toSdlRect box))
    SDL.rendererDrawColor r SDL.$= border
    SDL.drawRect r (Just (toSdlRect box))
    let scale = 2 :: CInt
        textW = fromIntegral (length label) * 8 * scale
        tx = x + max 8 ((w - textW) `div` 2)
        ty = y + max 4 ((h - 8 * scale) `div` 2)
    drawText r tx ty scale (SDL.V4 255 255 255 255) label
    pure (hovered && uiClicked inp)

drawText :: SDL.Renderer -> CInt -> CInt -> CInt -> SDL.V4 Word8 -> String -> IO ()
drawText r startX startY scale color str = do
    SDL.rendererDrawColor r SDL.$= color
    let go !_ [] = pure ()
        go !cx (ch:cs) = do
            drawGlyph cx startY (glyphRows (toUpper ch))
            go (cx + 8 * scale) cs
        drawGlyph !gx !gy rows =
            forM_ (zip ([0..7] :: [Int]) rows) $ \(ry, rowBits) ->
                forM_ [0..7] $ \rx ->
                    when (testBit rowBits (7 - rx)) $ do
                        let px = gx + fromIntegral rx * scale
                            py = gy + fromIntegral ry * scale
                        SDL.fillRect r (Just (SDL.Rectangle (SDL.P (SDL.V2 px py)) (SDL.V2 scale scale)))
    go startX str

-- Compact 8x8 uppercase ASCII bitmap font
glyphRows :: Char -> [Word8]
glyphRows c = case c of
    'A' -> [0x18,0x3C,0x66,0x66,0x7E,0x66,0x66,0x00]
    'B' -> [0x7C,0x66,0x66,0x7C,0x66,0x66,0x7C,0x00]
    'C' -> [0x3C,0x66,0x60,0x60,0x60,0x66,0x3C,0x00]
    'D' -> [0x78,0x6C,0x66,0x66,0x66,0x6C,0x78,0x00]
    'E' -> [0x7E,0x60,0x60,0x78,0x60,0x60,0x7E,0x00]
    'F' -> [0x7E,0x60,0x60,0x78,0x60,0x60,0x60,0x00]
    'G' -> [0x3C,0x66,0x60,0x6E,0x66,0x66,0x3E,0x00]
    'H' -> [0x66,0x66,0x66,0x7E,0x66,0x66,0x66,0x00]
    'I' -> [0x3C,0x18,0x18,0x18,0x18,0x18,0x3C,0x00]
    'J' -> [0x1E,0x0C,0x0C,0x0C,0x0C,0x6C,0x38,0x00]
    'K' -> [0x66,0x6C,0x78,0x70,0x78,0x6C,0x66,0x00]
    'L' -> [0x60,0x60,0x60,0x60,0x60,0x60,0x7E,0x00]
    'M' -> [0x63,0x77,0x7F,0x6B,0x63,0x63,0x63,0x00]
    'N' -> [0x66,0x76,0x7E,0x7E,0x6E,0x66,0x66,0x00]
    'O' -> [0x3C,0x66,0x66,0x66,0x66,0x66,0x3C,0x00]
    'P' -> [0x7C,0x66,0x66,0x7C,0x60,0x60,0x60,0x00]
    'Q' -> [0x3C,0x66,0x66,0x66,0x6A,0x6C,0x36,0x00]
    'R' -> [0x7C,0x66,0x66,0x7C,0x6C,0x66,0x66,0x00]
    'S' -> [0x3C,0x66,0x60,0x3C,0x06,0x66,0x3C,0x00]
    'T' -> [0x7E,0x18,0x18,0x18,0x18,0x18,0x18,0x00]
    'U' -> [0x66,0x66,0x66,0x66,0x66,0x66,0x3C,0x00]
    'V' -> [0x66,0x66,0x66,0x66,0x66,0x3C,0x18,0x00]
    'W' -> [0x63,0x63,0x63,0x6B,0x7F,0x77,0x63,0x00]
    'X' -> [0x66,0x66,0x3C,0x18,0x3C,0x66,0x66,0x00]
    'Y' -> [0x66,0x66,0x66,0x3C,0x18,0x18,0x18,0x00]
    'Z' -> [0x7E,0x06,0x0C,0x18,0x30,0x60,0x7E,0x00]
    '0' -> [0x3C,0x66,0x6E,0x76,0x66,0x66,0x3C,0x00]
    '1' -> [0x18,0x38,0x18,0x18,0x18,0x18,0x7E,0x00]
    '2' -> [0x3C,0x66,0x06,0x1C,0x30,0x60,0x7E,0x00]
    '3' -> [0x3C,0x66,0x06,0x1C,0x06,0x66,0x3C,0x00]
    '4' -> [0x0C,0x1C,0x3C,0x6C,0x7E,0x0C,0x0C,0x00]
    '5' -> [0x7E,0x60,0x7C,0x06,0x06,0x66,0x3C,0x00]
    '6' -> [0x1C,0x30,0x60,0x7C,0x66,0x66,0x3C,0x00]
    '7' -> [0x7E,0x66,0x06,0x0C,0x18,0x18,0x18,0x00]
    '8' -> [0x3C,0x66,0x66,0x3C,0x66,0x66,0x3C,0x00]
    '9' -> [0x3C,0x66,0x66,0x3E,0x06,0x0C,0x38,0x00]
    '.' -> [0x00,0x00,0x00,0x00,0x00,0x18,0x18,0x00]
    ',' -> [0x00,0x00,0x00,0x00,0x00,0x18,0x18,0x30]
    ':' -> [0x00,0x18,0x18,0x00,0x18,0x18,0x00,0x00]
    '-' -> [0x00,0x00,0x00,0x7E,0x00,0x00,0x00,0x00]
    '/' -> [0x02,0x06,0x0C,0x18,0x30,0x60,0x40,0x00]
    '\\' ->[0x40,0x60,0x30,0x18,0x0C,0x06,0x02,0x00]
    '(' -> [0x0C,0x18,0x30,0x30,0x30,0x18,0x0C,0x00]
    ')' -> [0x30,0x18,0x0C,0x0C,0x0C,0x18,0x30,0x00]
    '[' -> [0x3C,0x30,0x30,0x30,0x30,0x30,0x3C,0x00]
    ']' -> [0x3C,0x0C,0x0C,0x0C,0x0C,0x0C,0x3C,0x00]
    '_' -> [0x00,0x00,0x00,0x00,0x00,0x00,0x7E,0x00]
    '=' -> [0x00,0x00,0x7E,0x00,0x7E,0x00,0x00,0x00]
    '+' -> [0x00,0x18,0x18,0x7E,0x18,0x18,0x00,0x00]
    '!' -> [0x18,0x18,0x18,0x18,0x18,0x00,0x18,0x00]
    ' ' -> [0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00]
    _ | ord c < 32 -> [0x00,0x00,0x00,0x00,0x00,0x00,0x00,0x00]
    _   -> [0x7E,0x42,0x42,0x42,0x42,0x42,0x7E,0x00]

data FileEntry = FileEntry
    { feName  :: !String
    , fePath  :: !FilePath
    , feIsDir :: !Bool
    } deriving (Eq, Show)

data FileDialogState = FileDialogState
    { fdDir      :: !FilePath
    , fdEntries  :: ![FileEntry]
    , fdSelected :: !Int
    , fdScroll   :: !Int
    } deriving (Eq, Show)

initFileDialog :: IO FileDialogState
initFileDialog = getCurrentDirectory >>= refreshFileDialog

detectDriveEntries :: IO [FileEntry]
detectDriveEntries = do
    let letters = [ [c, ':', '\\'] | c <- ['A'..'Z'] ]
    existing <- foldM (\acc drv -> do
        ok <- doesDirectoryExist drv `catch` (\(_ :: SomeException) -> pure False)
        pure (if ok then FileEntry drv drv True : acc else acc)) [] letters
    pure (reverse existing)

refreshFileDialog :: FilePath -> IO FileDialogState
refreshFileDialog dir = do
    rawNames <- listDirectory dir `catch` (\(_ :: SomeException) -> pure [])
    entries <- foldM (\acc name -> do
        let full = dir </> name
        isDir <- doesDirectoryExist full `catch` (\(_ :: SomeException) -> pure False)
        if isDir || ".gba" `isSuffixOf` map toLower name
            then pure (FileEntry name full isDir : acc)
            else pure acc) [] rawNames
    let sorted = sortOn (\e -> (not (feIsDir e), map toLower (feName e))) entries
        parent = takeDirectory dir
        withParent
            | parent /= dir = FileEntry ".." parent True : sorted
            | isDrive dir && pathSeparator == '\\' = FileEntry "[DRIVES]" "" True : sorted
            | otherwise = sorted
    pure FileDialogState
        { fdDir      = dir
        , fdEntries  = withParent
        , fdSelected = 0
        , fdScroll   = 0
        }

openDriveList :: IO FileDialogState
openDriveList = do
    drives <- detectDriveEntries
    pure FileDialogState
        { fdDir      = "DRIVES"
        , fdEntries  = drives
        , fdSelected = 0
        , fdScroll   = 0
        }

drawFileDialog
    :: SDL.Renderer
    -> UiInput
    -> Int
    -> [SDL.Scancode]
    -> FileDialogState
    -> IO (FileDialogState, Maybe FilePath, Bool)
drawFileDialog r inp wheelY pressedKeys st0 = do
    let panel = Rect 60 45 600 390
        listRect@(Rect lx ly lw _lh) = Rect 76 116 568 264
        rowH = 24 :: CInt
        visibleRows = 11 :: Int
        total = length (fdEntries st0)

    drawPanel r panel "SELECT GBA ROM"

    let dirStr = let s = fdDir st0 in if length s > 50 then "..." <> drop (length s - 47) s else s
    drawText r 76 86 1 (SDL.V4 175 170 215 255) dirStr

    upClicked <- drawButton r inp (Rect 500 78 64 26) "UP"
    cancelClicked <- drawButton r inp (Rect 572 78 72 26) "ESC"

    SDL.rendererDrawColor r SDL.$= SDL.V4 18 16 30 255
    SDL.fillRect r (Just (toSdlRect listRect))
    SDL.rendererDrawColor r SDL.$= SDL.V4 95 80 165 255
    SDL.drawRect r (Just (toSdlRect listRect))

    let keyDelta
            | elem SDL.ScancodeUp pressedKeys   = -1
            | elem SDL.ScancodeDown pressedKeys = 1
            | otherwise                         = 0
        sel1 = max 0 (min (max 0 (total - 1)) (fdSelected st0 + keyDelta))
        scr1 = max 0 (min (max 0 (total - visibleRows)) (fdScroll st0 - wheelY))
        scr2 = if sel1 < scr1 then sel1
               else if sel1 >= scr1 + visibleRows then sel1 - visibleRows + 1
               else scr1

    let visibleSlice = take visibleRows (drop scr2 (zip [0..] (fdEntries st0)))
    (hoveredIdx, clickedEntry) <- foldM
        (\(hAcc, cAcc) (idx, entry) -> do
            let rowIdx = fromIntegral (idx - scr2) :: CInt
                rBox = Rect (lx + 2) (ly + 2 + rowIdx * rowH) (lw - 4) (rowH - 2)
                isHov = pointInRect (uiMouseX inp) (uiMouseY inp) rBox
                isSel = idx == sel1
            when (isSel || isHov) $ do
                SDL.rendererDrawColor r SDL.$=
                    if isHov then SDL.V4 92 74 170 255 else SDL.V4 64 52 120 255
                SDL.fillRect r (Just (toSdlRect rBox))
            let prefix = if feIsDir entry then "[DIR] " else "      "
                col = if feIsDir entry
                      then SDL.V4 150 235 205 255
                      else SDL.V4 240 240 255 255
                label = take 64 (prefix <> feName entry)
            drawText r (lx + 8) (ly + 8 + rowIdx * rowH) 1 col label
            let nextH = if isHov then Just idx else hAcc
                nextC = if isHov && uiClicked inp then Just entry else cAcc
            pure (nextH, nextC)
        )
        (Nothing, Nothing)
        visibleSlice

    let sel2 = maybe sel1 id hoveredIdx
        st1  = st0 { fdSelected = sel2, fdScroll = scr2 }

    openBtnClicked <- drawButton r inp (Rect 484 390 160 32) "OPEN"

    let activateEntry :: FileEntry -> IO (FileDialogState, Maybe FilePath, Bool)
        activateEntry ent
            | feIsDir ent && null (fePath ent) = do
                nextSt <- openDriveList
                pure (nextSt, Nothing, False)
            | feIsDir ent = do
                nextSt <- refreshFileDialog (fePath ent)
                pure (nextSt, Nothing, False)
            | otherwise = pure (st1, Just (fePath ent), True)

    if cancelClicked || elem SDL.ScancodeEscape pressedKeys
        then pure (st1, Nothing, True)
        else if upClicked || elem SDL.ScancodeBackspace pressedKeys
            then do
                let cur = fdDir st1
                    parent = takeDirectory cur
                if cur == "DRIVES"
                    then pure (st1, Nothing, False)
                    else if parent /= cur
                        then do
                            nextSt <- refreshFileDialog parent
                            pure (nextSt, Nothing, False)
                        else if isDrive cur && pathSeparator == '\\'
                            then do
                                nextSt <- openDriveList
                                pure (nextSt, Nothing, False)
                            else pure (st1, Nothing, False)
            else case clickedEntry of
                Just ent -> activateEntry ent
                Nothing

                    | (openBtnClicked || elem SDL.ScancodeReturn pressedKeys) && sel2 < total ->
                        activateEntry (fdEntries st1 !! sel2)
                    | otherwise -> pure (st1, Nothing, False)
