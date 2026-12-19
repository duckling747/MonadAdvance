{-# LANGUAGE BangPatterns, RecordWildCards, StrictData #-}

module Memory.Save
    ( loadSaveFile
    , writeSaveFile
    , flushPendingEeprom6Bit
    , writeEepromBit
    , writeGpio16
    ) where

import Cartridge (SensorType(..))
import Control.Exception (SomeException, catch)
import Control.Monad (forM_, when)
import Data.Bits ((.&.), (.|.), clearBit, complement, setBit, shiftL, shiftR, testBit)
import Data.ByteString qualified as BS
import Data.IORef (readIORef, writeIORef)
import Data.Time.Calendar (toGregorian)
import Data.Time.Calendar.WeekDate (toWeekDate)
import Data.Time.Clock (getCurrentTime)
import Data.Time.LocalTime (getCurrentTimeZone, localDay, localTimeOfDay, todHour, todMin, todSec, utcToLocalTime)
import Data.Vector.Unboxed.Mutable qualified as MV
import Data.Word (Word8, Word16, Word32, Word64)
import Memory.Types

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
