module Cartridge
    ( Cartridge(..)
    , SaveType(..)
    , SensorType(..)
    , loadCartridge
    ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Control.Monad.ST (runST)
import Data.Array.Byte (ByteArray(..))
import Data.ByteString.Internal (toForeignPtr)
import Data.Primitive.ByteArray (copyPtrToMutableByteArray, newByteArray, unsafeFreezeByteArray)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Ptr (Ptr, plusPtr)
import System.IO.Unsafe (unsafePerformIO)
import Data.Word (Word8)
import System.IO.MMap (mmapFileByteString)

data SaveType
    = SaveNone
    | SaveSRAM
    | SaveFlash64K
    | SaveFlash128K
    | SaveEEPROM
    deriving (Show, Eq)

data SensorType
    = SensorNone
    | SensorSolar
    | SensorGyro
    | SensorTilt
    deriving (Show, Eq)

-- | Immutable representation of a loaded GBA Game Pak ROM.
data Cartridge = Cartridge
    { gameTitle  :: String
    , gameCode   :: String
    , saveType   :: SaveType
    , sensorType :: SensorType
    , romData    :: {-# UNPACK #-} !ByteArray
    } deriving (Show)

detectSaveType :: ByteString -> SaveType
detectSaveType raw
    | BS8.pack "EEPROM_V"   `BS.isInfixOf` raw = SaveEEPROM
    | BS8.pack "FLASH1M_V"  `BS.isInfixOf` raw = SaveFlash128K
    | BS8.pack "FLASH512_V" `BS.isInfixOf` raw = SaveFlash64K
    | BS8.pack "FLASH_V"    `BS.isInfixOf` raw = SaveFlash64K
    | BS8.pack "SRAM_F_V"   `BS.isInfixOf` raw = SaveSRAM
    | BS8.pack "SRAM_V"     `BS.isInfixOf` raw = SaveSRAM
    | otherwise                                = SaveSRAM

detectSensorType :: String -> SensorType
detectSensorType code = case take 3 code of
    "U3I" -> SensorSolar
    "U32" -> SensorSolar
    "U33" -> SensorSolar
    "RZW" -> SensorGyro
    "KYG" -> SensorTilt
    "KHP" -> SensorTilt
    _     -> SensorNone

-- | Pure function: validates and parses raw ROM bytes into a Cartridge.
parseCartridge :: ByteString -> Either String Cartridge
parseCartridge raw
    | BS.length raw < 0xC0 = Left "ROM is smaller than the 192-byte GBA header."
    | otherwise =
        let code = readAscii 0xAC 4
        in Right Cartridge
            { gameTitle  = readAscii 0xA0 12
            , gameCode   = code
            , saveType   = detectSaveType raw
            , sensorType = detectSensorType code
            , romData    = unsafePerformIO $ do
                let (fp, off, len) = toForeignPtr raw
                withForeignPtr fp $ \ptr -> pure $ runST $ do
                    mba <- newByteArray len
                    copyPtrToMutableByteArray mba 0 (ptr `plusPtr` off :: Ptr Word8) len
                    unsafeFreezeByteArray mba
            }
  where
    readAscii :: Int -> Int -> String
    readAscii offset len =
        takeWhile (/= '\0') . BS8.unpack . BS.take len $ BS.drop offset raw

-- | IO boundary: reads the ROM file from disk and passes it to our pure parser.
loadCartridge :: FilePath -> IO (Either String Cartridge)
loadCartridge path = do
    bytes <- mmapFileByteString path Nothing
    pure (parseCartridge bytes)
