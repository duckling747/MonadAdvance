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

saveTypeOverrides :: [(String, SaveType)]
saveTypeOverrides =
    -- 128KB Flash (Macronix)
    [ ("AXVE", SaveFlash128K), ("AXVP", SaveFlash128K), ("AXVJ", SaveFlash128K) -- Pokemon Ruby
    , ("AXPE", SaveFlash128K), ("AXPP", SaveFlash128K), ("AXPJ", SaveFlash128K) -- Pokemon Sapphire
    , ("BPEE", SaveFlash128K), ("BPEP", SaveFlash128K), ("BPEJ", SaveFlash128K) -- Pokemon Emerald
    , ("BPRE", SaveFlash128K), ("BPRP", SaveFlash128K), ("BPRJ", SaveFlash128K) -- Pokemon FireRed
    , ("BPGE", SaveFlash128K), ("BPGP", SaveFlash128K), ("BPGJ", SaveFlash128K) -- Pokemon LeafGreen
    , ("AX4E", SaveFlash128K), ("AX4P", SaveFlash128K), ("AX4J", SaveFlash128K) -- Super Mario Advance 4
    , ("AE7E", SaveFlash128K), ("AE7J", SaveFlash128K)                           -- e-Reader
    , ("A2YE", SaveFlash128K), ("A2YP", SaveFlash128K), ("A2YJ", SaveFlash128K) -- Top Gun: Combat Zones
    , ("B86E", SaveFlash128K), ("B86P", SaveFlash128K), ("B86J", SaveFlash128K) -- Pokemon Mystery Dungeon
    -- 64KB Flash (Panasonic / Sanyo / Atmel)
    , ("AGSE", SaveFlash64K),  ("AGSP", SaveFlash64K),  ("AGSJ", SaveFlash64K)  -- Golden Sun
    , ("AGFE", SaveFlash64K),  ("AGFP", SaveFlash64K),  ("AGFJ", SaveFlash64K)  -- Golden Sun: The Lost Age
    , ("AWRE", SaveFlash64K),  ("AWRP", SaveFlash64K),  ("AWRJ", SaveFlash64K)  -- Advance Wars
    , ("AW2E", SaveFlash64K),  ("AW2P", SaveFlash64K),  ("AW2J", SaveFlash64K)  -- Advance Wars 2
    , ("AE7E", SaveFlash128K)
    , ("B4WE", SaveFlash64K),  ("B4WP", SaveFlash64K),  ("B4WJ", SaveFlash64K)  -- Mega Man Battle Network 4
    , ("BRBE", SaveFlash64K),  ("BRBP", SaveFlash64K),  ("BRBJ", SaveFlash64K)  -- Mega Man Battle Network 5
    , ("BR5E", SaveFlash64K),  ("BR5P", SaveFlash64K),  ("BR5J", SaveFlash64K)  -- Mega Man Battle Network 6
    -- SRAM (32KB)
    , ("AMTE", SaveSRAM),      ("AMTP", SaveSRAM),      ("AMTJ", SaveSRAM)      -- Metroid Fusion
    , ("BMXE", SaveSRAM),      ("BMXP", SaveSRAM),      ("BMXJ", SaveSRAM)      -- Metroid: Zero Mission
    , ("AE7J", SaveFlash128K)
    , ("AFEE", SaveSRAM),      ("AFEP", SaveSRAM),      ("AFEJ", SaveSRAM)      -- Fire Emblem
    , ("BE8E", SaveSRAM),      ("BE8P", SaveSRAM),      ("BE8J", SaveSRAM)      -- Fire Emblem: Sacred Stones
    , ("A2CE", SaveSRAM),      ("A2CP", SaveSRAM),      ("A2CJ", SaveSRAM)      -- Castlevania: Aria of Sorrow
    , ("ACTE", SaveSRAM),      ("ACTP", SaveSRAM),      ("ACTJ", SaveSRAM)      -- Castlevania: Circle of the Moon
    , ("ACBE", SaveSRAM),      ("ACBP", SaveSRAM),      ("ACBJ", SaveSRAM)      -- Castlevania: Harmony of Dissonance
    , ("AZWE", SaveSRAM),      ("AZWP", SaveSRAM),      ("AZWJ", SaveSRAM)      -- WarioWare, Inc.
    , ("B8CE", SaveSRAM), ("B8KE", SaveSRAM),      ("B8KP", SaveSRAM),      ("B8KJ", SaveSRAM)      -- Kingdom Hearts: Chain of Memories
    , ("A3UJ", SaveSRAM)                                                        -- Mother 3
    , ("V49E", SaveSRAM),      ("V49P", SaveSRAM),      ("V49J", SaveSRAM)      -- Drill Dozer
    -- EEPROM (512B / 8KB)
    , ("A88E", SaveEEPROM),    ("A88P", SaveEEPROM),    ("A88J", SaveEEPROM)    -- Mario & Luigi: Superstar Saga
    , ("BZME", SaveEEPROM),    ("BZMP", SaveEEPROM),    ("BZMJ", SaveEEPROM)    -- Zelda: The Minish Cap
    , ("AZLE", SaveEEPROM),    ("AZLP", SaveEEPROM),    ("AZLJ", SaveEEPROM)    -- Zelda: A Link to the Past
    , ("AMAE", SaveEEPROM),    ("AMAP", SaveEEPROM),    ("AMAJ", SaveEEPROM)    -- Super Mario Advance
    , ("AA2E", SaveEEPROM),    ("AA2P", SaveEEPROM),    ("AA2J", SaveEEPROM)    -- Super Mario Advance 2
    , ("A3AE", SaveEEPROM),    ("A3AP", SaveEEPROM),    ("A3AJ", SaveEEPROM)    -- Super Mario Advance 3
    , ("AMKE", SaveEEPROM),    ("AMKP", SaveEEPROM),    ("AMKJ", SaveEEPROM)    -- Mario Kart: Super Circuit
    , ("U3IE", SaveEEPROM),    ("U3IP", SaveEEPROM),    ("U3IJ", SaveEEPROM)    -- Boktai: The Sun Is in Your Hand
    , ("U32E", SaveEEPROM),    ("U32P", SaveEEPROM),    ("U32J", SaveEEPROM)    -- Boktai 2
    , ("U33J", SaveEEPROM)                                                      -- Shin Bokura no Taiyou (Boktai 3)
    , ("FMRJ", SaveEEPROM),    ("FMRE", SaveEEPROM),    ("FMRP", SaveEEPROM)    -- Classic NES: Mario
    , ("FDKJ", SaveEEPROM),    ("FDKE", SaveEEPROM),    ("FDKP", SaveEEPROM)    -- Classic NES: Donkey Kong
    , ("FEBJ", SaveEEPROM),    ("FEBE", SaveEEPROM),    ("FEBP", SaveEEPROM)    -- Classic NES: Excitebike
    , ("FICJ", SaveEEPROM),    ("FICE", SaveEEPROM),    ("FICP", SaveEEPROM)    -- Classic NES: Ice Climber
    , ("FLBJ", SaveEEPROM),    ("FLBE", SaveEEPROM),    ("FLBP", SaveEEPROM)    -- Classic NES: Zelda
    , ("FSOJ", SaveEEPROM),    ("FSOE", SaveEEPROM),    ("FSOP", SaveEEPROM)    -- Classic NES: Xevious
    , ("FCLJ", SaveEEPROM),    ("FCLE", SaveEEPROM),    ("FCLP", SaveEEPROM)    -- Classic NES: Castlevania
    , ("FDMJ", SaveEEPROM),    ("FDME", SaveEEPROM),    ("FDMP", SaveEEPROM)    -- Classic NES: Dr. Mario
    , ("FMBJ", SaveEEPROM),    ("FMBE", SaveEEPROM),    ("FMBP", SaveEEPROM)    -- Classic NES: Metroid
    , ("FP7J", SaveEEPROM),    ("FP7E", SaveEEPROM),    ("FP7P", SaveEEPROM)    -- Classic NES: Pac-Man
    , ("FZLJ", SaveEEPROM),    ("FZLE", SaveEEPROM),    ("FZLP", SaveEEPROM)    -- Classic NES: Zelda II
    , ("ALFE", SaveEEPROM),    ("ALFP", SaveEEPROM),    ("ALFJ", SaveEEPROM)    -- DBZ: Legacy of Goku
    , ("ALGE", SaveEEPROM),    ("ALGP", SaveEEPROM),    ("ALGJ", SaveEEPROM)    -- DBZ: Legacy of Goku II
    , ("BG3E", SaveEEPROM),    ("BG3P", SaveEEPROM),    ("BG3J", SaveEEPROM)    -- DBZ: Buus Fury
    , ("KYGE", SaveEEPROM),    ("KYGP", SaveEEPROM),    ("KYGJ", SaveEEPROM)    -- Yoshis Universal Gravitation
    , ("RZWE", SaveEEPROM),    ("RZWP", SaveEEPROM),    ("RZWJ", SaveEEPROM)    -- WarioWare Twisted
    -- Explicit SaveNone titles
    , ("ACCE", SaveNone),      ("ACCP", SaveNone)                               -- Cartoon Network Speedway
    ]

detectSaveType :: String -> ByteString -> SaveType
detectSaveType code raw = case lookup code saveTypeOverrides of
    Just st -> st
    Nothing -> detectSaveTypeByScan raw

detectSaveTypeByScan :: ByteString -> SaveType
detectSaveTypeByScan raw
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
            , saveType   = detectSaveType code raw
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
