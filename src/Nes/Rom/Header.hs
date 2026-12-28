module Nes.Rom.Header (
    RomHeader (..),
    Flag6 (..),
    Flag7 (..),
    parseRomHeader,
    --
    NametableLayout (..),
    RomType (..),
    TimingMode (..),
    mapperNo,
    Nes.Rom.Header.submapperNo,
    headerSize,
    trainerSize,
    prgRomSize,
    chrRomSize,
    Nes.Rom.Header.prgRamSize,
    prgNvramSize,
    chrRamSize,
    chrNvramSize,
) where

import Control.Applicative
import Control.Monad
import Data.Bifunctor
import Data.Bits
import Data.ByteString (ByteString)
import Data.Functor
import Data.Word
import Nes.Rom.Header.Common
import Nes.Rom.Header.INes as INes
import Nes.Rom.Header.Nes2 as Nes2
import Nes.Rom.Header.Parser
import qualified Text.Megaparsec as Parsec

data RomHeader = RomHeader
    { prgRomPageCount :: Word8
    , chrRomPageCount :: Word8
    , flag6 :: Flag6
    , flag7 :: Flag7
    , trailingFlags :: Either INesFlags Nes2Flags
    }

mapperNo :: RomHeader -> Word16
mapperNo header =
    fromIntegral header.flag6.mapperNoBits0To3
        .|. fromIntegral header.flag7.mapperNoBits4to7 `shiftL` 4
        .|. case header.trailingFlags of
            Left _ -> 0
            Right Nes2Flags{flag8} -> fromIntegral flag8.mapperNoBits8To11 `shiftL` 8

submapperNo :: RomHeader -> Maybe Word8
submapperNo rom = case rom.trailingFlags of
    Left _ -> Nothing
    Right nes2 -> Just nes2.flag8.submapperNo

prgRomSize :: RomHeader -> Word32
prgRomSize header = case header.trailingFlags of
    Left _ -> fromIntegral header.prgRomPageCount * fromIntegral prgRomPageSize
    Right nes2 ->
        Nes2.computeRomSize
            prgRomPageSize
            header.prgRomPageCount
            nes2.flag9.prgRomPageCountHighBits

chrRomSize :: RomHeader -> Word32
chrRomSize header = case header.trailingFlags of
    Left _ -> fromIntegral header.chrRomPageCount * fromIntegral chrRomPageSize
    Right nes2 ->
        Nes2.computeRomSize
            chrRomPageSize
            header.chrRomPageCount
            nes2.flag9.chrRomPageCountHighBits

data Flag6 = Flag6
    { nametableLayout :: NametableLayout
    , hasPersistentMemory :: Bool
    , hasTrainerArea :: Bool
    , hasAlternativeNametableLayout :: Bool
    -- ^ See https://www.nesdev.org/wiki/NES_2.0#Nametable_layout
    , mapperNoBits0To3 :: Word8
    }

data Flag7 = Flag7
    -- NOTE: We ignore the console type because it's not used
    { romType :: RomType
    , mapperNoBits4to7 :: Word8
    }

prgRamSize :: RomHeader -> Maybe Word16
prgRamSize header = case header.trailingFlags of
    Left ines ->
        Just $
            if ines.prgRamSize == 0
                then prgRamPageSize
                else fromIntegral ines.prgRamSize * prgRamPageSize
    Right nes2 -> Nes2.computeRamSize nes2.flag10.prgRamShiftCount

prgNvramSize :: RomHeader -> Maybe Word16
prgNvramSize header = case header.trailingFlags of
    Left _ -> Nothing
    Right nes2 -> Nes2.computeRamSize nes2.flag10.prgNvramShiftCount

chrRamSize :: RomHeader -> Maybe Word16
chrRamSize header = case header.trailingFlags of
    Left _ -> Nothing
    Right nes2 -> Nes2.computeRamSize nes2.flag11.chrRamShiftCount

chrNvramSize :: RomHeader -> Maybe Word16
chrNvramSize header = case header.trailingFlags of
    Left _ -> Nothing
    Right nes2 -> Nes2.computeRamSize nes2.flag11.chrNvramShiftCount

parseRomHeader :: ByteString -> Either HeaderParsingError RomHeader
parseRomHeader bs =
    first Parsec.errorBundlePretty $
        Parsec.parse parseRomHeader_ "NES Rom" bs

parseRomHeader_ :: Parser RomHeader
parseRomHeader_ = do
    guardMagicNumber
    prgRomPageCount <- Parsec.anySingle
    chrRomPageCount <- Parsec.anySingle
    flag6 <- parseFlag6
    flag7 <- parseFlag7
    trailingFlags <- case flag7.romType of
        INes -> Left <$> parseINesFlags
        Nes2 -> Right <$> parseNes2Flags
    pure $ RomHeader{..}

nesMagicNumber :: [Word8]
nesMagicNumber = [0x4e, 0x45, 0x53, 0x1a]

guardMagicNumber :: Parser ()
guardMagicNumber =
    forM_ nesMagicNumber Parsec.single
        <|> fail "Hmm... The magic number of this file does not match. Is this an NES Rom?"

parseFlag6 :: Parser Flag6
parseFlag6 =
    Parsec.anySingle <&> \byte ->
        let nametableLayout =
                if byte `testBit` 0
                    then Horizontal
                    else Vertical
            hasPersistentMemory = byte `testBit` 1
            hasTrainerArea = byte `testBit` 2
            hasAlternativeNametableLayout = byte `testBit` 3
            mapperNoBits0To3 = byte `shiftR` 4
         in Flag6{..}

parseFlag7 :: Parser Flag7
parseFlag7 =
    Parsec.anySingle <&> \byte ->
        let
            romType = case byte `shiftR` 2 .&. 0b11 of
                2 -> Nes2
                _ -> INes
            mapperNoBits4to7 = byte `shiftR` 4
         in
            Flag7{..}
