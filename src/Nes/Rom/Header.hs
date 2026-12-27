{-# LANGUAGE NamedFieldPuns #-}

-- | See https://www.nesdev.org/wiki/NES_2.0#Header
module Nes.Rom.Header (
    RomHeader (..),
    Flag6 (..),
    Flag7 (..),
    INesFlags (..),
    Nes2Flags (..),
    --
    NametableArrangement (..),
    ConsoleType (..),
    RomType (..),
    TimingMode (..),
    mapper,
    prgRomSize,
    chrRomSize,
    Nes.Rom.Header.prgRamSize,
    prgNvramSize,
    chrRamSize,
    chrNvramSize,
) where

import Data.Bifunctor
import Data.Bits
import Data.ByteString (ByteString)
import Data.Word
import Nes.Rom.Header.Common
import Nes.Rom.Header.INes as INes
import Nes.Rom.Header.Nes2 as Nes2
import Nes.Rom.Header.Parser
import qualified Text.Megaparsec as Parsec

data RomHeader = RomHeader
    { prgRomPageCount :: Word32
    , chrRomPageCount :: Word32
    , flag6 :: Flag6
    , flag7 :: Flag7
    , trailingFlags :: Either INesFlags Nes2Flags
    }

mapper :: RomHeader -> Word16
mapper header =
    fromIntegral header.flag6.mapperNoBits0To3
        .|. fromIntegral header.flag7.mapperNoBits4to7 `shiftL` 4
        .|. case header.trailingFlags of
            Left _ -> 0
            Right Nes2Flags{flag8} -> fromIntegral flag8.mapperNoBits8To11 `shiftL` 8

prgRomSize :: RomHeader -> Word32
prgRomSize header = case header.trailingFlags of
    Left _ -> header.prgRomPageCount * fromIntegral prgRomPageSize
    Right nes2 ->
        Nes2.computeRomSize
            chrRomPageSize
            header.chrRomPageCount
            nes2.flag9.prgRomPageCountHighBits

chrRomSize :: RomHeader -> Word32
chrRomSize header = case header.trailingFlags of
    Left _ -> header.chrRomPageCount * fromIntegral chrRomPageSize
    Right nes2 ->
        Nes2.computeRomSize
            chrRomPageSize
            header.chrRomPageCount
            nes2.flag9.chrRomPageCountHighBits

data Flag6 = Flag6
    { nametableArrangement :: NametableArrangement
    , hasPersistentMemory :: Bool
    , hasTrainerArea :: Bool
    , hasAlternativeNametableLayout :: Bool
    -- ^ See https://www.nesdev.org/wiki/NES_2.0#Nametable_layout
    , mapperNoBits0To3 :: Word8
    }

data Flag7 = Flag7
    { consoleType :: ConsoleType
    , romType :: RomType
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
parseRomHeader bs = first Parsec.errorBundlePretty $ Parsec.parse go "NES Rom" bs
  where
    go :: Parser RomHeader
    go = fail "TODO"

nesHeader :: [Word8]
nesHeader = [0x4e, 0x45, 0x53, 0x1a]
