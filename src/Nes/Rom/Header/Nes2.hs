module Nes.Rom.Header.Nes2 (
    Nes2Flags (..),
    TimingMode (..),
    Flag8 (..),
    Flag9 (..),
    Flag10 (..),
    Flag11 (..),
    Flag12 (..),
    computeRomSize,
    computeRamSize,
    parseNes2Flags,
) where

import Data.Bits
import Data.Functor
import Data.Word
import Nes.Rom.Header.Parser (Parser)
import qualified Text.Megaparsec as Parsec

data Nes2Flags = Nes2Flags
    { flag8 :: Flag8
    , flag9 :: Flag9
    , flag10 :: Flag10
    , flag11 :: Flag11
    , flag12 :: Flag12
    }

data TimingMode = Ntsc | Pal | MultipleRegion | Dendy

data Flag8 = Flag8
    { mapperNoBits8To11 :: Word8
    , submapperNo :: Word8
    }

data Flag9 = Flag9
    { prgRomPageCountHighBits :: Word8
    , chrRomPageCountHighBits :: Word8
    }

data Flag10
    = Flag10
    { prgRamShiftCount :: Word8
    , prgNvramShiftCount :: Word8
    }

data Flag11 = Flag11
    { chrRamShiftCount :: Word8
    , chrNvramShiftCount :: Word8
    }

newtype Flag12 = Flag12
    { timingMode :: TimingMode
    }

-- | Computes the PRG/CHR Rom size
computeRomSize ::
    -- | Page Size
    Word16 ->
    -- | the lowest bits (from bytes 4-5)
    Word8 ->
    -- | the higher bits (from bytes 9)
    Word8 ->
    -- | The actual size of the ROM
    Word32
computeRomSize factor lowerBits higherBits =
    let msb = higherBits
     in if msb /= 0xf
            then
                (fromIntegral msb `shiftL` 8 .|. fromIntegral lowerBits)
                    * fromIntegral factor
            else
                let
                    m = msb .&. 0b11
                    e = msb `shiftR` 2
                 in
                    (2 ^ e) * (fromIntegral m * 2 + 1)

-- | Computes the PRG/CHR (NV)Ram using the shift count
computeRamSize :: Word8 -> Maybe Word16
computeRamSize 0 = Nothing
computeRamSize shiftCount = Just $ 64 `shiftL` fromIntegral shiftCount

parseNes2Flags :: Parser Nes2Flags
parseNes2Flags =
    Nes2Flags
        <$> parseFlag8
        <*> parseFlag9
        <*> parseFlag10
        <*> parseFlag11
        <*> parseFlag12

parseFlag8 :: Parser Flag8
parseFlag8 =
    Parsec.anySingle <&> \byte ->
        let mapperNoBits8To11 = byte .&. 0b1111
            submapperNo = byte `shiftR` 4
         in Flag8{..}

parseFlag9 :: Parser Flag9
parseFlag9 =
    Parsec.anySingle <&> \byte ->
        let prgRomPageCountHighBits = byte .&. 0b1111
            chrRomPageCountHighBits = byte `shiftR` 4
         in Flag9{..}

parseFlag10 :: Parser Flag10
parseFlag10 =
    Parsec.anySingle <&> \byte ->
        let prgRamShiftCount = byte .&. 0b1111
            prgNvramShiftCount = byte `shiftR` 4
         in Flag10{..}

parseFlag11 :: Parser Flag11
parseFlag11 =
    Parsec.anySingle <&> \byte ->
        let chrRamShiftCount = byte .&. 0b1111
            chrNvramShiftCount = byte `shiftR` 4
         in Flag11{..}

parseFlag12 :: Parser Flag12
parseFlag12 =
    Parsec.anySingle <&> \byte ->
        Flag12 $ case byte .&. 0b11 of
            0 -> Ntsc
            1 -> Pal
            2 -> MultipleRegion
            3 -> Dendy
            _ -> error "Impossible"
