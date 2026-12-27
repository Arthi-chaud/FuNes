module Nes.Rom.Header.Nes2 (
    Nes2Flags (..),
    TimingMode (..),
    ConsoleType (..),
    Flag8 (..),
    Flag9 (..),
    Flag10 (..),
    Flag11 (..),
    Flag12 (..),
    Flag13 (..),
    Flag14 (..),
    Flag15 (..),
    computeRomSize,
    computeRamSize,
) where

import Data.Bits
import Data.Word

data Nes2Flags = Nes2Flags
    { flag8 :: Flag8
    , flag9 :: Flag9
    , flag10 :: Flag10
    , flag11 :: Flag11
    , flag12 :: Flag12
    , flag13 :: Flag13
    , flag14 :: Flag14
    , flag15 :: Flag15
    }

data TimingMode = Ntsc | Pal | MultipleRegion | Dendy

data ConsoleType
    = Nes
    | VsSystem
    | Playchoice
    | -- | See https://www.nesdev.org/wiki/NES_2.0#Extended_Console_Type
      Other

data Flag8 = Flag8
    { mapperNoBits8To11 :: Word8
    , submapperNo :: Word8 -- TODO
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

data Flag13
    = -- | https://www.nesdev.org/wiki/NES_2.0#Extended_Console_Type
      VsSystemType -- TODO:
    | -- | See https://www.nesdev.org/wiki/NES_2.0#Vs._System_Type
      ConsoleType -- TODO:

data Flag14
    = -- | See https://www.nesdev.org/wiki/NES_2.0#Miscellaneous_ROM_Area
      Flag14

data Flag15
    = -- | See https://www.nesdev.org/wiki/NES_2.0#Header
      Flag15

-- | Computes the PRG/CHR Rom size
computeRomSize ::
    -- | Page Size
    Word16 ->
    -- | the lowest bits (from bytes 4-5)
    Word32 ->
    -- | the higher bits (from bytes 9)
    Word8 ->
    -- | The actual size of the ROM
    Word32
computeRomSize factor lowerBits higherBits =
    let msb = higherBits
     in if msb /= 0xf
            then
                (fromIntegral msb `shiftL` 8 .|. lowerBits)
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
