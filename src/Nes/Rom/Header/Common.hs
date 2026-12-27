module Nes.Rom.Header.Common (
    RomType (..),
    NametableLayout (..),
    prgRomPageSize,
    chrRomPageSize,
    prgRamPageSize,
    headerSize,
    trainerSize,
) where

import Data.Word

data RomType = INes | Nes2 deriving stock (Eq)

data NametableLayout = Vertical | Horizontal

prgRomPageSize :: Word16
prgRomPageSize = 16384

chrRomPageSize :: Word16
chrRomPageSize = 8192

prgRamPageSize :: Word16
prgRamPageSize = 8192

headerSize :: Word8
headerSize = 16

trainerSize :: Word16
trainerSize = 512
