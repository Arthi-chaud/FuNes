module Nes.Rom.Header.Common (
    RomType (..),
    NametableArrangement (..),
    prgRomPageSize,
    chrRomPageSize,
    prgRamPageSize,
) where

import Data.Word

data RomType = INes | Nes2 deriving stock (Eq)

data NametableArrangement = Vertical | Horizontal

prgRomPageSize :: Word16
prgRomPageSize = 16384

chrRomPageSize :: Word16
chrRomPageSize = 8192

prgRamPageSize :: Word16
prgRamPageSize = 8192
