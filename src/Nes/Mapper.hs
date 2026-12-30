module Nes.Mapper (Mapper (..), fromMapperNo) where

import Data.Word (Word16)
import qualified Nes.Mapper.MMC1 as MMC1

data Mapper
    = -- | Super Mario Bros.
      NRom
    | -- | Metroid
      MMC1 MMC1.MMC1State

fromMapperNo :: Word16 -> Maybe Mapper
fromMapperNo = \case
    0 -> Just NRom
    1 -> Just $ MMC1 MMC1.newMMC1State
    _ -> Nothing
