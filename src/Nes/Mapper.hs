module Nes.Mapper (Mapper (..), mkMapper) where

import Control.Applicative
import Data.Word
import qualified Nes.Mapper.MMC1 as MMC1

data Mapper
    = -- | Super Mario Bros.
      NRom
    | -- | Metroid
      MMC1 MMC1.MMC1State

mkMapper :: Word16 -> Maybe Word8 -> Maybe Mapper
mkMapper mapperNo submapperNo =
    (MMC1 <$> MMC1.mkMapper mapperNo submapperNo)
        <|> (if mapperNo == 0 then Just NRom else Nothing)
