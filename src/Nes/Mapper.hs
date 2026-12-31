module Nes.Mapper (Mapper (..), mkMapper) where

import Control.Applicative
import Nes.Mapper.Internal
import qualified Nes.Mapper.MMC1 as MMC1

data Mapper
    = -- | Super Mario Bros.
      NRom
    | -- | Metroid
      MMC1 MMC1.MMC1State

mkMapper :: MkMapper Mapper
mkMapper mapperNo submapperNo sizes =
    (MMC1 <$> MMC1.mkMapper mapperNo submapperNo sizes)
        <|> (if mapperNo == 0 then Just NRom else Nothing)
