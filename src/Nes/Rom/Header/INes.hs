module Nes.Rom.Header.INes (INesFlags (..), TVSystem (..), parseINesFlags) where

import Data.Bits (testBit)
import Data.Word
import Nes.Rom.Header.Parser (Parser)
import qualified Text.Megaparsec as Parsec

-- | Note: these flags are for bytes 8 and 9. We ignore the rest
data INesFlags = INesFlags
    { prgRamSize :: Word8
    -- ^ Size in 8kb. 0 means 8kb
    , tvSystem :: TVSystem
    -- ^ From Flag 9
    }

data TVSystem = Ntsc | Pal | Dual

parseINesFlags :: Parser INesFlags
parseINesFlags = do
    prgRamSize <- Parsec.anySingle -- Byte 8
    isNtsc <- flip testBit 0 <$> Parsec.anySingle
    let tvSystem = if isNtsc then Ntsc else Pal
    -- NOTE: we ignore the remaining flags
    -- because they are either unofficial or not used
    return $ INesFlags{..}
