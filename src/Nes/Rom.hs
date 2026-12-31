module Nes.Rom (
    -- * Data type
    Rom,
    header,
    prgRom,
    chrRom,
    mapperNo,
    submapperNo,
    mirroring,
    Mirroring (..),

    -- * Parsing a Rom
    fromFile,
    fromByteString,
    RomParsingError,

    -- * Internal
    unsafeEmptyRom,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Word
import Nes.Rom.Header (RomHeader, parseRomHeader)
import qualified Nes.Rom.Header as Header
import qualified Nes.Rom.Header.INes as INes

data Mirroring = Vertical | Horizontal | FourScreen deriving (Eq, Show)

data Rom = Rom
    { header :: RomHeader
    , prgRom :: {-# UNPACK #-} !ByteString
    -- ^ The portion of the ROM that's connected to the CPU
    , chrRom :: {-# UNPACK #-} !ByteString
    }

mirroring :: Rom -> Mirroring
mirroring Rom{header}
    | header.flag6.hasAlternativeNametableLayout = FourScreen
    | otherwise =
        case header.flag6.nametableLayout of
            -- NOTE: Layout = flipped mirroring
            Header.Horizontal -> Vertical
            Header.Vertical -> Horizontal

mapperNo :: Rom -> Word16
mapperNo rom = Header.mapperNo rom.header

submapperNo :: Rom -> Maybe Word8
submapperNo rom = Header.submapperNo rom.header

type RomParsingError = String

fromFile :: FilePath -> IO (Either RomParsingError Rom)
fromFile = fmap fromByteString . BS.readFile

fromByteString :: ByteString -> Either RomParsingError Rom
fromByteString bs = do
    header <- parseRomHeader bs

    let hasTrainer = header.flag6.hasTrainerArea
        prgRomStart =
            fromIntegral $
                Header.headerSize
                    + (if hasTrainer then fromIntegral Header.trainerSize else 0)
        prgRomSize = fromIntegral $ Header.prgRomSize header
        chrRomStart = prgRomStart + prgRomSize
        chrRomSize = fromIntegral $ Header.chrRomSize header
        prgRom = BS.take prgRomSize $ BS.drop prgRomStart bs
        chrRom = BS.take chrRomSize $ BS.drop chrRomStart bs
    return $ Rom{..}

-- | For testing purposes, do not use
unsafeEmptyRom :: Rom
unsafeEmptyRom = Rom header BS.empty BS.empty
  where
    header =
        Header.RomHeader
            { prgRomPageCount = 0
            , chrRomPageCount = 0
            , flag6 = Header.Flag6 Header.Horizontal False False False 0
            , flag7 = Header.Flag7 Header.INes 0
            , trailingFlags = Left $ INes.INesFlags 0 INes.Ntsc
            }
