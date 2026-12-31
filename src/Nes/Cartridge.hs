module Nes.Cartridge (
    CartridgePointers (..),
    CartridgePointersSizes (..),
    newCartridgePointers,
    cartridgePointersFromRomHeader,
) where

import Data.Maybe
import Data.Word
import Nes.Memory
import Nes.Memory.Internal
import qualified Nes.Rom.Header as RomHeader

data CartridgePointers = MkCartridgePtr
    { prgRam :: MemoryPointer
    , prgNvram :: MemoryPointer
    , chrRam :: MemoryPointer
    , chrNvram :: MemoryPointer
    , sizes :: CartridgePointersSizes
    }

data CartridgePointersSizes = MkCartridgePtrSizes
    { prgRamSize :: Word16
    , prgNvramSize :: Word16
    , chrRamSize :: Word16
    , chrNvramSize :: Word16
    }

newCartridgePointers :: CartridgePointersSizes -> IO CartridgePointers
newCartridgePointers sizes@MkCartridgePtrSizes{..} = do
    prgRam <- callocForeignPtr $ fromIntegral prgRamSize
    prgNvram <- callocForeignPtr $ fromIntegral prgNvramSize
    chrRam <- callocForeignPtr $ fromIntegral chrRamSize
    chrNvram <- callocForeignPtr $ fromIntegral chrNvramSize
    return $ MkCartridgePtr{..}

cartridgePointersFromRomHeader :: RomHeader.RomHeader -> IO CartridgePointers
cartridgePointersFromRomHeader header =
    newCartridgePointers $
        MkCartridgePtrSizes
            { prgNvramSize =
                fromMaybe 32768 $
                    RomHeader.prgNvramSize header
            , prgRamSize =
                fromMaybe 32768 $
                    RomHeader.prgRamSize header
            , chrRamSize =
                fromMaybe 32768 $
                    RomHeader.chrRamSize header
            , chrNvramSize =
                fromMaybe 32768 $
                    RomHeader.chrNvramSize header
            }
