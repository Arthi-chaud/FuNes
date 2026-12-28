module Nes.Cartridge (
    CartridgePointers (..),
    CartridgePointersSizes (..),
    newCartridgePointers,
) where

import Data.Word
import Nes.Memory
import Nes.Memory.Internal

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
