{-# LANGUAGE TemplateHaskell #-}

module Nes.Bus.State (
    BusState (..),
    newBusState,

    -- * Lenses
    dataBus,
) where

import Control.Lens (makeLensesFor)
import Data.Maybe
import Nes.APU.State (APUState, newAPUState)
import Nes.APU.State.Filter.Constants (Sample)
import Nes.APU.State.Filter.Thread (FilterThread)
import Nes.Cartridge
import Nes.Controller
import Nes.Interrupt
import Nes.Mapper
import Nes.Memory
import Nes.Memory.Internal
import Nes.Memory.Unsafe ()
import Nes.PPU.Constants
import Nes.PPU.Pointers (PPUPointers, newPPUPointers)
import Nes.PPU.State (PPUState, newPPUState)
import Nes.Rom (Rom (..), mirroring)
import qualified Nes.Rom.Header as RomHeader

-- | Interface for the CPU that allows it to read/write to RAM
data BusState = BusState
    { cpuVram :: {-# UNPACK #-} !MemoryPointer
    -- ^ Pointer to writeable memory
    , cartridge :: !Rom
    , cartridgePointers :: CartridgePointers
    , mapper :: Mapper
    -- ^ Read-only memory, see 'Rom'
    , controller :: !ControllerState
    -- ^ Aka Joypad
    , cycles :: {-# UNPACK #-} !Integer
    , unsleptCycles :: {-# UNPACK #-} !Int
    -- ^ The number of cycles that we need to call 'threadDelay' for
    , cycleCallback :: Double -> Int -> IO (Double, Int)
    -- ^ The function to call 'threadDelay' according to 'unsleptCycles' (> 'unsleptCyclesThreshold')
    -- The return value is the new number of unslept cycles
    , lastSleepTime :: {-# UNPACK #-} !Double
    , ppuState :: !PPUState
    -- ^ The state of the PPU
    , ppuPointers :: !PPUPointers
    -- ^ Memory dedicated to PPU
    , onNewFrame :: BusState -> IO ()
    , pollControls :: ControllerState -> IO ControllerState
    , dataBusByte :: {-# UNPACK #-} !Byte
    -- ^ Last read/written byte
    , apuState :: !APUState
    , cpuInterrupt :: {-# UNPACK #-} !InterruptStatus
    }

newBusState ::
    Rom ->
    Mapper ->
    -- | Callback on new frame
    (BusState -> IO ()) ->
    -- | Callback to poll controller inputs
    (ControllerState -> IO ControllerState) ->
    -- | Callback when a sample is ready
    (Sample -> IO ()) ->
    -- | Callback when a cycle ends
    (Double -> Int -> IO (Double, Int)) ->
    FilterThread ->
    IO BusState
newBusState cartridge mapper onNewFrame pollControls pushSample cycleCallback filterThread = do
    cpuVram <- callocForeignPtr vramSize
    ppuPointers <- newPPUPointers
    cartridgePointers <-
        newCartridgePointers $
            MkCartridgePtrSizes
                { prgNvramSize =
                    fromMaybe 0 $
                        RomHeader.prgNvramSize cartridge.header
                , prgRamSize =
                    fromMaybe 0 $
                        RomHeader.prgRamSize cartridge.header
                , chrRamSize =
                    fromMaybe 0 $
                        RomHeader.chrRamSize cartridge.header
                , chrNvramSize =
                    fromMaybe 0 $
                        RomHeader.chrNvramSize cartridge.header
                }
    let controller = newControllerState
        ppuState = newPPUState (mirroring cartridge)
        cycles = 0
        unsleptCycles = 0
        lastSleepTime = 0
        dataBusByte = 0
        apuState = newAPUState pushSample filterThread
        cpuInterrupt = MkIS Nothing False
    return $ BusState{..}

makeLensesFor [("dataBusByte", "dataBus")] ''BusState
