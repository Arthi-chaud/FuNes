module Nes.Mapper.MMC1 (
    MMC1State (..),

    -- * Ranges
    shiftRegisterRange,
    controlRegisterRange,
    chrBank0Register,
    chrBank1Register,
    prgBankRegister,

    -- * Shift Register
    ShiftRegister (..),
    shiftRegisterValue,
    shiftRegisterReset,
    shiftRegisterPushBit,
    shiftRegisterIsFull,

    -- * Bank
    Bank (..),

    -- * Control Register
    ControlRegister (..),
    NametableArrangement (..),
    ChrBankMode (..),
    PrgBankMode (..),
) where

import Data.Bits
import Data.Word
import Nes.Memory

data MMC1State = MMC1State
    { shiftRegister :: ShiftRegister
    , controlRegister :: ControlRegister
    , chrBank0 :: Bank
    , chrBank1 :: Bank
    , prgBank :: Bank
    }

shiftRegisterRange :: (Addr, Addr)
shiftRegisterRange = (0x8000, 0xffff)
controlRegisterRange :: (Addr, Addr)
controlRegisterRange = (0x8000, 0x9fff)
chrBank0Register :: (Addr, Addr)
chrBank0Register = (0xA000, 0xbfff)
chrBank1Register :: (Addr, Addr)
chrBank1Register = (0xC000, 0xdfff)
prgBankRegister :: (Addr, Addr)
prgBankRegister = (0xe000, 0xffff)

data ShiftRegister = ShiftRegister
    { value :: Word8
    , freeBits :: Word8
    }

shiftRegisterIsFull :: ShiftRegister -> Bool
shiftRegisterIsFull ShiftRegister{freeBits} = freeBits == 0

shiftRegisterValue :: Bool -> ShiftRegister -> Word8
shiftRegisterValue finalBit ShiftRegister{value} =
    (if finalBit then 1 else 0) `shiftL` 5 .|. value

shiftRegisterPushBit :: Bool -> ShiftRegister -> ShiftRegister
shiftRegisterPushBit bitIsSet ShiftRegister{..} =
    ShiftRegister
        { freeBits = max 0 $ freeBits - 1
        , value = value .|. (fromIntegral (fromEnum bitIsSet) `shiftL` (4 - fromIntegral freeBits))
        } -- TODO: Test me

newShiftRegister :: ShiftRegister
newShiftRegister = ShiftRegister 0 4

shiftRegisterReset :: ShiftRegister -> ShiftRegister
shiftRegisterReset = const newShiftRegister

data ControlRegister = ControlRegister
    { nametableArrangement :: NametableArrangement
    , prgRomBankMode :: PrgBankMode
    , chrBankMode :: ChrBankMode
    }

data NametableArrangement = ScreenA | ScreenB | Horizontal | Vertical

data PrgBankMode = Switch32kb | FixFirstBank | FixLastBank

data ChrBankMode = Switch8kb | Switch4kb

newtype Bank = Bank Word8
