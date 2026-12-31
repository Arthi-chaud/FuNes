module Nes.Mapper.MMC1 (
    MMC1State (..),
    MMC1Board (..),
    mkMapper,
    newMMC1State,
    writeToMMC1,

    -- * Ranges
    shiftRegisterRange,
    controlRegisterRange,
    chrBank0Register,
    chrBank1Register,
    prgBankRegister,

    -- * Shift Register
    ShiftRegister (..),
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
import Data.Ix
import Data.Word
import Nes.Mapper.Internal
import Nes.Memory

data MMC1Board
    = -- | (iNes) mapper no is 1
      SxRom
    | -- | (iNes) mapper no is 155
      TwoME
    | -- | submapper is 5
      SERom
    | -- | Famicom Network System's 2ME. submapper is 6
      FNSTwoME
    | -- | submapper is 7
      KS7058

mkMapper :: MkMapper MMC1State
mkMapper mapperNo submapperNo _
    | mapperNo /= 1 && mapperNo /= 155 = Nothing
    | otherwise = case submapperNo of
        Nothing -> Just $ newMMC1State $ if mapperNo == 1 then SxRom else TwoME
        Just 5 -> Just $ newMMC1State SERom
        Just 6 -> Just $ newMMC1State FNSTwoME
        Just 7 -> Just $ newMMC1State FNSTwoME
        _ -> Nothing

data MMC1State = MMC1State
    { board :: MMC1Board
    , shiftRegister :: ShiftRegister
    , controlRegister :: ControlRegister
    , chrBank0 :: ChrBank
    , chrBank1 :: ChrBank
    , prgBank :: PrgBank
    }

newMMC1State :: MMC1Board -> MMC1State
newMMC1State mmc1Board =
    MMC1State
        mmc1Board
        newShiftRegister
        newControlRegister
        (Bank 0)
        (Bank 0)
        (True, Bank 0)

resetMMC1 :: MMC1State -> MMC1State
resetMMC1 st@MMC1State{controlRegister = sr} =
    st
        { controlRegister = sr{prgRomBankMode = FixLastBank}
        , shiftRegister = newShiftRegister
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

writeToMMC1 :: Byte -> Addr -> MMC1State -> MMC1State
writeToMMC1 byte target st
    | testBit byte 7 = resetMMC1 st
    | otherwise =
        if shiftRegisterIsFull sr
            then (writeToRegister sr.value target st'){shiftRegister = newShiftRegister}
            else st'
  where
    sr = shiftRegisterPushBit (testBit byte 0) st.shiftRegister
    st' = st{shiftRegister = sr}

writeToRegister :: Byte -> Addr -> MMC1State -> MMC1State
writeToRegister byte target st
    | inRange controlRegisterRange target = st{controlRegister = setControlRegister byte}
    | inRange chrBank0Register target = st{chrBank0 = Bank $ byte .&. 0b11111}
    | inRange chrBank1Register target = st{chrBank1 = Bank $ byte .&. 0b11111}
    | inRange prgBankRegister target = st{prgBank = (testBit byte 4, Bank $ byte .&. 0b1111)}
    | otherwise = st

data ShiftRegister = ShiftRegister
    { value :: Byte
    , freeBits :: Word8
    }

shiftRegisterIsFull :: ShiftRegister -> Bool
shiftRegisterIsFull ShiftRegister{freeBits} = freeBits == 0

shiftRegisterPushBit :: Bool -> ShiftRegister -> ShiftRegister
shiftRegisterPushBit bitIsSet ShiftRegister{..} =
    ShiftRegister
        { freeBits = max 0 $ freeBits - 1
        , value = value .|. fromIntegral (fromEnum bitIsSet) `shiftL` (5 - fromIntegral freeBits)
        }

newShiftRegister :: ShiftRegister
newShiftRegister = ShiftRegister 0 5

data ControlRegister = ControlRegister
    { nametableArrangement :: NametableArrangement
    , prgRomBankMode :: PrgBankMode
    , chrBankMode :: ChrBankMode
    }

newControlRegister :: ControlRegister
newControlRegister = ControlRegister ScreenA FixLastBank Switch8kb

setControlRegister :: Byte -> ControlRegister
setControlRegister byte = ControlRegister na prgBankMode chrBankMode
  where
    chrBankMode = if testBit byte 4 then Switch4kb else Switch8kb
    prgBankMode = case byte `shiftR` 1 .&. 0b11 of
        0 -> Switch32kb
        1 -> Switch32kb
        2 -> FixFirstBank
        3 -> FixLastBank
        _ -> error "impossible"
    na = case byte .&. 0b11 of
        0 -> ScreenA
        1 -> ScreenB
        2 -> Horizontal
        3 -> Vertical
        _ -> error "impossible"

data NametableArrangement = ScreenA | ScreenB | Horizontal | Vertical
    deriving stock (Eq, Show)

data PrgBankMode = Switch32kb | FixFirstBank | FixLastBank
    deriving stock (Eq, Show)

data ChrBankMode = Switch8kb | Switch4kb
    deriving stock (Eq, Show)

newtype Bank = Bank {byte :: Byte} deriving newtype (Show, Eq)

type ChrBank = Bank
type PrgBank = (PrgRamEnabled, Bank)

-- NOTE: Only support MMC1B. MMC1A does not exist
type PrgRamEnabled = Bool
