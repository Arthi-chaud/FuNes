module Nes.CPU.Instructions.Access (
    -- * Load register value
    lda,
    ldx,
    ldy,

    -- * Store register value
    sta,
    stx,
    sty,

    -- * Unofficial
    las,
) where

import Control.Monad
import Data.Bits
import Nes.CPU.Instructions.Addressing
import Nes.CPU.Instructions.After (setZeroAndNegativeFlags)
import Nes.CPU.Monad
import Nes.CPU.State
import Nes.Internal.MonadState
import Nes.Memory

-- | Load Register A
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#LDA
lda :: AddressingMode -> CPU ()
lda = loadRegisterFromMemory A

-- | Load Register X
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#LDX
ldx :: AddressingMode -> CPU ()
ldx = loadRegisterFromMemory X

-- | Load Register Y
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#LDY
ldy :: AddressingMode -> CPU ()
ldy = loadRegisterFromMemory Y

{-# INLINE loadRegisterFromMemory #-}
loadRegisterFromMemory :: Register -> AddressingMode -> CPU ()
loadRegisterFromMemory reg mode = do
    argAddr <- getOperandAddr mode
    param <- readByte argAddr ()
    register reg .= param
    setZeroAndNegativeFlags param

-- | Store the value of the A register in memory
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#STA
sta :: AddressingMode -> CPU ()
sta = storeRegisterInMemory A

-- | Store the value of the X register in memory
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#STX
stx :: AddressingMode -> CPU ()
stx = storeRegisterInMemory X

-- | Store the value of the Y register in memory
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#STY
sty :: AddressingMode -> CPU ()
sty = storeRegisterInMemory Y

{-# INLINE storeRegisterInMemory #-}
storeRegisterInMemory :: Register -> AddressingMode -> CPU ()
storeRegisterInMemory reg mode = do
    (addr, crosses) <- getOperandAddr' mode
    value <- use $ register reg
    -- https://www.nesdev.org/wiki/Cycle_counting
    -- assumes the worst case of page crossing and always spends 1 extra read cycle.
    let shouldDummyRead = (crosses && (mode /= AbsoluteX)) || (not crosses && (mode == AbsoluteX || mode == AbsoluteY || mode == IndirectY))
    when shouldDummyRead $ void $ readByte addr () -- NOTE Not sure addr is correct
    writeByte value addr ()

las :: AddressingMode -> CPU ()
las mode = do
    addr <- getOperandAddr mode
    byte <- readByte addr ()
    s <- use registerS
    let res = byte .&. s
    registerA .= res
    registerX .= res
    registerS .= res
    setZeroAndNegativeFlags res
