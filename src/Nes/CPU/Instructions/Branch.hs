module Nes.CPU.Instructions.Branch (bvc, bvs, bcc, bcs, beq, bne, bmi, bpl) where

import Control.Lens (view)
import Control.Monad
import Nes.CPU.Instructions.Addressing (AddressingMode, getOperandAddr')
import Nes.CPU.Monad
import Nes.CPU.State
import Nes.FlagRegister
import Nes.Internal.MonadState

-- | Branch over if Overflow flag is clear
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BVC
bvc :: AddressingMode -> CPU ()
bvc = branchOverIf (not . getFlag Overflow . view status)

-- | Branch over if Overflow flag is set
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BVS
bvs :: AddressingMode -> CPU ()
bvs = branchOverIf (getFlag Overflow . view status)

-- | Branch over if Carry is clear
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BCC
bcc :: AddressingMode -> CPU ()
bcc = branchOverIf (not . getFlag Carry . view status)

-- | Branch over if Carry is clear
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BCS
bcs :: AddressingMode -> CPU ()
bcs = branchOverIf (getFlag Carry . view status)

-- | Branch over if zero flag is set
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BEQ
beq :: AddressingMode -> CPU ()
beq = branchOverIf (getFlag Zero . view status)

-- | Branch over if zero flag is no set
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BNE
bne :: AddressingMode -> CPU ()
bne = branchOverIf (not . getFlag Zero . view status)

-- | Branch over if negative flag is set
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BMI
bmi :: AddressingMode -> CPU ()
bmi = branchOverIf (getFlag Negative . view status)

-- | Branch over if negative flag is not set
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BPL
bpl :: AddressingMode -> CPU ()
bpl = branchOverIf (not . getFlag Negative . view status)

{-# INLINE branchOverIf #-}
branchOverIf :: (CPUState -> Bool) -> AddressingMode -> CPU ()
branchOverIf check mode = do
    doBranch <- gets check
    (addr, crosses) <- getOperandAddr' mode
    when doBranch $ do
        when crosses tickOnce -- https://www.nesdev.org/obelisk-6502-guide/reference.html#BEQ
        tickOnce
        pc .= addr
