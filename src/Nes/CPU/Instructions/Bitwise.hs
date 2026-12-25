module Nes.CPU.Instructions.Bitwise (
    -- * Test bit
    bit,

    -- * Bit logic
    and,
    ora,
    eor,

    -- * Rotate
    rol,
    ror,
    rla,
    asl,
    lsr,

    -- * Unofficial
    anc,
    sre,
    slo,
    alr,
    arr,
    xaa,

    -- * Internal
    rol_,
    ror_,
) where

import Control.Monad
import Data.Bits hiding (bit, rotate)
import Nes.CPU.Instructions.Addressing
import Nes.CPU.Instructions.After
import Nes.CPU.Monad
import Nes.CPU.State
import Nes.FlagRegister
import Nes.Internal.MonadState
import Nes.Memory
import Prelude hiding (and)

-- |  test if one or more bits are set in a target memory location
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#BIT
bit :: AddressingMode -> CPU ()
bit mode = do
    value <- getOperandAddr mode >>= (`readByte` ())
    regA <- use registerA
    let res = regA .&. value
    status
        %= ( setFlag' Zero (res == 0)
                . setFlag' Overflow (testBit value 6)
                . setFlag' Negative (testBit value 7)
           )

-- | Register A = Register A & _value in memory_
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#AND
and :: AddressingMode -> CPU ()
and = applyLogicOnRegisterA (.&.)

-- | Register A = Register A | _value in memory_
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#ORA
ora :: AddressingMode -> CPU ()
ora = applyLogicOnRegisterA (.|.)

-- | Register A = Register A ^ _value in memory_
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#EOR
eor :: AddressingMode -> CPU ()
eor = applyLogicOnRegisterA (.^.)

{-# INLINE applyLogicOnRegisterA #-}
applyLogicOnRegisterA :: (Byte -> Byte -> Byte) -> AddressingMode -> CPU ()
applyLogicOnRegisterA op mode = do
    value <- getOperandAddr mode >>= (`readByte` ())
    void $ modifyRegisterA (`op` value)

-- | Rotate left
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#ROL
rol :: AddressingMode -> CPU ()
rol mode = do
    _ <- rol_ mode
    when (mode == AbsoluteX) tickOnce

{-# INLINE rol_ #-}
rol_ :: AddressingMode -> CPU Byte
rol_ =
    rotate
        ( \value carry ->
            let shifted = shiftL value 1
             in if carry then setBit shifted 0 else shifted
        )
        (\byte -> status %= setFlag' Carry (testBit byte 7))

-- | Rotate right
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#ROR
ror :: AddressingMode -> CPU ()
ror mode = do
    _ <- ror_ mode
    when (mode == AbsoluteX) tickOnce

{-# INLINE ror_ #-}
ror_ :: AddressingMode -> CPU Byte
ror_ =
    rotate
        ( \value carry ->
            let shifted = shiftR value 1
             in if carry then setBit shifted 7 else shifted
        )
        (\byte -> status %= setFlag' Carry (testBit byte 0))

rotate :: (Byte -> Bool -> Byte) -> (Byte -> CPU ()) -> AddressingMode -> CPU Byte
rotate f setCarry mode =
    withOperand
        mode
        ( \value -> do
            res <- f value <$> uses status (getFlag Carry)
            setZeroAndNegativeFlags res
            setCarry value
            return res
        )

rla :: AddressingMode -> CPU ()
rla mode = do
    value <- rol_ mode
    void $ modifyRegisterA (value .&.)

anc :: AddressingMode -> CPU ()
anc =
    and >=> \() -> do
        isNeg <- uses status $ getFlag Negative
        status %= setFlag' Carry isNeg

-- | Arithmetic Shift Left
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#ASL
asl :: AddressingMode -> CPU ()
asl mode = asl_ mode >> when (mode == AbsoluteX) tickOnce

{-# INLINE asl_ #-}
asl_ :: AddressingMode -> CPU Byte
asl_ mode = withOperand mode $ \value -> do
    let carry = testBit value 7
        res = shiftL value 1
    status %= setFlag' Carry carry
    setZeroAndNegativeFlags res
    return res

-- | Logical Shift Right
--
-- https://www.nesdev.org/obelisk-6502-guide/reference.html#LSR
lsr :: AddressingMode -> CPU ()
lsr mode = lsr_ mode >> when (mode == AbsoluteX) tickOnce

{-# INLINE lsr_ #-}
lsr_ :: AddressingMode -> CPU Byte
lsr_ mode =
    withOperand
        mode
        ( \value -> do
            let carry = testBit value 0
                res = shiftR value 1
            status %= setFlag' Carry carry
            setZeroAndNegativeFlags res
            return res
        )

-- | (Unofficial) Equivalent to LSR and XOR
sre :: AddressingMode -> CPU ()
sre mode = do
    value <- lsr_ mode
    void $ modifyRegisterA (.^. value)

-- | (Unofficial) Equivalent to ASL value then ORA value, except supporting more addressing modes
slo :: AddressingMode -> CPU ()
slo mode = do
    value <- asl_ mode
    void $ modifyRegisterA (value .|.)

-- | (Unofficial) AND + LSR
--
-- Source: https://github.com/bugzmanov/nes_ebook/blob/785b9ed8b803d9f4bd51274f4d0c68c14a1b3a8b/code/ch8/src/cpu.rs#L1073
alr :: AddressingMode -> CPU ()
alr mode = and mode >> lsr Accumulator

-- | (Unofficial) part of this command are some ADC mechanisms. following effects appear after AND but before ROR
--
-- Source: https://github.com/bugzmanov/nes_ebook/blob/785b9ed8b803d9f4bd51274f4d0c68c14a1b3a8b/code/ch8/src/cpu.rs#L1028
arr :: AddressingMode -> CPU ()
arr mode = do
    addr <- getOperandAddr mode
    byte <- readByte addr ()
    void $ modifyRegisterA (.&. byte)
    ror Accumulator
    res <- use registerA
    status
        %= ( setFlag' Carry (testBit res 6)
                . setFlag' Overflow (testBit res 6 `xor` testBit res 5)
           )
    setZeroAndNegativeFlags res

-- | (Unofficial)
--
-- Source: https://github.com/bugzmanov/nes_ebook/blob/785b9ed8b803d9f4bd51274f4d0c68c14a1b3a8b/code/ch8/src/cpu.rs#L1133
xaa :: AddressingMode -> CPU ()
xaa mode = do
    x <- use registerX
    registerA .= x
    setZeroAndNegativeFlags x
    byte <- getOperandAddr mode >>= (`readByte` ())
    void $ modifyRegisterA (.&. byte)

{-# INLINE withOperand #-}
withOperand :: AddressingMode -> (Byte -> CPU Byte) -> CPU Byte
withOperand Accumulator f = do
    a <- use registerA
    res <- f a
    registerA .= res
    tickOnce
    return res
withOperand mode f = do
    addr <- getOperandAddr mode
    value <- readByte addr ()
    res <- f value
    -- https://www.nesdev.org/wiki/Cycle_counting
    --  it takes 1 extra cycle to modify the value
    tickOnce
    writeByte res addr ()
    return res

{-# INLINE modifyRegisterA #-}
modifyRegisterA :: (Byte -> Byte) -> CPU Byte
modifyRegisterA f = do
    regA <- use registerA
    let res = f regA
    setZeroAndNegativeFlags res
    registerA .= res
    return res
