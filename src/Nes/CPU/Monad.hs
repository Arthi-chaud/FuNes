{-# LANGUAGE FlexibleInstances #-}

module Nes.CPU.Monad (
    -- * Monad
    CPU (..),
    runCPU,

    -- * State
    reset,

    -- * Program counter
    incrementPC,
    readAtPC,
    --- * Ticks
    tick,
    tickOnce,

    -- * Stack
    popStackAddr,
    popStackByte,
    pushAddrStack,
    pushByteStack,

    -- * Status register
    popStatusRegister,
    pushStatusRegister,

    -- * Bus
    liftBus,
    unsafeLiftBus,
) where

import Control.Monad.IO.Class
import Control.Monad.State.Strict (StateT (StateT), runStateT)
import qualified Control.Monad.State.Strict as State
import Data.Bifunctor
import Data.Bits (Bits (shiftR))
import Nes.Bus.Constants
import Nes.Bus.Monad (Bus, runBus)
import qualified Nes.Bus.Monad as BusM
import Nes.Bus.State (BusState (..))
import Nes.CPU.State
import Nes.FlagRegister
import Nes.Internal.MonadState
import Nes.Interrupt
import Nes.Memory

-- | Note: we use IO because it is likely to read/write from/to memory, which is not pure
newtype CPU a = MkCPU
    { unCPU :: StateT (CPUState, BusState) IO a
    }
    deriving newtype (Functor, Applicative, Monad, MonadFail, MonadIO)

{-# INLINE runCPU #-}
runCPU :: CPU a -> CPUState -> BusState -> IO (a, (CPUState, BusState))
runCPU (MkCPU st) cpu bus = runStateT st (cpu, bus)

instance MonadState CPUState CPU where
    {-# INLINE set #-}
    set st' = MkCPU $ State.modify (first (const st'))
    {-# INLINE get #-}
    get = MkCPU $ State.gets fst

instance MonadState BusState CPU where
    {-# INLINE set #-}
    set bus' = MkCPU $ State.modify (second (const bus'))
    {-# INLINE get #-}
    get = MkCPU $ State.gets snd

instance MonadState InterruptStatus CPU where
    {-# INLINE set #-}
    set is = modify (\bus -> bus{_cpuInterrupt = is})
    {-# INLINE get #-}
    get = gets _cpuInterrupt

liftBus :: Bus (a, BusState) a -> CPU a
liftBus f = MkCPU $ StateT $ \(cpu, bus) -> do
    (res, bus') <- runBus bus f
    pure (res, (cpu, bus'))

-- | Unsafe action that provides access to Bus
--
-- When using it, ticks ARE NOT taken into account.
-- For testing purposes
{-# INLINE unsafeLiftBus #-}
unsafeLiftBus :: Bus (a, BusState) a -> CPU a
unsafeLiftBus f = MkCPU $ StateT $ \(cpu, bus) -> do
    (res, _) <- runBus bus f
    pure (res, (cpu, bus))

{-# INLINE tick #-}
tick :: Int -> CPU ()
tick = liftBus . BusM.tick

{-# INLINE tickOnce #-}
tickOnce :: CPU ()
tickOnce = Nes.CPU.Monad.tick 1

instance MemoryInterface () CPU where
    {-# INLINE readByte #-}
    readByte n () = do
        res <- liftBus (Nes.Memory.readByte n ())
        tickOnce
        return res

    {-# INLINE readAddr #-}
    readAddr n () = do
        res <- liftBus (Nes.Memory.readAddr n ())
        tick 2
        return res

    {-# INLINE writeByte #-}
    writeByte byte dest () = do
        liftBus (Nes.Memory.writeByte byte dest ())
        tickOnce

    {-# INLINE writeAddr #-}
    writeAddr byte dest () = do
        liftBus (Nes.Memory.writeAddr byte dest ())
        tick 2

{-# INLINE incrementPC #-}
incrementPC :: CPU ()
incrementPC = pc += 1

-- | Read Word8 from memory, using the program counter as offset
{-# INLINE readAtPC #-}
readAtPC :: CPU Byte
readAtPC = usesM pc (`readByte` ())

popStackByte :: CPU Byte
popStackByte = do
    newRegS <- uses registerS (+ 1)
    registerS .= newRegS
    readByte (stackAddr + byteToAddr newRegS) ()

{-# INLINE popStackAddr #-}
popStackAddr :: CPU Addr
popStackAddr = liftA2 bytesToAddr popStackByte popStackByte

pushByteStack :: Byte -> CPU ()
pushByteStack byte = do
    regS <- use registerS
    writeByte byte (stackAddr + byteToAddr regS) ()
    register S += (-1)

-- | If the argument is True, the pushed value will have the B Flag set
pushStatusRegister :: Bool -> CPU ()
pushStatusRegister b = do
    s <- use status
    let value = unSR $ setFlag Unusued $ setFlag' BFlag b s
    pushByteStack value

-- | Pops value on the stack, clear BFlag and sets the results value as status register
popStatusRegister :: CPU ()
popStatusRegister = do
    value <- fromByte <$> popStackByte
    -- TODO Breaks Nestest
    let s = clearFlag Unusued $ clearFlag BFlag value
    status .= s

{-# INLINE pushAddrStack #-}
pushAddrStack :: Addr -> CPU ()
pushAddrStack addr = do
    let high = unsafeAddrToByte (shiftR addr 8)
        low = unsafeAddrToByte addr
    pushByteStack high
    pushByteStack low

-- | Resets the state of the CPU
reset :: CPU ()
reset = do
    set newCPUState
    (pc .=) =<< readAddr 0xfffc ()
