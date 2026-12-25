module Nes.CPU.Interpreter (
    runProgram,
    runProgram',
    interpretWithCallback,
) where

import Control.Monad
import Control.Monad.IO.Class
import Data.Functor
import Data.Map
import Nes.Bus.Monad
import Nes.Bus.State
import Nes.CPU.Instructions.Map
import Nes.CPU.Interrupt (handleInterrupt)
import Nes.CPU.Monad
import Nes.CPU.State
import Nes.Internal.MonadState
import Nes.Interrupt
import Nes.Memory
import Nes.PPU.State (nmiInterrupt)
import Text.Printf

-- | Runs the program that's on the memory (interfaced by the given 'Bus').
--
-- The second argument is a callback run at each loop.
-- If the callback returns false, execution is stopped
--
-- Returns the state of the CPU with the number of ellapsed ticks
runProgram :: BusState -> CPU Bool -> IO (CPUState, Integer)
runProgram prog callback = do
    ((), (cpu, bus)) <-
        runCPU
            (reset >> interpretWithCallback callback)
            newCPUState
            prog
    return (cpu, _cycles bus)

-- | Same as 'runProgram', but uses a given state
runProgram' :: CPUState -> BusState -> CPU Bool -> IO (CPUState, Integer)
runProgram' state prog callback = do
    ((), (cpu, bus)) <-
        runCPU
            (interpretWithCallback callback)
            state
            prog
    return (cpu, _cycles bus)

-- | Interpretation loop of the program
interpretWithCallback :: CPU Bool -> CPU ()
interpretWithCallback callback = do
    hasNmiInterrupt <-
        liftBus
            ( liftPPU $ do
                f <- use nmiInterrupt
                nmiInterrupt .= False
                return f
            )
    when hasNmiInterrupt $ modify $ \s -> s{nmi = True}
    continue <- callback
    when continue $ do
        oldCycleCount <- use cycles
        opCode <- readAtPC
        incrementPC
        forceMultiByte <- go opCode
        newCycleCount <- use cycles
        -- Each opcode should take at least 2 ticks
        -- We cannot just check that addressing is none,
        -- because some opcode w/o addressing take more that 1 cycle
        -- e.g. php
        -- This does not apply to unofficial KIL/JAM opcodes
        when (forceMultiByte && newCycleCount - 1 == oldCycleCount) tickOnce
        handleInterrupt
        interpretWithCallback callback
  where
    {-# INLINE go #-}
    go opcode = case Data.Map.lookup opcode opcodeMap of
        Just (mnemo, f, mode, _) -> f mode $> (mnemo /= "KIL")
        Nothing -> do
            incrementPC
            liftIO $ printf "OP Code not implemented: 0x%x\n" (unByte opcode)
            return False
