{-# LANGUAGE FlexibleInstances #-}

module Nes.APU.Monad (
    APU (..),
    runAPU,
    modifyDMCAndInterrupt,
) where

import Control.Monad.IO.Class
import Control.Monad.State.Strict (StateT)
import qualified Control.Monad.State.Strict as State
import Data.Bifunctor
import Nes.APU.State
import Nes.APU.State.DMC
import Nes.Internal.MonadState
import Nes.Interrupt

newtype APU a = MkAPU
    { unAPU :: StateT (APUState, InterruptStatus) IO a
    }
    deriving newtype (Functor, Applicative, Monad, MonadIO, MonadFail)

{-# INLINE runAPU #-}
runAPU :: APUState -> InterruptStatus -> APU a -> IO (a, APUState, InterruptStatus)
runAPU !st !s (MkAPU f) = do
    (res, (st', interr)) <- State.runStateT f (st, s)
    pure (res, st', interr)

instance MonadState APUState (APU) where
    {-# INLINE get #-}
    get = MkAPU $ State.gets fst
    {-# INLINE set #-}
    set interr' = MkAPU $ State.modify (first (const interr'))

instance MonadState InterruptStatus (APU) where
    {-# INLINE get #-}
    get = MkAPU $ State.gets snd
    {-# INLINE set #-}
    set interr' = MkAPU $ State.modify (second (const interr'))

{-# INLINE modifyDMCAndInterrupt #-}
modifyDMCAndInterrupt :: (DMC -> InterruptStatus -> (DMC, InterruptStatus)) -> APU ()
modifyDMCAndInterrupt f = do
    dmc' <- use dmc
    i <- get
    let (dmc'', i') = f dmc' i
    dmc .= dmc''
    set i'
