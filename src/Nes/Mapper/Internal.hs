module Nes.Mapper.Internal (MkMapper) where

import Data.Word

-- | Type of the function defined for each mapper to identify the mapper + board
type MkMapper a =
    -- | The mapper number
    Word16 ->
    -- | The submapper number, if exists
    Maybe Word8 ->
    Maybe a
