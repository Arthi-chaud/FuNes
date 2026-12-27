module Nes.Rom.Header.Parser (Parser, HeaderParsingError) where

import Data.ByteString (ByteString)
import Data.Void
import qualified Text.Megaparsec as Parsec

type HeaderParsingError = String
type Parser = Parsec.Parsec Void ByteString
