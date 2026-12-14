module Json.Internal.Parser2
  ( Parser
  ) where

import qualified Parser.Advanced as P

import Data.Void (Void)


type Parser a = P.Parser Void Void a
