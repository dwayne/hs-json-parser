{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser2
  ( Parser, Context(..), Problem(..)
  , null, false, true, boolean
  ) where

import qualified Parser.Advanced as P

import Data.Char (isAlphaNum)
import Data.Text (Text)
import Json.Internal.Json
import Parser.Advanced ((|=), (|.), orElse)
import Prelude hiding (null)


type Parser a = P.Parser Context Problem a


data Context
  = Context
  deriving (Eq, Show)


data Problem
  = ExpectedKeyword Text
  | ExpectedEnd
  deriving (Eq, Show)


-- TODO: Parser literals.


-- Literals


null :: Parser Json
null =
  P.succeed Null |. keyword "null"


false :: Parser Bool
false =
  P.succeed False |. keyword "false"


true :: Parser Bool
true =
  P.succeed True |. keyword "true"


boolean :: Parser Bool
boolean = false `orElse` true



-- Helpers


keyword :: Text -> Parser ()
keyword t =
  lexeme $ P.keyword isAlphaNum (P.Token t (ExpectedKeyword t))


lexeme :: Parser a -> Parser a
lexeme p =
  P.succeed id
    |= p
    |. spaces


spaces :: Parser ()
spaces =
  P.chompWhile isSpace


isSpace :: Char -> Bool
isSpace ch =
     ch == '\x20'
  || ch == '\x09'
  || ch == '\x0A'
  || ch == '\x0D'
