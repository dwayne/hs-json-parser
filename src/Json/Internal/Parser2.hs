{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser2
  ( Parser, Context(..), Problem(..)
  , null, false, true, boolean
  , number
  ) where

import qualified Data.Text as T
import qualified Parser.Advanced as P

import Data.Char (isAlphaNum, isDigit)
import Data.Text (Text)
import Json.Internal.Json
import Parser.Advanced ((|>), (|=), (|.), orElse, succeed)
import Prelude hiding (null)


type Parser a = P.Parser Context Problem a


data Context
  = Context
  deriving (Eq, Show)


data Problem
  = ExpectedToken Text
  | ExpectedSymbol Text
  | ExpectedKeyword Text
  | ExpectedDigit
  | ExpectedEnd
  deriving (Eq, Show)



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



-- Numbers


number :: Parser Number
number =
  --
  -- number = [ minus ] int [ frac ] [ exp ]
  --
  -- minus = %x2D         ; -
  --
  -- int      = zero / ( digit1-9 *DIGIT )
  -- zero     = %x30      ; 0
  -- digit1-9 = %x31-39   ; 1-9
  --
  -- frac          = decimal-point 1*DIGIT
  -- decimal-point = %x2E ; .
  --
  -- exp  = e [ minus / plus ] 1*DIGIT
  -- e    = %x65 / %x45   ; e E
  -- plus = %x2B          ; +
  --
  succeed Num
    |= leadingSign
    |= naturalNumber
    |= P.optional fractionalPart
    |= P.optional exponentPart
    |> lexeme
  where
    leadingSign :: Parser Sign
    leadingSign = minus `orElse` succeed Plus

    naturalNumber :: Parser Text
    naturalNumber = zero `orElse` positiveNumber

    zero :: Parser Text
    zero = getChompedString (token "0")

    positiveNumber :: Parser Text
    positiveNumber =
      succeed ()
        |. oneToNine
        |. zeroOrMoreDigits
        |> getChompedString

    oneToNine :: Parser ()
    oneToNine = P.chompWhile isNonZeroDigit

    isNonZeroDigit :: Char -> Bool
    isNonZeroDigit ch = isDigit ch && ch /= '0'

    zeroOrMoreDigits :: Parser ()
    zeroOrMoreDigits = P.chompWhile isDigit

    fractionalPart :: Parser Text
    fractionalPart =
      succeed id
        |. symbol "."
        |= getChompedString oneOrMoreDigits

    exponentPart :: Parser (Sign, Text)
    exponentPart =
      succeed (,)
        |. e
        |= exponentSign
        |= getChompedString oneOrMoreDigits

    e :: Parser ()
    e =
      --
      -- It doesn't matter the problem we give it since it will
      -- NEVER be seen due to the exponentPart being optional.
      --
      P.chompIf (ExpectedToken "e | E") (\ch -> ch == 'e' || ch == 'E')

    exponentSign :: Parser Sign
    exponentSign = minus `orElse` (plus `orElse` succeed Plus)

    minus :: Parser Sign
    minus = succeed Minus |. symbol "-"

    plus :: Parser Sign
    plus = succeed Plus |. symbol "+"

    oneOrMoreDigits :: Parser ()
    oneOrMoreDigits = P.chompOneOrMore ExpectedDigit isDigit



-- Helpers


token :: Text -> Parser ()
token t =
  P.token (P.Token t (ExpectedToken t))


symbol :: Text -> Parser ()
symbol t =
  P.symbol (P.Token t (ExpectedSymbol t))


keyword :: Text -> Parser ()
keyword t =
  lexeme $ P.keyword isAlphaNum (P.Token t (ExpectedKeyword t))


lexeme :: Parser a -> Parser a
lexeme p =
  P.succeed id
    |= p
    |. ws


getChompedString :: Parser a -> Parser Text
getChompedString =
  P.map T.copy . P.getChompedString


ws :: Parser ()
ws =
  --
  -- ws = *(
  --   %x20 / ; Space
  --   %x09 / ; Horizontal tab
  --   %x0A / ; Line feed or New line
  --   %x0D   ; Carriage return
  -- )
  --
  P.chompWhile isSpace


isSpace :: Char -> Bool
isSpace ch =
     ch == '\x20'
  || ch == '\x09'
  || ch == '\x0A'
  || ch == '\x0D'
