{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser2
  ( Parser, Problem(..)
  , null, false, true, boolean
  , number
  , string
  ) where

import qualified Data.Char as Char
import qualified Data.Text as T
import qualified Parser.Advanced as P

import Control.Monad ((<$!>))
import Data.Char (isAlphaNum, isDigit)
import Data.Text (Text)
import Data.Void (Void)
import Json.Internal.Json
import Parser.Advanced ((|>), (|=), (|.), (<|>), succeed)
import Prelude hiding (null)


type Parser a = P.Parser Void Problem a


data Problem
  = ExpectedToken Text
  | ExpectedSymbol Text
  | ExpectedKeyword Text
  | ExpectedDigit
  | ExpectedOpenQuotationMark
  | ExpectedCloseQuotationMark
  | ExpectedUnescaped
  | ExpectedEscape
  | ExpectedHexDigit
  | ExpectedChar Char
  | ExpectedEnd
  deriving (Eq, Show)



-- Literals


null :: Parser Json
null =
  succeed Null |. keyword_ "null"


false :: Parser Bool
false =
  succeed False |. keyword_ "false"


true :: Parser Bool
true =
  succeed True |. keyword_ "true"


boolean :: Parser Bool
boolean = false <|> true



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
    leadingSign = minus <|> succeed Plus

    naturalNumber :: Parser Text
    naturalNumber = zero <|> positiveNumber

    zero :: Parser Text
    zero = getChompedText (token "0")

    positiveNumber :: Parser Text
    positiveNumber =
      succeed ()
        |. oneToNine
        |. zeroOrMoreDigits
        |> getChompedText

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
        |= getChompedText oneOrMoreDigits

    exponentPart :: Parser (Sign, Text)
    exponentPart =
      succeed (,)
        |. e
        |= exponentSign
        |= getChompedText oneOrMoreDigits

    e :: Parser ()
    e =
      --
      -- It doesn't matter the problem we give it since it will
      -- NEVER be seen due to the exponentPart being optional.
      --
      P.chompIf (ExpectedToken "e | E") (\ch -> ch == 'e' || ch == 'E')

    exponentSign :: Parser Sign
    exponentSign = minus <|> plus <|> succeed Plus

    minus :: Parser Sign
    minus = succeed Minus |. symbol "-"

    plus :: Parser Sign
    plus = succeed Plus |. symbol "+"

    oneOrMoreDigits :: Parser ()
    oneOrMoreDigits = P.chompOneOrMore ExpectedDigit isDigit



-- Strings


string :: Parser Text
string =
  --
  -- string = quotation-mark *char quotation-mark
  --
  -- char = unescaped /
  --   escape (
  --     %x22 /            ; "    quotation mark  U+0022
  --     %x5C /            ; \    reverse solidus U+005C
  --     %x2F /            ; /    solidus         U+002F
  --     %x62 /            ; b    backspace       U+0008
  --     %x66 /            ; f    form feed       U+000C
  --     %x6E /            ; n    line feed       U+000A
  --     %x72 /            ; r    carriage return U+000D
  --     %x74 /            ; t    tab             U+0009
  --     %x75 4HEXDIG )    ; uXXXX                U+XXXX
  --
  -- escape = %x5C         ; \
  --
  -- quotation-mark = %x22 ; "
  --
  -- unescaped = %x20-21 / %x23-5B / %x5D-10FFFF
  --
  succeed id
    |. beginString
    |= characters
    |. endString
    |> lexeme
  where
    beginString :: Parser ()
    beginString = P.chompIf ExpectedOpenQuotationMark (== quotationMarkChar)

    endString :: Parser ()
    endString = P.chompIf ExpectedCloseQuotationMark (== quotationMarkChar)

    characters :: Parser Text
    characters = T.pack <$> P.zeroOrMore character

    character :: Parser Char
    character = unescaped <|> escaped

    unescaped :: Parser Char
    unescaped =
      P.chompIf ExpectedUnescaped isUnescaped
        |> P.mapChompedText (\t _ -> T.head t)

    isUnescaped :: Char -> Bool
    isUnescaped ch =
         ch >= '\x20'
      && ch <= '\x10FFFF'
      && ch /= quotationMarkChar
      && ch /= reverseSolidusChar

    escaped :: Parser Char
    escaped = escape *> escapeCode

    escape :: Parser ()
    escape = P.chompIf ExpectedEscape (== '\x5C')

    escapeCode :: Parser Char
    escapeCode = P.oneOf
      [ quotationMark
      , reverseSolidus
      , solidus
      , backspace
      , formFeed
      , lineFeed
      , carriageReturn
      , tab
      , unicodeEscape
      ]

    quotationMark :: Parser Char
    quotationMark = char quotationMarkChar

    quotationMarkChar :: Char
    quotationMarkChar = '\x22'

    reverseSolidus :: Parser Char
    reverseSolidus = char reverseSolidusChar

    reverseSolidusChar :: Char
    reverseSolidusChar = '\x5C'

    solidus :: Parser Char
    solidus = char '/'

    backspace :: Parser Char
    backspace = succeed '\x08' |. chompChar 'b'

    formFeed :: Parser Char
    formFeed = succeed '\x0C' |. chompChar 'f'

    lineFeed :: Parser Char
    lineFeed = succeed '\x0A' |. chompChar 'n'

    carriageReturn :: Parser Char
    carriageReturn = succeed '\x0D' |. chompChar 'r'

    tab :: Parser Char
    tab = succeed '\x09' |. chompChar 't'

    unicodeEscape :: Parser Char
    unicodeEscape =
      succeed fromCodePoint
        |. chompChar 'u'
        |= hexDigit
        |= hexDigit
        |= hexDigit
        |= hexDigit

    fromCodePoint :: Char -> Char -> Char -> Char -> Char
    fromCodePoint a b c d =
      let
        --
        -- N.B. The performance of this could probably be improved by using bit shifts.
        --
        -- The key insight is to notice that 16^3 = (2^4)^3 = 2^(4*3) = 2^12.
        --
        -- Hence,
        --
        --   Char.digitToInt a * 4096 == Char.digitToInt a `shiftL` 12
        --
        -- , where shiftL comes from Data.Bits.
        --
        n =
            Char.digitToInt a * 4096 -- (4096 = 16^3)
          + Char.digitToInt b * 256  -- ( 256 = 16^2)
          + Char.digitToInt c * 16   -- (  16 = 16^1)
          + Char.digitToInt d        -- (   1 = 16^0)
      in
      Char.chr n

    hexDigit :: Parser Char
    hexDigit =
      P.chompIf ExpectedHexDigit Char.isHexDigit
        |> P.mapChompedText (\t _ -> T.head t)

    char :: Char -> Parser Char
    char ch = succeed ch |. chompChar ch

    chompChar :: Char -> Parser ()
    chompChar ch = P.chompIf (ExpectedChar ch) (== ch)



-- Helpers


token_ :: Text -> Parser ()
token_ = lexeme . token


token :: Text -> Parser ()
token t = P.token (P.Token t (ExpectedToken t))


symbol_ :: Text -> Parser ()
symbol_ = lexeme . symbol


symbol :: Text -> Parser ()
symbol t = P.symbol (P.Token t (ExpectedSymbol t))


keyword_ :: Text -> Parser ()
keyword_ t =
  lexeme $ P.keyword isAlphaNum (P.Token t (ExpectedKeyword t))


lexeme :: Parser a -> Parser a
lexeme = P.lexeme ws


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


getChompedText :: Parser a -> Parser Text
getChompedText =
  (T.copy <$!>) . P.getChompedText
