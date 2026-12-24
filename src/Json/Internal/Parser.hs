{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser
  ( Parser, Context(..), Problem(..)
  , json, value
  , null, false, true, boolean
  , number
  , string
  , array
  , object
  ) where

import qualified Data.Char as Char
import qualified Data.Text as T
import qualified Parser.Advanced as P

import Control.Monad ((<$!>))
import Data.Text (Text)
import Json.Internal.Json
import Parser.Advanced ((|>), (|=), (|.), (<|>), Sequence(..), succeed)
import Prelude hiding (null)


type Parser a = P.Parser Context Problem a


data Context
  = InString
  | InEscaped
  deriving (Eq, Show)


data Problem
  = ExpectedNull
  | ExpectedFalse
  | ExpectedTrue
  | ExpectedLeadingMinus
  | ExpectedZero
  | ExpectedOneToNine
  | ExpectedFractionDigit
  | ExpectedExponentPlus
  | ExpectedExponentMinus
  | ExpectedExponentDigit
  | ExpectedOpenQuotationMark
  | ExpectedCloseQuotationMark
  | ExpectedUnescaped
  | ExpectedEscape
  | ExpectedHexDigit
  | ExpectedChar Char
  | ExpectedLeftSquareBracket
  | ExpectedElementSeparator
  | ExpectedRightSquareBracket
  | ExpectedLeftCurlyBracket
  | ExpectedFieldSeparator
  | ExpectedNameSeparator
  | ExpectedRightCurlyBracket
  | ExpectedEnd
  deriving (Eq, Show)



-- Json


json :: Parser Json
json =
  succeed id
    |. ws
    |= value
    |. end


value :: Parser Json
value =
  P.oneOf
    [ null
    , Boolean <$> boolean
    , Number <$> number
    , String <$> string
    , Array <$> array
    , Object <$> object
    ]



-- Literals


null :: Parser Json
null = Null <$ lexeme (literal ExpectedNull "null")


false :: Parser Bool
false = False <$ lexeme (literal ExpectedFalse "false")


true :: Parser Bool
true = True <$ lexeme (literal ExpectedTrue "true")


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
    leadingSign = minus ExpectedLeadingMinus <|> succeed Plus

    naturalNumber :: Parser Text
    naturalNumber = zero <|> positiveNumber

    zero :: Parser Text
    zero = getChompedText (P.chompIf ExpectedZero (== '0'))

    positiveNumber :: Parser Text
    positiveNumber =
      succeed ()
        |. oneToNine
        |. zeroOrMoreDigits
        |> getChompedText

    oneToNine :: Parser ()
    oneToNine = P.chompIf ExpectedOneToNine isNonZeroDigit

    isNonZeroDigit :: Char -> Bool
    isNonZeroDigit ch = Char.isDigit ch && ch /= '0'

    zeroOrMoreDigits :: Parser ()
    zeroOrMoreDigits = P.chompWhile Char.isDigit

    fractionalPart :: Parser Text
    fractionalPart =
      succeed id
        |. decimalPoint
        |= getChompedText (P.chompOneOrMore ExpectedFractionDigit Char.isDigit)

    decimalPoint :: Parser ()
    decimalPoint =
      --
      -- This doesn't progress when it fails and since the fractional part
      -- is optional the problem we give it will NEVER be seen.
      --
      P.chompIf (ExpectedChar '.') (== '.')

    exponentPart :: Parser (Sign, Text)
    exponentPart =
      succeed (,)
        |. e
        |= exponentSign
        |= getChompedText (P.chompOneOrMore ExpectedExponentDigit Char.isDigit)

    e :: Parser ()
    e =
      --
      -- This doesn't progress when it fails and since the exponent part
      -- is optional the problem we give it will NEVER be seen.
      --
      P.chompIf (ExpectedChar 'e') (\ch -> ch == 'e' || ch == 'E')

    exponentSign :: Parser Sign
    exponentSign = minus ExpectedExponentMinus <|> plus <|> succeed Plus

    minus :: Problem -> Parser Sign
    minus x = Minus <$ symbol x "-"

    plus :: Parser Sign
    plus = Plus <$ symbol ExpectedExponentPlus "+"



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
    |= P.inContext InString restString
    |> lexeme
  where
    restString :: Parser Text
    restString = characters |. endString

    beginString :: Parser ()
    beginString = P.chompIf ExpectedOpenQuotationMark (== quotationMarkChar)

    endString :: Parser ()
    endString = P.chompIf ExpectedCloseQuotationMark (== quotationMarkChar)

    characters :: Parser Text
    characters = T.pack <$> P.zeroOrMore character

    character :: Parser Char
    character = unescaped <|> escaped

    unescaped :: Parser Char
    unescaped = P.charIf ExpectedUnescaped isUnescaped

    isUnescaped :: Char -> Bool
    isUnescaped ch =
         ch >= '\x20'
      && ch <= '\x10FFFF'
      && ch /= quotationMarkChar
      && ch /= reverseSolidusChar

    escaped :: Parser Char
    escaped = escape *> P.inContext InEscaped escapeCode

    escape :: Parser ()
    escape = P.chompIf ExpectedEscape (== '\x5C')

    escapeCode :: Parser Char
    escapeCode =
      P.oneOf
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
    backspace =
      '\x08' <$ chompChar 'b'

    formFeed :: Parser Char
    formFeed =
      '\x0C' <$ chompChar 'f'

    lineFeed :: Parser Char
    lineFeed =
      '\x0A' <$ chompChar 'n'

    carriageReturn :: Parser Char
    carriageReturn =
      '\x0D' <$ chompChar 'r'

    tab :: Parser Char
    tab =
      '\x09' <$ chompChar 't'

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
    hexDigit = P.charIf ExpectedHexDigit Char.isHexDigit

    char :: Char -> Parser Char
    char ch = P.charIf (ExpectedChar ch) (== ch)

    chompChar :: Char -> Parser ()
    chompChar ch = P.chompIf (ExpectedChar ch) (== ch)



-- Arrays


array :: Parser Array
array =
  --
  -- array = begin-array [ value *( element-separator value ) ] end-array
  --
  lexeme $ P.sequenceOf $
    Sequence
      { seqStart = P.token (P.Token "[" ExpectedLeftSquareBracket)    -- begin-array
      , seqContext = Nothing
      , seqSeparator = P.token (P.Token "," ExpectedElementSeparator) -- element-separator
      , seqEnd = P.token (P.Token "]" ExpectedRightSquareBracket)     -- end-array
      , seqSpaces = ws
      , seqItem = const value
      , seqTrailing = P.Forbidden
      }



-- Objects


object :: Parser Object
object =
  --
  -- object = begin-object [ member *( field-separator member ) ] end-object
  -- member = string name-separator value
  --
  lexeme $ P.sequenceOf $
    Sequence
      { seqStart = P.token (P.Token "{" ExpectedLeftCurlyBracket)   -- begin-object
      , seqContext = Nothing
      , seqSeparator = P.token (P.Token "," ExpectedFieldSeparator) -- field-separator
      , seqEnd = P.token (P.Token "}" ExpectedRightCurlyBracket)    -- end-object
      , seqSpaces = ws
      , seqItem = const member
      , seqTrailing = P.Forbidden
      }
  where
    member :: Parser (Text, Json)
    member =
      succeed (,)
        |= string
        |. lexeme nameSeparator
        |= value

    nameSeparator :: Parser ()
    nameSeparator = P.chompIf ExpectedNameSeparator (== ':')



-- Helpers


symbol :: Problem -> Text -> Parser ()
symbol x t = P.symbol (P.Token t x)


literal :: Problem -> Text -> Parser ()
literal x t = P.keyword Char.isAlphaNum (P.Token t x)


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
  where
    isSpace :: Char -> Bool
    isSpace ch =
         ch == '\x20'
      || ch == '\x09'
      || ch == '\x0A'
      || ch == '\x0D'


getChompedText :: Parser a -> Parser Text
getChompedText =
  (T.copy <$!>) . P.getChompedText


end :: Parser ()
end = P.end ExpectedEnd
