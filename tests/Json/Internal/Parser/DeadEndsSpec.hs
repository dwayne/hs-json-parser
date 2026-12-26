{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser.DeadEndsSpec (spec) where

import qualified Data.Text as T
import qualified Json.Internal.Parser as P

import Data.Bifunctor (first)
import Data.List (nub)
import Data.Text (Text)
import Json.Internal.Json (Json)
import Json.Internal.Parser (Context(..), Problem(..))
import Parser.Advanced (DeadEnd(..), Located(..), run)
import Test.Hspec


spec :: Spec
spec =
  describe "Json.Internal.Parser dead ends" $ do
    describe "values" $ do
      stuck "|x" [ ( [], aValue ) ]
      stuck "{} |{}" [ ( [], [ ExpectedEnd ] ) ]

    describe "numbers" $ do
      stuck "-|" [ ( [], [ ExpectedDigit ] ) ]
      stuck "1.|" [ ( [], [ ExpectedFractionDigit ] ) ]
      stuck "1e|" [ ( [], [ ExpectedExponentDigit ] ) ]

    describe "strings" $ do
      stuck "\"abc|" [ ( [ InString ], [ ExpectedCloseQuotationMark ] ) ]
      stuck "\"\\|q\"" [ ( [ InString ], [ ExpectedEscapeCode ] ) ]
      stuck "\"\\u12|\"" [ ( [ InString ], [ ExpectedHexDigit ] ) ]

    describe "arrays" $ do
      stuck "[|x]"
        [ ( [ InElement 0, InArray ], aValue )
        , ( [ InArray ], [ ExpectedRightSquareBracket ] )
        ]
      stuck "[1 |2]" [ ( [ InArray ], [ ExpectedElementSeparator, ExpectedRightSquareBracket ] ) ]
      stuck "[1, |]" [ ( [ InElement 1, InArray ], aValue ) ]

    describe "objects" $ do
      stuck "{|a: 1}" [ ( [ InObject ], [ ExpectedOpenQuotationMark, ExpectedRightCurlyBracket ] ) ]
      stuck "{\"a\" |1}" [ ( [ InField 0 "a", InObject ], [ ExpectedNameSeparator ] ) ]
      stuck "{\"a\": |}" [ ( [ InField 0 "a", InObject ], aValue ) ]
      stuck "{\"a\": 1 |\"b\": 2}" [ ( [ InObject ], [ ExpectedFieldSeparator, ExpectedRightCurlyBracket ] ) ]
      stuck "{\"a\": 1, |}" [ ( [ InObject ], [ ExpectedOpenQuotationMark ] ) ]

    describe "locations" $ do
      it "InString is located at the opening \"" $
        locations " \"abc" `shouldBe` Left [ [ Located 1 2 InString ] ]

      it "InArray is located at the [" $
        locations " [ 1 2]" `shouldBe` Left [ [ Located 1 2 InArray ] ]

      it "InElement is located where the element starts" $
        locations "[1, -x]" `shouldBe` Left [ [ Located 1 5 (InElement 1), Located 1 1 InArray ] ]

      it "InObject is located at the {" $
        locations " { \"a\": 1 2}" `shouldBe` Left [ [ Located 1 2 InObject ] ]

      it "InField is located where the name starts" $
        locations "{\"a\": 1, \"b\" 2}" `shouldBe` Left [ [ Located 1 10 (InField 1 "b"), Located 1 1 InObject ] ]


aValue :: [Problem]
aValue =
  [ ExpectedNull
  , ExpectedFalse
  , ExpectedTrue
  , ExpectedDigit
  , ExpectedOpenQuotationMark
  , ExpectedLeftSquareBracket
  , ExpectedLeftCurlyBracket
  ]


--
-- The | marks where the parser gets stuck. It's removed before parsing.
--
-- Each pair has the contexts, innermost first, and the problems reported in them.
--
stuck :: Text -> [([Context], [Problem])] -> Spec
stuck markedInput expected =
  it (T.unpack markedInput) $
    let
      ( start, rest ) = T.breakOn "|" markedInput

      input = start <> T.drop 1 rest

      col = T.length start + 1

      simplify (DeadEnd r c problem contexts) =
        ( r, c, map locatedContext contexts, problem )
    in
    first (map simplify) (run P.json input) `shouldBe`
      Left [ ( 1, col, contexts, problem ) | ( contexts, problems ) <- expected, problem <- problems ]


--
-- The different context stacks of the dead ends.
--
locations :: Text -> Either [[Located Context]] Json
locations =
  first (nub . map deadEndContextStack) . run P.json
