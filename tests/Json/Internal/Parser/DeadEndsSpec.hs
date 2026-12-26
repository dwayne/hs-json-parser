{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser.DeadEndsSpec (spec) where

import qualified Data.Text as T
import qualified Json.Internal.Parser as P

import Control.Monad (replicateM)
import Data.Bifunctor (first)
import Data.List (isSuffixOf, nub, sortOn)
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

    --
    -- Four facts hold for every input that fails. Error messages rely on them.
    --
    -- 1. There is at least one dead end, so there is always something to report.
    -- 2. The dead ends share one position, so there is one place to point at.
    -- 3. The context stacks are nested: each one is the end of any longer one.
    --    So the longest stack has every context. For example, [x] has the stacks
    --    [InElement 0, InArray] and [InArray].
    -- 4. None of the problems is NeverReported. If one is, then a part of the
    --    grammar that was optional no longer is, and it needs its own problem.
    --
    describe "every failure" $ do
      it "has at least one dead end" $
        failuresWhere null `shouldBe` []

      it "has dead ends that share one position" $
        let
          position deadEnd = ( deadEndRow deadEnd, deadEndCol deadEnd )
        in
        failuresWhere ((> 1) . length . nub . map position) `shouldBe` []

      it "has nested context stacks" $
        let
          nested stacks = and (zipWith isSuffixOf stacks (drop 1 stacks))
        in
        failuresWhere (not . nested . sortOn length . map deadEndContextStack) `shouldBe` []

      it "doesn't have NeverReported" $
        failuresWhere (any ((== NeverReported) . deadEndProblem)) `shouldBe` []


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


--
-- The first 10 inputs that fail with dead ends that satisfy the condition.
--
failuresWhere :: ([DeadEnd Context Problem] -> Bool) -> [Text]
failuresWhere condition =
  take 10 [ input | input <- inputs, Left deadEnds <- [ run P.json input ], condition deadEnds ]


--
-- Every way to join up to 4 pieces. Most of them aren't valid JSON.
--
inputs :: [Text]
inputs =
  let
    pieces = [ "[", "]", "{", "}", ",", ":", "\"a\"", "\"", "\\", "u", "1", "-", ".", "e", "x" ]
  in
  [ T.concat chosen | n <- [ 0 .. 4 ], chosen <- replicateM n pieces ]
