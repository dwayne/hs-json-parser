{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser2Spec (spec) where

import qualified Json.Internal.Parser2 as P

import Data.Text (Text)
import Json.Internal.Json
import Json.Internal.Parser2 (Context, Problem(..))
import Parser.Advanced ((|.), DeadEnd(..), Parser, run, end)
import Test.Hspec


spec :: Spec
spec =
  describe "Json.Internal.Parser2" $ do
    nullSpec
    falseSpec
    trueSpec
    booleanSpec


nullSpec :: Spec
nullSpec =
  describe "null" $ do
    it "parses \"null\"" $ do
      runTillEnd P.null "null" `shouldBe` Right Null

      runTillEnd P.null "NULL" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "null"))
      runTillEnd P.null "Null" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "null"))
      runTillEnd P.null "nullish" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "null"))

    it "consumes trailing spaces" $
      runTillEnd P.null "null " `shouldBe` Right Null


falseSpec :: Spec
falseSpec =
  describe "false" $ do
    it "parses \"false\"" $ do
      runTillEnd P.false "false" `shouldBe` Right False

      runTillEnd P.false "FALSE" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "false"))
      runTillEnd P.false "False" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "false"))
      runTillEnd P.false "falsey" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "false"))

    it "consumes trailing spaces" $ do
      runTillEnd P.false "false " `shouldBe` Right False


trueSpec :: Spec
trueSpec =
  describe "true" $ do
    it "parses \"true\"" $ do
      runTillEnd P.true "true" `shouldBe` Right True

      runTillEnd P.true "TRUE" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "true"))
      runTillEnd P.true "True" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "true"))
      runTillEnd P.true "trueish" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "true"))

    it "consumes trailing spaces" $ do
      runTillEnd P.true "true " `shouldBe` Right True


booleanSpec :: Spec
booleanSpec =
  describe "boolean" $ do
    it "parses \"true\" or \"false\"" $ do
      runTillEnd P.boolean "true" `shouldBe` Right True
      runTillEnd P.boolean "false" `shouldBe` Right False

    it "consumes trailing spaces" $ do
      runTillEnd P.boolean "true " `shouldBe` Right True
      runTillEnd P.boolean "false " `shouldBe` Right False


deadEnd :: Int -> Int -> Problem -> [DeadEnd Context Problem]
deadEnd row col x = [ DeadEnd row col x [] ]


runTillEnd :: Parser context Problem a -> Text -> Either [DeadEnd context Problem] a
runTillEnd p = run (p |. end ExpectedEnd)
