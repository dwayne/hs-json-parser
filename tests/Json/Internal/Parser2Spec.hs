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
    numberSpec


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


numberSpec :: Spec
numberSpec =
  describe "number" $ do
    it "parses zero" $ do
      runTillEnd P.number "0" `shouldBe` Right (Num Plus "0" Nothing Nothing)

    it "parses negative zero" $ do
      runTillEnd P.number "-0" `shouldBe` Right (Num Minus "0" Nothing Nothing)

    it "parses positive integers" $ do
      runTillEnd P.number "1" `shouldBe` Right (Num Plus "1" Nothing Nothing)
      runTillEnd P.number "2" `shouldBe` Right (Num Plus "2" Nothing Nothing)
      runTillEnd P.number "3" `shouldBe` Right (Num Plus "3" Nothing Nothing)
      runTillEnd P.number "4" `shouldBe` Right (Num Plus "4" Nothing Nothing)
      runTillEnd P.number "5" `shouldBe` Right (Num Plus "5" Nothing Nothing)
      runTillEnd P.number "6" `shouldBe` Right (Num Plus "6" Nothing Nothing)
      runTillEnd P.number "7" `shouldBe` Right (Num Plus "7" Nothing Nothing)
      runTillEnd P.number "8" `shouldBe` Right (Num Plus "8" Nothing Nothing)
      runTillEnd P.number "9" `shouldBe` Right (Num Plus "9" Nothing Nothing)
      runTillEnd P.number "123456789" `shouldBe` Right (Num Plus "123456789" Nothing Nothing)

    it "parses negative integers" $ do
      runTillEnd P.number "-1" `shouldBe` Right (Num Minus "1" Nothing Nothing)
      runTillEnd P.number "-2" `shouldBe` Right (Num Minus "2" Nothing Nothing)
      runTillEnd P.number "-3" `shouldBe` Right (Num Minus "3" Nothing Nothing)
      runTillEnd P.number "-4" `shouldBe` Right (Num Minus "4" Nothing Nothing)
      runTillEnd P.number "-5" `shouldBe` Right (Num Minus "5" Nothing Nothing)
      runTillEnd P.number "-6" `shouldBe` Right (Num Minus "6" Nothing Nothing)
      runTillEnd P.number "-7" `shouldBe` Right (Num Minus "7" Nothing Nothing)
      runTillEnd P.number "-8" `shouldBe` Right (Num Minus "8" Nothing Nothing)
      runTillEnd P.number "-9" `shouldBe` Right (Num Minus "9" Nothing Nothing)
      runTillEnd P.number "-123456789" `shouldBe` Right (Num Minus "123456789" Nothing Nothing)

    it "parses numbers with a fractional part" $ do
      runTillEnd P.number "123.456" `shouldBe` Right (Num Plus "123" (Just "456") Nothing)
      runTillEnd P.number "-123.456" `shouldBe` Right (Num Minus "123" (Just "456") Nothing)
      runTillEnd P.number "0.5" `shouldBe` Right (Num Plus "0" (Just "5") Nothing)
      runTillEnd P.number "-0.5" `shouldBe` Right (Num Minus "0" (Just "5") Nothing)
      runTillEnd P.number "0.005" `shouldBe` Right (Num Plus "0" (Just "005") Nothing)
      runTillEnd P.number "0.000" `shouldBe` Right (Num Plus "0" (Just "000") Nothing)
      runTillEnd P.number "-0.000" `shouldBe` Right (Num Minus "0" (Just "000") Nothing)

    it "parses numbers with an exponent part" $ do
      runTillEnd P.number "123.456E78" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Plus, "78")))
      runTillEnd P.number "123.456E+78" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Plus, "78")))
      runTillEnd P.number "123.456E-78" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Minus, "78")))

      runTillEnd P.number "123.456e78" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Plus, "78")))
      runTillEnd P.number "123.456e+78" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Plus, "78")))
      runTillEnd P.number "123.456e-78" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Minus, "78")))

      runTillEnd P.number "123.456E0" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Plus, "0")))
      runTillEnd P.number "123.456E00" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Plus, "00")))
      runTillEnd P.number "123.456E-0" `shouldBe` Right (Num Plus "123" (Just "456") (Just (Minus, "0")))

    it "consumes trailing spaces" $ do
      runTillEnd P.number "0 " `shouldBe` Right (Num Plus "0" Nothing Nothing)


deadEnd :: Int -> Int -> Problem -> [DeadEnd Context Problem]
deadEnd row col x = [ DeadEnd row col x [] ]


runTillEnd :: Parser context Problem a -> Text -> Either [DeadEnd context Problem] a
runTillEnd p = run (p |. end ExpectedEnd)
