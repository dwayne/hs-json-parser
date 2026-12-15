{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser2Spec (spec) where

import qualified Json.Internal.Parser2 as P

import Json.Internal.Json
import Json.Internal.Parser2 (Context, Problem(..))
import Parser.Advanced (DeadEnd(..), run)
import Test.Hspec


spec :: Spec
spec =
  describe "Json.Internal.Parser2" $ do
    nullSpec
    falseSpec
    trueSpec


nullSpec :: Spec
nullSpec =
  describe "null" $ do
    it "parses \"null\"" $ do
      run P.null "null" `shouldBe` Right Null

      run P.null "NULL" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "null"))
      run P.null "Null" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "null"))
      run P.null "nullish" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "null"))

    it "consumes trailing spaces" $
      run P.null "null " `shouldBe` Right Null


falseSpec :: Spec
falseSpec =
  describe "false" $ do
    it "parses \"false\"" $ do
      run P.false "false" `shouldBe` Right False

      run P.false "FALSE" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "false"))
      run P.false "False" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "false"))
      run P.false "falsey" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "false"))

    it "consumes trailing spaces" $ do
      run P.false "false " `shouldBe` Right False


trueSpec :: Spec
trueSpec =
  describe "true" $ do
    it "parses \"true\"" $ do
      run P.true "true" `shouldBe` Right True

      run P.true "TRUE" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "true"))
      run P.true "True" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "true"))
      run P.true "trueish" `shouldBe` Left (deadEnd 1 1 (ExpectedKeyword "true"))

    it "consumes trailing spaces" $ do
      run P.true "true " `shouldBe` Right True


deadEnd :: Int -> Int -> Problem -> [DeadEnd Context Problem]
deadEnd row col x = [ DeadEnd row col x [] ]
