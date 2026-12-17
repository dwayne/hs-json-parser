{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser2Spec (spec) where

import qualified Json.Internal.Parser2 as P

import Data.Text (Text)
import Json.Internal.Json
import Json.Internal.Parser2 (Context(..), Problem(..))
import Parser.Advanced ((|.), DeadEnd(..), Located(..), Parser, run, end)
import Test.Hspec


spec :: Spec
spec =
  describe "Json.Internal.Parser2" $ do
    nullSpec
    falseSpec
    trueSpec
    booleanSpec
    numberSpec
    stringSpec
    arraySpec
    objectSpec
    valueSpec
    problemsSpec


nullSpec :: Spec
nullSpec =
  describe "null" $ do
    it "parses \"null\"" $ do
      runTillEnd P.null "null" `shouldBe` Right Null

      runTillEnd P.null "NULL" `shouldBe` Left (deadEnd 1 1 ExpectedNull)
      runTillEnd P.null "Null" `shouldBe` Left (deadEnd 1 1 ExpectedNull)
      runTillEnd P.null "nullish" `shouldBe` Left (deadEnd 1 1 ExpectedNull)

    it "does not parse the empty string" $
      runTillEnd P.null "" `shouldBe` Left (deadEnd 1 1 ExpectedNull)

    it "consumes trailing spaces" $
      runTillEnd P.null "null " `shouldBe` Right Null


falseSpec :: Spec
falseSpec =
  describe "false" $ do
    it "parses \"false\"" $ do
      runTillEnd P.false "false" `shouldBe` Right False

      runTillEnd P.false "FALSE" `shouldBe` Left (deadEnd 1 1 ExpectedFalse)
      runTillEnd P.false "False" `shouldBe` Left (deadEnd 1 1 ExpectedFalse)
      runTillEnd P.false "falsey" `shouldBe` Left (deadEnd 1 1 ExpectedFalse)

    it "does not parse the empty string" $
      runTillEnd P.false "" `shouldBe` Left (deadEnd 1 1 ExpectedFalse)

    it "consumes trailing spaces" $
      runTillEnd P.false "false " `shouldBe` Right False


trueSpec :: Spec
trueSpec =
  describe "true" $ do
    it "parses \"true\"" $ do
      runTillEnd P.true "true" `shouldBe` Right True

      runTillEnd P.true "TRUE" `shouldBe` Left (deadEnd 1 1 ExpectedTrue)
      runTillEnd P.true "True" `shouldBe` Left (deadEnd 1 1 ExpectedTrue)
      runTillEnd P.true "trueish" `shouldBe` Left (deadEnd 1 1 ExpectedTrue)

    it "does not parse the empty string" $
      runTillEnd P.true "" `shouldBe` Left (deadEnd 1 1 ExpectedTrue)

    it "consumes trailing spaces" $
      runTillEnd P.true "true " `shouldBe` Right True


booleanSpec :: Spec
booleanSpec =
  describe "boolean" $ do
    it "parses \"true\" or \"false\"" $ do
      runTillEnd P.boolean "true" `shouldBe` Right True
      runTillEnd P.boolean "false" `shouldBe` Right False

    it "does not parse the empty string" $
      runTillEnd P.boolean "" `shouldBe`
        Left
          [ DeadEnd 1 1 ExpectedFalse []
          , DeadEnd 1 1 ExpectedTrue []
          ]

    it "consumes trailing spaces" $ do
      runTillEnd P.boolean "true " `shouldBe` Right True
      runTillEnd P.boolean "false " `shouldBe` Right False


numberSpec :: Spec
numberSpec =
  describe "number" $ do
    it "parses zero" $
      runTillEnd P.number "0" `shouldBe` Right (Num Plus "0" Nothing Nothing)

    it "parses negative zero" $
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

    it "does not parse the empty string" $
      runTillEnd P.number "" `shouldBe`
        Left
          [ DeadEnd 1 1 ExpectedZero []
          , DeadEnd 1 1 ExpectedOneToNine []
          ]

    it "consumes trailing spaces" $
      runTillEnd P.number "0 " `shouldBe` Right (Num Plus "0" Nothing Nothing)


stringSpec :: Spec
stringSpec =
  describe "string" $ do
    it "parses the empty string" $
      runTillEnd P.string "\"\"" `shouldBe` Right ""

    it "parses one or more spaces" $ do
      runTillEnd P.string "\" \"" `shouldBe` Right " "
      runTillEnd P.string "\"  \"" `shouldBe` Right "  "
      runTillEnd P.string "\"   \"" `shouldBe` Right "   "

    it "parses unescaped characters" $
      runTillEnd P.string "\"abcdef0123ABC!@#$%\"" `shouldBe` Right "abcdef0123ABC!@#$%"

    it "parses escaped characters" $ do
      runTillEnd P.string "\"\\\"\"" `shouldBe` Right "\""
      runTillEnd P.string "\"\\\\\"" `shouldBe` Right "\\"
      runTillEnd P.string "\"\\/\"" `shouldBe` Right "/"
      runTillEnd P.string "\"\\b\"" `shouldBe` Right "\b"
      runTillEnd P.string "\"\\f\"" `shouldBe` Right "\f"
      runTillEnd P.string "\"\\n\"" `shouldBe` Right "\n"
      runTillEnd P.string "\"\\r\"" `shouldBe` Right "\r"
      runTillEnd P.string "\"\\t\"" `shouldBe` Right "\t"

    it "parses unicode escapes" $ do
      runTillEnd P.string "\"\\u0022\"" `shouldBe` Right "\""
      runTillEnd P.string "\"\\u005C\"" `shouldBe` Right "\\"
      runTillEnd P.string "\"\\u005c\"" `shouldBe` Right "\\"
      runTillEnd P.string "\"\\u002F\"" `shouldBe` Right "/"
      runTillEnd P.string "\"\\u0008\"" `shouldBe` Right "\b"
      runTillEnd P.string "\"\\u000C\"" `shouldBe` Right "\f"
      runTillEnd P.string "\"\\u000A\"" `shouldBe` Right "\n"
      runTillEnd P.string "\"\\u000D\"" `shouldBe` Right "\r"
      runTillEnd P.string "\"\\u0009\"" `shouldBe` Right "\t"

    it "parses blank strings" $ do
      runTillEnd P.string "\"\\n\"" `shouldBe` Right "\n"
      runTillEnd P.string "\"\\t\"" `shouldBe` Right "\t"
      runTillEnd P.string "\"  \\n \\t\\t  \\n  \"" `shouldBe` Right "  \n \t\t  \n  "

    it "parses surrogate code points" $ do
      runTillEnd P.string "\"\\uD800\"" `shouldBe` Right "\xD800"
      runTillEnd P.string "\"\\uDFFF\"" `shouldBe` Right "\xDFFF"
      runTillEnd P.string "\"\\uDEAD\"" `shouldBe` Right "\xDEAD"

    it "consumes trailing spaces" $
      runTillEnd P.string "\"\" " `shouldBe` Right ""


arraySpec :: Spec
arraySpec =
  describe "array" $ do
    it "parses the empty array" $ do
      runTillEnd P.array "[]" `shouldBe` Right []
      runTillEnd P.array "[ ]" `shouldBe` Right []

    it "parses non-empty arrays" $ do
      runTillEnd P.array "[null]" `shouldBe` Right [ Null ]
      runTillEnd P.array "[ null ]" `shouldBe` Right [ Null ]
      runTillEnd P.array "[ false, true ]" `shouldBe` Right [ Boolean False, Boolean True ]
      runTillEnd P.array "[ 1, 2, 3, 4, 5 ]" `shouldBe`
        Right
          [ Number (Num Plus "1" Nothing Nothing)
          , Number (Num Plus "2" Nothing Nothing)
          , Number (Num Plus "3" Nothing Nothing)
          , Number (Num Plus "4" Nothing Nothing)
          , Number (Num Plus "5" Nothing Nothing)
          ]

    it "parses nested arrays" $
      runTillEnd P.array "[[[]]]" `shouldBe` Right [ Array [ Array [] ] ]

    it "parses heterogeneous arrays" $
      runTillEnd P.array "[ null, false, true, 1, [], {} ]" `shouldBe`
        Right
          [ Null
          , Boolean False
          , Boolean True
          , Number (Num Plus "1" Nothing Nothing)
          , Array []
          , Object []
          ]

    it "consumes trailing spaces" $
      runTillEnd P.array "[] " `shouldBe` Right []


objectSpec :: Spec
objectSpec =
  describe "object" $ do
    it "parses the empty object" $ do
      runTillEnd P.object "{}" `shouldBe` Right []
      runTillEnd P.object "{ }" `shouldBe` Right []

    it "parses non-empty objects" $ do
      runTillEnd P.object "{\"a\":null}" `shouldBe` Right [( "a", Null )]
      runTillEnd P.object "{ \"a\": null }" `shouldBe` Right [( "a", Null )]
      runTillEnd P.object
        "{ \"b\": false \
        \, \"c\": true  \
        \, \"d\": 5     \
        \, \"e\": []    \
        \}              "
        `shouldBe`
          Right
            [ ( "b", Boolean False )
            , ( "c", Boolean True )
            , ( "d", Number (Num Plus "5" Nothing Nothing) )
            , ( "e", Array [] )
            ]

    it "parses nested objects" $
      runTillEnd P.object "{ \"x\": { \"y\": {} } }" `shouldBe` Right [( "x", Object [( "y", Object [] )] )]

    it "consumes trailing spaces" $
      runTillEnd P.object "{} " `shouldBe` Right []


valueSpec :: Spec
valueSpec =
  describe "value" $ do
    it "parses a JSON value" $ do
      runTillEnd P.value "null" `shouldBe` Right Null
      runTillEnd P.value "false" `shouldBe` Right (Boolean False)
      runTillEnd P.value "true" `shouldBe` Right (Boolean True)
      runTillEnd P.value "123" `shouldBe` Right (Number (Num Plus "123" Nothing Nothing))
      runTillEnd P.value "\"Hello\"" `shouldBe` Right (String "Hello")
      runTillEnd P.value "[[], null]" `shouldBe` Right (Array [ Array [], Null ])
      runTillEnd P.value "{ \"a\": null }" `shouldBe` Right (Object [( "a", Null )])

    it "consumes trailing spaces" $
      runTillEnd P.value "null " `shouldBe` Right Null


problemsSpec :: Spec
problemsSpec =
  describe "problems" $ do
    describe "with number fails when" $ do
      it "sign but no digits" $
        runTillEnd P.json "-" `shouldBe`
          Left
            [ DeadEnd 1 2 ExpectedZero []
            , DeadEnd 1 2 ExpectedOneToNine []
            ]

      it "a non-zero number starts with zero" $
        runTillEnd P.json "0123" `shouldBe` Left (deadEnd 1 2 ExpectedEnd)

      it "decimal point is not followed by at least one digit" $
        runTillEnd P.json "0." `shouldBe` Left (deadEnd 1 3 ExpectedFractionDigit)

      it "e is not followed by at least one digit" $ do
        runTillEnd P.json "1e" `shouldBe` Left (deadEnd 1 3 ExpectedExponentDigit)
        runTillEnd P.json "1e-" `shouldBe` Left (deadEnd 1 4 ExpectedExponentDigit)
        runTillEnd P.json "1e+" `shouldBe` Left (deadEnd 1 4 ExpectedExponentDigit)

    describe "with string fails when" $ do
      it "does not end with a closing quotation mark" $
        runTillEnd P.json "\"ab" `shouldBe`
          Left
            [ DeadEnd 1 4 ExpectedCloseQuotationMark [Located 1 2 InString]
            ]

      it "does not recognize a character" $
        runTillEnd P.json "\"ab\x19\"" `shouldBe`
          --
          -- A better error might indicate that
          -- \x19 is an unexpected character.
          --
          Left
            [ DeadEnd 1 4 ExpectedCloseQuotationMark [Located 1 2 InString]
            ]

      it "an escape is not followed by a valid character" $
        runTillEnd P.json "\"\\a\"" `shouldBe`
          Left
            [ DeadEnd 1 3 (ExpectedChar '"')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar '\\')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar '/')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar 'b')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar 'f')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar 'n')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar 'r')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar 't')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            , DeadEnd 1 3 (ExpectedChar 'u')
                [ Located 1 3 InEscaped
                , Located 1 2 InString
                ]
            ]

      it "Unicode escape doesn't have 4 hexadecimal digits" $ do
        runTillEnd P.json "\"ab\\u\"" `shouldBe`
          Left
            [ DeadEnd 1 6 ExpectedHexDigit
                [ Located 1 5 InEscaped
                , Located 1 2 InString
                ]
            ]

        runTillEnd P.json "\"ab\\u1\"" `shouldBe`
          Left
            [ DeadEnd 1 7 ExpectedHexDigit
                [ Located 1 5 InEscaped
                , Located 1 2 InString
                ]
            ]

        runTillEnd P.json "\"ab\\u12\"" `shouldBe`
          Left
            [ DeadEnd 1 8 ExpectedHexDigit
                [ Located 1 5 InEscaped
                , Located 1 2 InString
                ]
            ]

        runTillEnd P.json "\"ab\\u123\"" `shouldBe`
          Left
            [ DeadEnd 1 9 ExpectedHexDigit
                [ Located 1 5 InEscaped
                , Located 1 2 InString
                ]
            ]


deadEnd :: Int -> Int -> Problem -> [DeadEnd context Problem]
deadEnd row col x = [ DeadEnd row col x [] ]


runTillEnd :: Parser context Problem a -> Text -> Either [DeadEnd context Problem] a
runTillEnd p = run (p |. end ExpectedEnd)
