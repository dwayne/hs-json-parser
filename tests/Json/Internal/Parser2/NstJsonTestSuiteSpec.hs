{-# LANGUAGE OverloadedStrings #-}

module Json.Internal.Parser2.NstJsonTestSuiteSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import qualified Json.Internal.Parser2 as P

import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sortOn)
import Data.Text (Text)
import Data.Text.Encoding.Error (UnicodeException)
import Parser.Advanced (run)
import System.Directory (listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.Hspec



--
-- nst/JSONTestSuite
--
-- https://github.com/nst/JSONTestSuite
--


spec :: Spec
spec = do
  maybeDir <- runIO $ lookupEnv "JSON_TEST_SUITE"
  case maybeDir of
    Just dir ->
      buildNstJsonTestSuiteSpec dir

    Nothing ->
      it "skips nst/JSONTestSuite" $ do
        pendingWith "set JSON_TEST_SUITE to run nst/JSONTestSuite"


buildNstJsonTestSuiteSpec :: FilePath -> Spec
buildNstJsonTestSuiteSpec dir = do
  files <- runIO $ sortOn id . filter (".json" `isSuffixOf`) <$> listDirectory dir
  describe "nst/JSONTestSuite" $
    mapM_ (oneTestCase dir) files


oneTestCase :: FilePath -> FilePath -> Spec
oneTestCase dir name = do
  result <- runIO $ getFileContents (dir </> name)
  case name of
    'y' : '_' : _ -> yTestCase name result
    'n' : '_' : _ -> nTestCase name result
    'i' : '_' : _ -> iTestCase name result
    _ -> it name $ expectationFailure $ "unexpected filename: " ++ name


getFileContents :: FilePath -> IO (Either UnicodeException Text)
getFileContents f = TE.decodeUtf8' <$> BS.readFile f


yTestCase :: FilePath -> Either UnicodeException Text -> Spec
yTestCase name (Right content) = it ("parses " ++ name) $ (run P.json content) `shouldSatisfy` isRight
yTestCase name (Left e) = it name $ unexpectedUtf8DecodeError e


nTestCase :: FilePath -> Either UnicodeException Text -> Spec
nTestCase name (Right content) = it ("does not parse " ++ name) $ (run P.json content) `shouldSatisfy` isLeft
nTestCase name (Left e) =
  let
    containsOneOf :: FilePath -> [String] -> Bool
    containsOneOf s = any (`isInfixOf` s)

    invalidUtf8Substrings :: [String]
    invalidUtf8Substrings =
      [ "invalid-utf8"
      , "invalid_utf8"
      , "invalid-utf-8"
      , "incomplete_UTF8"
      , "lone_continuation_byte"
      , "single_eacute"
      ]
  in
  if name `containsOneOf` invalidUtf8Substrings then
    it ("expects UTF-8 decode error for " ++ name) pass

  else
    it name $ unexpectedUtf8DecodeError e


iTestCase :: FilePath -> Either UnicodeException Text -> Spec
iTestCase name (Right content) =
  if "i_structure_UTF-8_BOM_empty_object" `isPrefixOf` name then
    it ("does not parse " ++ name) $
      run P.json content `shouldSatisfy` isLeft

  else
    it ("parses " ++ name) $
      run P.json content `shouldSatisfy` isRight

iTestCase name (Left e) =
  if "i_string" `isPrefixOf` name then
    it ("expects UTF-8 decode error for " ++ name) pass

  else
    it name $ unexpectedUtf8DecodeError e


pass :: Expectation
pass = return ()


unexpectedUtf8DecodeError :: UnicodeException -> Expectation
unexpectedUtf8DecodeError e = expectationFailure ("unexpected UTF-8 decode error " ++ show e)
