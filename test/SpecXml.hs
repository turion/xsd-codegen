{-# LANGUAGE OverloadedStrings #-}

-- | Test suite: validates XML files against generated parsers and xmllint.
--
-- Run with:
--
-- @
-- cabal test xsd-codegen-xml-test
-- @
module Main where

import Data.Functor ((<&>))
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeBaseName)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import XSD.Helpers (Validation (..))
import XSD.Testing
  ( checkExpectedErrors
  , checkExpectedValue
  , discoverXmlFiles
  , parseXmlFile
  )

import qualified Data.XML.Types

import SpecCommon

main :: IO ()
main = defaultMain =<< allTests

allTests :: IO TestTree
allTests = do
  singleTests <- mapM mkSchemaTests allSchemas
  multiTests  <- mapM mkMultiSchemaTests allMultiSchemas
  pure $ testGroup "xsd-codegen: XML validation"
    [ testGroup "Single entry point schemas" singleTests
    , testGroup "Multi entry point schemas"  multiTests
    ]

-- =========================================================
--  Test tree builders
-- =========================================================

-- | Run xmllint to validate an XML file against an XSD schema file.
runXmllint :: FilePath -> FilePath -> IO Bool
runXmllint xsdFile xmlFile = do
  (exitCode, _stdout, _stderr) <-
    readProcessWithExitCode "xmllint" ["--schema", xsdFile, xmlFile, "--noout"] ""
  pure $ exitCode == ExitSuccess

-- | Build common valid/invalid XML test groups.
mkXmlTests :: String -> FilePath -> FilePath -> String -> (Data.XML.Types.Element -> Validation String) -> IO TestTree
mkXmlTests groupName folder xsdFile prefix parser = do
  validFiles   <- discoverXmlFiles folder ("valid_"   ++ prefix)
  invalidFiles <- discoverXmlFiles folder ("invalid_" ++ (if null prefix then "" else prefix ++ "_"))
  pure $ testGroup groupName
    [ testGroup "valid XML" $
        validFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          el <- parseXmlFile xmlPath
          case parser el of
            Success showVal -> assertExpectedValue xmlPath showVal
            Failure errs    -> assertFailure $
              "Generated parser rejected valid XML: " ++ xmlPath
              ++ "\n  Errors: " ++ unlines errs
          runXmllint xsdFile xmlPath >>= (@? ("xmllint rejected valid XML: " ++ xmlPath))
    , testGroup "invalid XML" $
        invalidFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          el <- parseXmlFile xmlPath
          case parser el of
            Success _ -> assertFailure $ "Generated parser accepted invalid XML: " ++ xmlPath
            Failure errs -> assertExpectedErrors xmlPath errs
          runXmllint xsdFile xmlPath >>= \ok -> not ok @? ("xmllint accepted invalid XML: " ++ xmlPath)
    ]

-- | Tests for the sum-type root parser of a multi-root schema.
mkSumTypeTests :: FilePath -> (Data.XML.Types.Element -> Validation String) -> IO TestTree
mkSumTypeTests folder rootParser =
  mkXmlTests "Root sum type" folder (folder </> "schema.xsd") "" rootParser

-- | Tests for one root element within a multi-entry-point schema.
mkRootElementTests :: FilePath -> FilePath -> (String, Data.XML.Types.Element -> Validation String) -> IO TestTree
mkRootElementTests folder xsdFile (rootName, parser) =
  mkXmlTests rootName folder xsdFile rootName parser

-- | Build the XML test tree for a single schema.
mkSchemaTests :: SchemaTestCase -> IO TestTree
mkSchemaTests stc = do
  let xsdFile = stcFolder stc </> "schema.xsd"
  xmlTests <- mkXmlTests "XML" (stcFolder stc) xsdFile "" (stcParser stc)
  pure $ testGroup (stcName stc) [xmlTests]

-- | Build the XML test tree for a multi-entry-point schema.
mkMultiSchemaTests :: MultiSchemaTestCase -> IO TestTree
mkMultiSchemaTests mstc = do
  let folder  = stcFolder stc
      xsdFile = folder </> "schema.xsd"
      stc     = SchemaTestCase (mstcName mstc) (mstcRootParser mstc)
  rootTests <- mapM (mkRootElementTests folder xsdFile) (mstcParsers mstc)
  sumTests  <- mkSumTypeTests folder (mstcRootParser mstc)
  pure $ testGroup (mstcName mstc) (rootTests ++ [sumTests])

-- =========================================================
--  Golden file assertions
-- =========================================================

assertExpectedValue :: FilePath -> String -> IO ()
assertExpectedValue xmlPath showVal = do
  result <- checkExpectedValue xmlPath showVal
  case result of
    Nothing  -> pure ()
    Just msg -> assertFailure msg

assertExpectedErrors :: FilePath -> [String] -> IO ()
assertExpectedErrors xmlPath errs = do
  result <- checkExpectedErrors xmlPath errs
  case result of
    Nothing  -> pure ()
    Just msg -> assertFailure msg
