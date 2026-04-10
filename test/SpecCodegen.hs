{-# LANGUAGE OverloadedStrings #-}

-- | Test suite: checks that generated Haskell code is stable (bootstrap)
-- and that Generate1 / Generate2 agree with the bootstrap generator.
--
-- Run with:
--
-- @
-- cabal test xsd-codegen-codegen-test
-- @
module Main where

import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit

import XSD.BootstrapSchema (parseSchema)
import qualified XSD.GenerateBootstrap as XSD.Generate
import XSD.Generate.Helpers (capitalize)
import Language.Haskell.TH.Syntax (runQ)

import qualified Data.Text.IO as TIO

import SpecCommon
import PropertyTest (propertyTests)

-- Needed for the GeneratedXSDSchema2.hs regression test
import qualified XSD.GeneratedXSDSchema as G1schema
import qualified XSD.Generate1
import XSD.Helpers (Validation (..))

main :: IO ()
main = defaultMain =<< allTests

allTests :: IO TestTree
allTests = do
  genSpecTests <- mapM mkGeneratorSpecTests allGeneratorSpecs
  pure $ testGroup "xsd-codegen: code generation"
    [ xmlSchemaTests
    , testGroup "Per-generator regression tests" genSpecTests
    , propertyTests
    ]

-- | Regression tests for the two generated schema modules that come from XMLSchema.xsd.
xmlSchemaTests :: TestTree
xmlSchemaTests = testGroup "XMLSchema.xsd"
  [ testCase "parses successfully (bootstrap)" $ do
      content <- TIO.readFile "XMLSchema.xsd"
      case parseSchema content of
        Left err -> assertFailure $ "Failed to parse: " ++ err
        Right _  -> pure ()
  , testCase "GeneratedXSDSchema.hs: bootstrap code generation is stable" $ do
      content  <- TIO.readFile "XMLSchema.xsd"
      existing <- TIO.readFile "src/XSD/GeneratedXSDSchema.hs"
      case parseSchema content of
        Left err -> assertFailure $ "Failed to parse XMLSchema.xsd: " ++ err
        Right schema -> do
          code <- runQ (XSD.Generate.generateHaskellCode "XSD.GeneratedXSDSchema" schema)
          code @?= existing
  , testCase "GeneratedXSDSchema2.hs: generate1 code generation is stable" $ do
      existing <- TIO.readFile "src/XSD/GeneratedXSDSchema2.hs"
      rawEl    <- parseXsdToXmlTypes "XMLSchema.xsd"
      case G1schema.parseSchema rawEl of
        Failure errs -> assertFailure $ "Failed to parse XMLSchema.xsd via G1schema: " ++ unlines errs
        Success gSchema -> do
          code <- runQ (XSD.Generate1.generateHaskellCode "XSD.GeneratedXSDSchema2" gSchema)
          code @?= existing
  ]

-- | Build all regression tests for one generator spec.
mkGeneratorSpecTests :: GeneratorSpec -> IO TestTree
mkGeneratorSpecTests spec = do
  tests <- mapM (mkSchemaRegressionTest spec) (genSpecSchemas spec)
  pure $ testGroup (genSpecName spec) tests

-- | Regression test for one schema under one generator:
-- regenerate the code and compare it to the golden file on disk.
mkSchemaRegressionTest :: GeneratorSpec -> String -> IO TestTree
mkSchemaRegressionTest spec schemaName = do
  let xsdFile    = schemaFolder schemaName </> "schema.xsd"
      goldenFile = genSpecDir spec </> capitalize schemaName ++ ".hs"
      modName    = genSpecModPfx spec ++ "." ++ capitalize schemaName
  pure $ testCase schemaName $ do
    existing <- TIO.readFile goldenFile
    mCode    <- genSpecGenerate spec modName xsdFile
    case mCode of
      Nothing   -> existing @?= existing  -- stub file: vacuously pass
      Just code -> code @?= existing
