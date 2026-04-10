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
import Language.Haskell.TH.Syntax (runQ)

import qualified Data.Text.IO as TIO

import SpecCommon
import PropertyTest (propertyTests)

main :: IO ()
main = defaultMain =<< allTests

allTests :: IO TestTree
allTests = do
  multiCodegenTests  <- mapM mkMultiCodegenTests allMultiSchemas
  singleCodegenTests <- mapM mkCodegenTests allSchemas
  pure $ testGroup "xsd-codegen: code generation"
    [ xmlSchemaTests
    , testGroup "Single entry point schemas" singleCodegenTests
    , testGroup "Multi entry point schemas"  multiCodegenTests
    , propertyTests
    ]

-- | Smoke test: XMLSchema.xsd parses successfully via the bootstrap parser.
xmlSchemaTests :: TestTree
xmlSchemaTests = testGroup "XMLSchema.xsd"
  [ testCase "parses successfully" $ do
      content <- TIO.readFile "XMLSchema.xsd"
      case parseSchema content of
        Left err -> assertFailure $ "Failed to parse: " ++ err
        Right _  -> pure ()
  ]

-- | Code generation tests for a single-entry-point schema.
mkCodegenTests :: SchemaTestCase -> IO TestTree
mkCodegenTests stc =
  pure $ testGroup (stcName stc)
    [ regressionTest stc
    , gen1AgreementTest stc
    , gen2AgreementTest stc
    ]

-- | Code generation tests for a multi-entry-point schema.
mkMultiCodegenTests :: MultiSchemaTestCase -> IO TestTree
mkMultiCodegenTests mstc =
  pure $ testGroup (mstcName mstc)
    [ regressionTest stc
    , gen1AgreementTest stc
    , gen2AgreementTest stc
    ]
  where stc = SchemaTestCase (mstcName mstc) (mstcRootParser mstc)

-- | Regression test: regenerate code from XSD and compare to pre-generated file.
regressionTest :: SchemaTestCase -> TestTree
regressionTest stc = testCase "bootstrap: code generation is stable" $ do
  let xsdFile = stcFolder stc </> "schema.xsd"
  content  <- TIO.readFile xsdFile
  existing <- TIO.readFile (stcGenFile stc)
  case parseSchema content of
    Left err -> assertFailure $ "Failed to parse " ++ xsdFile ++ ": " ++ err
    Right schema -> do
      code <- runQ (XSD.Generate.generateHaskellCode (stcModuleName stc) schema)
      code @?= existing

-- | Test that Generate1 produces the same code as the bootstrap generator.
gen1AgreementTest :: SchemaTestCase -> TestTree
gen1AgreementTest stc = testCase "generate1: agrees with bootstrap" $ do
  let xsdFile = stcFolder stc </> "schema.xsd"
      modName = stcModuleName stc
  mBootstrap <- generateBootstrap modName xsdFile
  mGen1      <- generateGen1 modName xsdFile
  case (mBootstrap, mGen1) of
    (Just bCode, Just g1Code) -> g1Code @?= bCode
    (Nothing, _) -> assertFailure "Bootstrap generator failed"
    (_, Nothing) -> assertFailure "Generate1 failed to parse schema"

-- | Test that Generate2 produces the same code as the bootstrap generator.
gen2AgreementTest :: SchemaTestCase -> TestTree
gen2AgreementTest stc = testCase "generate2: agrees with bootstrap" $ do
  let xsdFile = stcFolder stc </> "schema.xsd"
      modName = stcModuleName stc
  mBootstrap <- generateBootstrap modName xsdFile
  mGen2      <- generateGen2 modName xsdFile
  case (mBootstrap, mGen2) of
    (Just bCode, Just g2Code) -> g2Code @?= bCode
    (Nothing, _) -> assertFailure "Bootstrap generator failed"
    (_, Nothing) -> assertFailure "Generate2 failed to parse schema"
