{-# LANGUAGE OverloadedStrings #-}

-- | Test suite: checks that Generate1 and Generate2 agree with the bootstrap
-- generator for all schemas.
--
-- Run with:
--
-- @
-- cabal test xsd-codegen-agreement-test
-- @
module Main where

import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit

import SpecCommon

main :: IO ()
main = defaultMain =<< allTests

allTests :: IO TestTree
allTests = do
  singleTests <- mapM mkAgreementTests allSchemas
  multiTests  <- mapM mkMultiAgreementTests allMultiSchemas
  pure $ testGroup "xsd-codegen: generator agreement"
    [ testGroup "Single entry point schemas" singleTests
    , testGroup "Multi entry point schemas"  multiTests
    ]

-- | Agreement tests for a single-entry-point schema.
mkAgreementTests :: SchemaTestCase -> IO TestTree
mkAgreementTests stc =
  pure $ testGroup (stcName stc)
    [ gen1AgreementTest stc
    , gen2AgreementTest stc
    ]

-- | Agreement tests for a multi-entry-point schema (uses root parser as representative).
mkMultiAgreementTests :: MultiSchemaTestCase -> IO TestTree
mkMultiAgreementTests mstc =
  pure $ testGroup (mstcName mstc)
    [ gen1AgreementTest stc
    , gen2AgreementTest stc
    ]
  where stc = SchemaTestCase (mstcName mstc) (mstcRootParser mstc)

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
