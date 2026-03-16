{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Char (toUpper)
import Data.Functor ((<&>))
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import XSD.Parse (parseSchema)
import XSD.Generate (generateHaskellCode)
import XSD.Helpers (Validation(..))
import XSD.Testing
  ( parseXmlFile, discoverXmlFiles
  , checkExpectedValue, checkExpectedErrors
  )
import Language.Haskell.TH.Syntax (runQ)

import qualified Data.Text.IO as TIO
import qualified Data.XML.Types

import qualified Generated.Address
import qualified Generated.Book
import qualified Generated.Config
import qualified Generated.Coordinates
import qualified Generated.Employee
import qualified Generated.Invoice
import qualified Generated.Library
import qualified Generated.Measurement
import qualified Generated.Messages
import qualified Generated.Product
import qualified Generated.Sensor
import qualified Generated.Shapes
import qualified Generated.Simple
import qualified Generated.Student
import qualified Generated.Vehicles
import qualified Generated.Weather

import PropertyTest (propertyTests)

-- | A test case for a single-entry-point schema.
-- The name determines all paths:
--   folder:      test/schemas/<name>/
--   module:      Generated.<Name>
--   gen file:    test/Generated/<Name>.hs
data SchemaTestCase = SchemaTestCase
  { stcName   :: String                                -- ^ Schema name (e.g. "book")
  , stcParser :: Data.XML.Types.Element -> Validation String
    -- ^ Type-erased parser: returns @Success (show value)@ or @Failure errors@
  }

-- | Derive the test/schemas/<name>/ folder from the name.
stcFolder :: SchemaTestCase -> FilePath
stcFolder stc = "test" </> "schemas" </> stcName stc

-- | Capitalize the first letter of a string.
capitalize :: String -> String
capitalize [] = []
capitalize (c:cs) = toUpper c : cs

-- | Derive the Haskell module name from the schema name.
stcModuleName :: SchemaTestCase -> String
stcModuleName stc = "Generated." ++ capitalize (stcName stc)

-- | Derive the pre-generated Haskell file path from the schema name.
stcGenFile :: SchemaTestCase -> FilePath
stcGenFile stc = "test" </> "Generated" </> capitalize (stcName stc) ++ ".hs"

-- | Helper: apply a parser and show the result on success.
showParser :: (Show a) => (Data.XML.Types.Element -> Validation a) -> Data.XML.Types.Element -> Validation String
showParser p el = show <$> p el

-- | All single-entry-point schema test cases.
allSchemas :: [SchemaTestCase]
allSchemas =
  [ SchemaTestCase "address"     (showParser Generated.Address.parseAddress)
  , SchemaTestCase "book"        (showParser Generated.Book.parseBook)
  , SchemaTestCase "config"      (showParser Generated.Config.parseConfig)
  , SchemaTestCase "coordinates" (showParser Generated.Coordinates.parseCoordinates)
  , SchemaTestCase "employee"    (showParser Generated.Employee.parseEmployee)
  , SchemaTestCase "invoice"     (showParser Generated.Invoice.parseInvoice)
  , SchemaTestCase "measurement" (showParser Generated.Measurement.parseMeasurement)
  , SchemaTestCase "product"     (showParser Generated.Product.parseProduct)
  , SchemaTestCase "sensor"      (showParser Generated.Sensor.parseSensor)
  , SchemaTestCase "simple"      (showParser Generated.Simple.parsePerson)
  , SchemaTestCase "student"     (showParser Generated.Student.parseStudent)
  , SchemaTestCase "weather"     (showParser Generated.Weather.parseWeather)
  ]

-- | A test case for a multi-entry-point schema.
-- Each root element has a name and its own parser.
data MultiSchemaTestCase = MultiSchemaTestCase
  { mstcName    :: String
  , mstcParsers :: [(String, Data.XML.Types.Element -> Validation String)]
    -- ^ (root element name, type-erased parser returning show on success)
  , mstcRootParser :: Data.XML.Types.Element -> Validation String
    -- ^ Monomorphic sum-type parser
  }

-- | All multi-entry-point schema test cases.
allMultiSchemas :: [MultiSchemaTestCase]
allMultiSchemas =
  [ MultiSchemaTestCase "shapes"
      [ ("circle",    showParser Generated.Shapes.parseCircle)
      , ("rectangle", showParser Generated.Shapes.parseRectangle)
      , ("triangle",  showParser Generated.Shapes.parseTriangle)
      ]
      (showParser Generated.Shapes.parseRoot)
  , MultiSchemaTestCase "messages"
      [ ("email", showParser Generated.Messages.parseEmail)
      , ("sms",   showParser Generated.Messages.parseSms)
      ]
      (showParser Generated.Messages.parseRoot)
  , MultiSchemaTestCase "vehicles"
      [ ("car",     showParser Generated.Vehicles.parseCar)
      , ("bicycle", showParser Generated.Vehicles.parseBicycle)
      , ("truck",   showParser Generated.Vehicles.parseTruck)
      ]
      (showParser Generated.Vehicles.parseRoot)
  , MultiSchemaTestCase "library"
      [ ("book", showParser Generated.Library.parseBook)
      , ("dvd",  showParser Generated.Library.parseDvd)
      ]
      (showParser Generated.Library.parseRoot)
  ]

-- | Run xmllint to validate an XML file against an XSD schema file.
-- Returns True if xmllint says it's valid.
runXmllint :: FilePath -> FilePath -> IO Bool
runXmllint xsdFile xmlFile = do
  (exitCode, _stdout, _stderr) <-
    readProcessWithExitCode "xmllint" ["--schema", xsdFile, xmlFile, "--noout"] ""
  pure $ exitCode == ExitSuccess

main :: IO ()
main = defaultMain =<< allTests

allTests :: IO TestTree
allTests = do
  multiEntryTests  <- mapM mkMultiSchemaTests allMultiSchemas
  singleEntryTests <- mapM mkSchemaTests allSchemas
  pure $ testGroup "xsd-parser"
    [ testGroup "Multi entry point schemas"
        (xmlSchemaTests : multiEntryTests)
    , testGroup "Single entry point schemas" singleEntryTests
    , propertyTests
    ]

-- | Tests for XMLSchema.xsd (47 global elements).  Only regression (no per-element validation).
xmlSchemaTests :: TestTree
xmlSchemaTests = testGroup "XMLSchema.xsd"
  [ testCase "parses successfully" $ do
      content <- TIO.readFile "XMLSchema.xsd"
      case parseSchema content of
        Left err -> assertFailure $ "Failed to parse: " ++ err
        Right _schema -> pure ()
  , testCase "code generation is stable" $ do
      content <- TIO.readFile "XMLSchema.xsd"
      generated <- TIO.readFile "src/XSD/GeneratedSchema.hs"
      case parseSchema content of
        Left err -> assertFailure $ "Failed to parse: " ++ err
        Right schema -> do
          code <- runQ (generateHaskellCode "XSD.GeneratedSchema" schema)
          code @?= generated
  ]

-- | Build the test tree for a multi-entry-point schema.
-- Includes a regression test, plus per-root-element validation tests,
-- plus tests for the sum type parser.
mkMultiSchemaTests :: MultiSchemaTestCase -> IO TestTree
mkMultiSchemaTests mstc = do
  let folder  = "test" </> "schemas" </> mstcName mstc
      xsdFile = folder </> "schema.xsd"
      modName = "Generated." ++ capitalize (mstcName mstc)
      genFile = "test" </> "Generated" </> capitalize (mstcName mstc) ++ ".hs"
  rootTests <- mapM (mkRootElementTests folder xsdFile) (mstcParsers mstc)
  sumTests  <- mkSumTypeTests folder xsdFile (mstcRootParser mstc)
  pure $ testGroup (mstcName mstc) $
    testCase "code generation is stable" ( do
        content <- TIO.readFile xsdFile
        existing <- TIO.readFile genFile
        case parseSchema content of
          Left err -> assertFailure $ "Failed to parse " ++ xsdFile ++ ": " ++ err
          Right schema -> do
            code <- runQ (generateHaskellCode modName schema)
            code @?= existing
    ) : rootTests ++ [sumTests]

-- | Build tests for the monomorphic sum-type parser on a multi-root schema.
-- Valid files should be parsed, invalid files should be rejected.
mkSumTypeTests :: FilePath -> FilePath -> (Data.XML.Types.Element -> Validation String) -> IO TestTree
mkSumTypeTests folder _xsdFile rootParser = do
  validFiles   <- discoverXmlFiles folder "valid_"
  invalidFiles <- discoverXmlFiles folder "invalid_"
  pure $ testGroup "Root sum type"
    [ testGroup "valid XML" $
        validFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          el <- parseXmlFile xmlPath
          case rootParser el of
            Success _ -> pure ()
            Failure errs -> assertFailure $
              "Sum-type parser rejected valid XML: " ++ xmlPath
              ++ "\n  Errors: " ++ unlines errs
    , testGroup "invalid XML" $
        invalidFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          el <- parseXmlFile xmlPath
          case rootParser el of
            Success _ -> assertFailure $
              "Sum-type parser accepted invalid XML: " ++ xmlPath
            Failure errs -> assertExpectedErrors xmlPath errs
    ]

-- | Build tests for one root element within a multi-entry-point schema.
-- Valid files match @valid_<root>*@, invalid files match @invalid_<root>_*@.
mkRootElementTests :: FilePath -> FilePath -> (String, Data.XML.Types.Element -> Validation String) -> IO TestTree
mkRootElementTests folder xsdFile (rootName, parser) = do
  validFiles   <- discoverXmlFiles folder ("valid_" ++ rootName)
  invalidFiles <- discoverXmlFiles folder ("invalid_" ++ rootName ++ "_")
  pure $ testGroup rootName
    [ testGroup "valid XML" $
        validFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          el <- parseXmlFile xmlPath
          case parser el of
            Success showVal -> assertExpectedValue xmlPath showVal
            Failure errs -> assertFailure $
              "Generated parser rejected valid XML: " ++ xmlPath
              ++ "\n  Errors: " ++ unlines errs
          xmllintOk <- runXmllint xsdFile xmlPath
          xmllintOk @? ("xmllint rejected valid XML: " ++ xmlPath)
    , testGroup "invalid XML" $
        invalidFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          el <- parseXmlFile xmlPath
          case parser el of
            Success _ -> assertFailure $
              "Generated parser accepted invalid XML: " ++ xmlPath
            Failure errs -> assertExpectedErrors xmlPath errs
          xmllintOk <- runXmllint xsdFile xmlPath
          not xmllintOk @? ("xmllint accepted invalid XML: " ++ xmlPath)
    ]

-- | Build the test tree for a single schema: a regression test + validation tests.
mkSchemaTests :: SchemaTestCase -> IO TestTree
mkSchemaTests stc = do
  let xsdFile = stcFolder stc </> "schema.xsd"
  validFiles   <- discoverXmlFiles (stcFolder stc) "valid_"
  invalidFiles <- discoverXmlFiles (stcFolder stc) "invalid_"
  pure $ testGroup (stcName stc)
    [ regressionTest stc
    , testGroup "valid XML" $
        validFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          -- Our generated parser should accept and produce expected value
          el <- parseXmlFile xmlPath
          case stcParser stc el of
            Success showVal -> assertExpectedValue xmlPath showVal
            Failure errs -> assertFailure $
              "Generated parser rejected valid XML: " ++ xmlPath
              ++ "\n  Errors: " ++ unlines errs
          -- xmllint should also accept
          xmllintOk <- runXmllint xsdFile xmlPath
          xmllintOk @? ("xmllint rejected valid XML: " ++ xmlPath)
    , testGroup "invalid XML" $
        invalidFiles <&> \xmlPath -> testCase (takeBaseName xmlPath) $ do
          -- Our generated parser should reject with expected errors
          el <- parseXmlFile xmlPath
          case stcParser stc el of
            Success _ -> assertFailure $
              "Generated parser accepted invalid XML: " ++ xmlPath
            Failure errs -> assertExpectedErrors xmlPath errs
          -- xmllint should also reject
          xmllintOk <- runXmllint xsdFile xmlPath
          not xmllintOk @? ("xmllint accepted invalid XML: " ++ xmlPath)
    ]

-- | Regression test: regenerate code from XSD and compare to pre-generated file.
regressionTest :: SchemaTestCase -> TestTree
regressionTest stc = testCase "code generation is stable" $ do
  let xsdFile = stcFolder stc </> "schema.xsd"
  content <- TIO.readFile xsdFile
  existing <- TIO.readFile (stcGenFile stc)
  case parseSchema content of
    Left err -> assertFailure $ "Failed to parse " ++ xsdFile ++ ": " ++ err
    Right schema -> do
      code <- runQ (generateHaskellCode (stcModuleName stc) schema)
      code @?= existing

-- | Check a parsed value against an @.expected@ golden file,
-- failing the test on mismatch.
assertExpectedValue :: FilePath -> String -> IO ()
assertExpectedValue xmlPath showVal = do
  result <- checkExpectedValue xmlPath showVal
  case result of
    Nothing  -> pure ()
    Just msg -> assertFailure msg

-- | Check error messages against an @.error.txt@ golden file,
-- failing the test on mismatch.
assertExpectedErrors :: FilePath -> [String] -> IO ()
assertExpectedErrors xmlPath errs = do
  result <- checkExpectedErrors xmlPath errs
  case result of
    Nothing  -> pure ()
    Just msg -> assertFailure msg