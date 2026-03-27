{-# LANGUAGE OverloadedStrings #-}

module Main where

import Data.Char (toUpper)
import Data.Functor ((<&>))
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeBaseName)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import XSD.BootstrapSchema (parseSchema)
import qualified XSD.GenerateBootstrap as XSD.Generate
import qualified XSD.Generate1
import qualified XSD.Generate2
import qualified XSD.GeneratedXSDSchema as G1
import qualified XSD.GeneratedXSDSchema2 as G2
import XSD.Helpers (Validation(..))
import XSD.Testing
  ( parseXmlFile, discoverXmlFiles
  , checkExpectedValue, checkExpectedErrors
  )
import Language.Haskell.TH.Syntax (runQ)

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.XML.Types
import qualified Data.XML.Types as XT
import qualified Text.XML as XML
import qualified Data.Map.Strict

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
import qualified Generated.Energy
import qualified Generated.Choicelist
import qualified Generated.Ext_restrict
import qualified Generated.Extension_attrs
import qualified Generated.Restriction_attrs
import qualified Generated.Top_level_type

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
  , SchemaTestCase "energy"      (showParser Generated.Energy.parseGEG_Energieausweis)
  , SchemaTestCase "choicelist"   (showParser Generated.Choicelist.parseContainer)
  , SchemaTestCase "ext_restrict"     (showParser Generated.Ext_restrict.parseWidget)
  , SchemaTestCase "extension_attrs"   (showParser Generated.Extension_attrs.parseItem)
  , SchemaTestCase "restriction_attrs" (showParser Generated.Restriction_attrs.parseItem)
  , SchemaTestCase "top_level_type"    (showParser Generated.Top_level_type.parseItem)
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

-- =========================================================
--  xml-conduit -> Data.XML.Types conversion (for Generate1/2 parsers)
-- =========================================================

xmlConduitToDataXml :: XML.Element -> XT.Element
xmlConduitToDataXml el = XT.Element
  { XT.elementName = xmlConduitName (XML.elementName el)
  , XT.elementAttributes = [ (xmlConduitName n, [XT.ContentText v])
                            | (n, v) <- Data.Map.Strict.toList (XML.elementAttributes el)
                            ]
  , XT.elementNodes = map convertNode (XML.elementNodes el)
  }
  where
    xmlConduitName (XML.Name ln ns pref) = XT.Name ln ns pref
    convertNode (XML.NodeElement e) = XT.NodeElement (xmlConduitToDataXml e)
    convertNode (XML.NodeContent t) = XT.NodeContent (XT.ContentText t)
    convertNode (XML.NodeComment _) = XT.NodeContent (XT.ContentText "")
    convertNode (XML.NodeInstruction pInstr) = XT.NodeInstruction pInstr

-- | Parse an XSD file into a raw Data.XML.Types.Element for GeneratedXSDSchema parsers.
parseXsdToXmlTypes :: FilePath -> IO XT.Element
parseXsdToXmlTypes xsdFile = do
  content <- TIO.readFile xsdFile
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> error $ "XML parse error in " ++ xsdFile ++ ": " ++ show err
    Right doc -> pure $ xmlConduitToDataXml (XML.documentRoot doc)

-- =========================================================
--  Three code generators
-- =========================================================

-- | Generate code using the bootstrap path: Parse.hs + Generate.hs
generateBootstrap :: String -> FilePath -> IO (Maybe T.Text)
generateBootstrap modName xsdFile = do
  content <- TIO.readFile xsdFile
  case parseSchema content of
    Left _err -> pure Nothing
    Right schema -> Just <$> runQ (XSD.Generate.generateHaskellCode modName schema)

-- | Generate code using Generate1: GeneratedXSDSchema + Generate1
generateGen1 :: String -> FilePath -> IO (Maybe T.Text)
generateGen1 modName xsdFile = do
  rawEl <- parseXsdToXmlTypes xsdFile
  case G1.parseSchema rawEl of
    Failure _errs -> pure Nothing
    Success gSchema -> Just <$> runQ (XSD.Generate1.generateHaskellCode modName gSchema)

-- | Generate code using Generate2: GeneratedXSDSchema2 + Generate2
generateGen2 :: String -> FilePath -> IO (Maybe T.Text)
generateGen2 modName xsdFile = do
  rawEl <- parseXsdToXmlTypes xsdFile
  case G2.parseSchema rawEl of
    Failure _errs -> pure Nothing
    Success gSchema -> Just <$> runQ (XSD.Generate2.generateHaskellCode modName gSchema)

-- =========================================================
--  Test tree builders
-- =========================================================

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

-- | Tests for XMLSchema.xsd (47 global elements).  Only a parse-success check.
xmlSchemaTests :: TestTree
xmlSchemaTests = testGroup "XMLSchema.xsd"
  [ testCase "parses successfully" $ do
      content <- TIO.readFile "XMLSchema.xsd"
      case parseSchema content of
        Left err -> assertFailure $ "Failed to parse: " ++ err
        Right _schema -> pure ()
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
    [ testCase "bootstrap: code generation is stable" ( do
        content <- TIO.readFile xsdFile
        existing <- TIO.readFile genFile
        case parseSchema content of
          Left err -> assertFailure $ "Failed to parse " ++ xsdFile ++ ": " ++ err
          Right schema -> do
            code <- runQ (XSD.Generate.generateHaskellCode modName schema)
            code @?= existing
      )
    , testCase "generate1: agrees with bootstrap" ( do
        mBootstrap <- generateBootstrap modName xsdFile
        mGen1 <- generateGen1 modName xsdFile
        case (mBootstrap, mGen1) of
          (Just bCode, Just g1Code) -> g1Code @?= bCode
          (Nothing, _) -> assertFailure "Bootstrap generator failed"
          (_, Nothing) -> assertFailure "Generate1 failed to parse schema"
      )
    , testCase "generate2: agrees with bootstrap" ( do
        mBootstrap <- generateBootstrap modName xsdFile
        mGen2 <- generateGen2 modName xsdFile
        case (mBootstrap, mGen2) of
          (Just bCode, Just g2Code) -> g2Code @?= bCode
          (Nothing, _) -> assertFailure "Bootstrap generator failed"
          (_, Nothing) -> assertFailure "Generate2 failed to parse schema"
      )
    ] ++ rootTests ++ [sumTests]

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
    , gen1AgreementTest stc
    , gen2AgreementTest stc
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
-- Tests the bootstrap generator (Parse + Generate).
regressionTest :: SchemaTestCase -> TestTree
regressionTest stc = testCase "bootstrap: code generation is stable" $ do
  let xsdFile = stcFolder stc </> "schema.xsd"
  content <- TIO.readFile xsdFile
  existing <- TIO.readFile (stcGenFile stc)
  case parseSchema content of
    Left err -> assertFailure $ "Failed to parse " ++ xsdFile ++ ": " ++ err
    Right schema -> do
      code <- runQ (XSD.Generate.generateHaskellCode (stcModuleName stc) schema)
      code @?= existing

-- | Test Generate1: code produced by GeneratedXSDSchema path agrees with bootstrap.
gen1AgreementTest :: SchemaTestCase -> TestTree
gen1AgreementTest stc = testCase "generate1: agrees with bootstrap" $ do
  let xsdFile = stcFolder stc </> "schema.xsd"
      modName = stcModuleName stc
  mBootstrap <- generateBootstrap modName xsdFile
  mGen1 <- generateGen1 modName xsdFile
  case (mBootstrap, mGen1) of
    (Just bCode, Just g1Code) -> g1Code @?= bCode
    (Nothing, _) -> assertFailure "Bootstrap generator failed"
    (_, Nothing) -> assertFailure "Generate1 failed to parse schema"

-- | Test Generate2: code produced by GeneratedXSDSchema2 path agrees with bootstrap.
gen2AgreementTest :: SchemaTestCase -> TestTree
gen2AgreementTest stc = testCase "generate2: agrees with bootstrap" $ do
  let xsdFile = stcFolder stc </> "schema.xsd"
      modName = stcModuleName stc
  mBootstrap <- generateBootstrap modName xsdFile
  mGen2 <- generateGen2 modName xsdFile
  case (mBootstrap, mGen2) of
    (Just bCode, Just g2Code) -> g2Code @?= bCode
    (Nothing, _) -> assertFailure "Bootstrap generator failed"
    (_, Nothing) -> assertFailure "Generate2 failed to parse schema"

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
