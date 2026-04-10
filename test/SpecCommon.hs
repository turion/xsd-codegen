{-# LANGUAGE OverloadedStrings #-}

-- | Shared data types, helpers, and code generators used by both test suites.
module SpecCommon
  ( -- * Schema test case types
    SchemaTestCase (..)
  , MultiSchemaTestCase (..)
    -- * Derived paths
  , stcFolder
  , stcModuleName
  , stcGenFile
    -- * Parser helper
  , showParser
    -- * All test cases
  , allSchemas
  , allMultiSchemas
    -- * Code generators
  , parseXsdToXmlTypes
  , generateBootstrap
  , generateGen1
  , generateGen2
  ) where

import System.FilePath ((</>))

import XSD.BootstrapSchema (parseSchema)
import qualified XSD.GenerateBootstrap as XSD.Generate
import qualified XSD.Generate1
import qualified XSD.Generate2
import qualified XSD.GeneratedXSDSchema as G1
import qualified XSD.GeneratedXSDSchema2 as G2
import XSD.Helpers (Validation (..))
import XSD.Generate.Helpers (capitalize, xmlConduitToDataXml)
import Language.Haskell.TH.Syntax (runQ)

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.XML.Types
import qualified Text.XML as XML

import qualified Generated.Address
import qualified Generated.Book
import qualified Generated.Choicelist
import qualified Generated.Config
import qualified Generated.Coordinates
import qualified Generated.Employee
import qualified Generated.Energy
import qualified Generated.Ext_restrict
import qualified Generated.Extension_attrs
import qualified Generated.Invoice
import qualified Generated.Library
import qualified Generated.Measurement
import qualified Generated.Messages
import qualified Generated.Product
import qualified Generated.Restriction_attrs
import qualified Generated.Sensor
import qualified Generated.Shapes
import qualified Generated.Simple
import qualified Generated.Student
import qualified Generated.Top_level_type
import qualified Generated.Vehicles
import qualified Generated.Weather

-- | A test case for a single-entry-point schema.
data SchemaTestCase = SchemaTestCase
  { stcName   :: String
  , stcParser :: Data.XML.Types.Element -> Validation String
  }

-- | Derive the test/schemas/<name>/ folder from the name.
stcFolder :: SchemaTestCase -> FilePath
stcFolder stc = "test" </> "schemas" </> stcName stc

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
  [ SchemaTestCase "address"           (showParser Generated.Address.parseAddress)
  , SchemaTestCase "book"              (showParser Generated.Book.parseBook)
  , SchemaTestCase "config"            (showParser Generated.Config.parseConfig)
  , SchemaTestCase "coordinates"       (showParser Generated.Coordinates.parseCoordinates)
  , SchemaTestCase "employee"          (showParser Generated.Employee.parseEmployee)
  , SchemaTestCase "invoice"           (showParser Generated.Invoice.parseInvoice)
  , SchemaTestCase "measurement"       (showParser Generated.Measurement.parseMeasurement)
  , SchemaTestCase "product"           (showParser Generated.Product.parseProduct)
  , SchemaTestCase "sensor"            (showParser Generated.Sensor.parseSensor)
  , SchemaTestCase "simple"            (showParser Generated.Simple.parsePerson)
  , SchemaTestCase "student"           (showParser Generated.Student.parseStudent)
  , SchemaTestCase "weather"           (showParser Generated.Weather.parseWeather)
  , SchemaTestCase "energy"            (showParser Generated.Energy.parseGEG_Energieausweis)
  , SchemaTestCase "choicelist"        (showParser Generated.Choicelist.parseContainer)
  , SchemaTestCase "ext_restrict"      (showParser Generated.Ext_restrict.parseWidget)
  , SchemaTestCase "extension_attrs"   (showParser Generated.Extension_attrs.parseItem)
  , SchemaTestCase "restriction_attrs" (showParser Generated.Restriction_attrs.parseItem)
  , SchemaTestCase "top_level_type"    (showParser Generated.Top_level_type.parseItem)
  ]

-- | A test case for a multi-entry-point schema.
data MultiSchemaTestCase = MultiSchemaTestCase
  { mstcName       :: String
  , mstcParsers    :: [(String, Data.XML.Types.Element -> Validation String)]
  , mstcRootParser :: Data.XML.Types.Element -> Validation String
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
--  Code generators
-- =========================================================

-- | Parse an XSD file into a raw Data.XML.Types.Element for GeneratedXSDSchema parsers.
parseXsdToXmlTypes :: FilePath -> IO Data.XML.Types.Element
parseXsdToXmlTypes xsdFile = do
  content <- TIO.readFile xsdFile
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> error $ "XML parse error in " ++ xsdFile ++ ": " ++ show err
    Right doc -> pure $ xmlConduitToDataXml (XML.documentRoot doc)

-- | Generate code using the bootstrap path: BootstrapSchema + GenerateBootstrap.
generateBootstrap :: String -> FilePath -> IO (Maybe T.Text)
generateBootstrap modName xsdFile = do
  content <- TIO.readFile xsdFile
  case parseSchema content of
    Left _err -> pure Nothing
    Right schema -> Just <$> runQ (XSD.Generate.generateHaskellCode modName schema)

-- | Generate code using Generate1: GeneratedXSDSchema + Generate1.
generateGen1 :: String -> FilePath -> IO (Maybe T.Text)
generateGen1 modName xsdFile = do
  rawEl <- parseXsdToXmlTypes xsdFile
  case G1.parseSchema rawEl of
    Failure _errs -> pure Nothing
    Success gSchema -> Just <$> runQ (XSD.Generate1.generateHaskellCode modName gSchema)

-- | Generate code using Generate2: GeneratedXSDSchema2 + Generate2.
generateGen2 :: String -> FilePath -> IO (Maybe T.Text)
generateGen2 modName xsdFile = do
  rawEl <- parseXsdToXmlTypes xsdFile
  case G2.parseSchema rawEl of
    Failure _errs -> pure Nothing
    Success gSchema -> Just <$> runQ (XSD.Generate2.generateHaskellCode modName gSchema)
