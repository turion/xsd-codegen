{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Shared data types, helpers, and code generators used by all test suites.
--
-- The central export is 'allSchemaTestCases', which is produced by a
-- Template Haskell splice that discovers every @XSDParseable Root@ instance
-- from every @Generated.\<Generator\>.\<Schema\>@ module in scope.
-- This means the list is always the complete matrix of (generator × schema)
-- pairs — no manual enumeration required.
--
-- To add a new schema: run @cabal run xsd-golden-to-hs@ followed by
-- @cabal run xsd-update-cabal@ and recompile.
module SpecCommon
  ( -- * Full test-case matrix (TH-generated)
    SchemaTestCase (..)
  , allSchemaTestCases
    -- * Derived paths
  , schemaFolder
    -- * Generator specs for codegen regression tests
  , GeneratorSpec (..)
  , allGeneratorSpecs
    -- * Code generators (used by codegen + agreement tests)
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
import XSD.Testing (schemaTestCasesQ)
import Language.Haskell.TH.Syntax (runQ)

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Data.XML.Types
import qualified Text.XML as XML

-- Generated modules — imported so GHC compiles them and their
-- XSDParseable instances are in scope for the TH splice.
-- Bootstrap
import qualified Generated.Bootstrap.Address ()
import qualified Generated.Bootstrap.Book ()
import qualified Generated.Bootstrap.Childtype ()
import qualified Generated.Bootstrap.Choicelist ()
import qualified Generated.Bootstrap.Config ()
import qualified Generated.Bootstrap.Coordinates ()
import qualified Generated.Bootstrap.Employee ()
import qualified Generated.Bootstrap.Energy ()
import qualified Generated.Bootstrap.Ext_restrict ()
import qualified Generated.Bootstrap.Extension_attrs ()
import qualified Generated.Bootstrap.Invoice ()
import qualified Generated.Bootstrap.Library ()
import qualified Generated.Bootstrap.Measurement ()
import qualified Generated.Bootstrap.Messages ()
import qualified Generated.Bootstrap.Product ()
import qualified Generated.Bootstrap.Restriction ()
import qualified Generated.Bootstrap.Restriction_attrs ()
import qualified Generated.Bootstrap.Sensor ()
import qualified Generated.Bootstrap.Shapes ()
import qualified Generated.Bootstrap.Simple ()
import qualified Generated.Bootstrap.Student ()
import qualified Generated.Bootstrap.Top_level_type ()
import qualified Generated.Bootstrap.Typeref ()
import qualified Generated.Bootstrap.Vehicles ()
import qualified Generated.Bootstrap.Weather ()
-- Generate1
import qualified Generated.Generate1.Address ()
import qualified Generated.Generate1.Book ()
import qualified Generated.Generate1.Childtype ()
import qualified Generated.Generate1.Choicelist ()
import qualified Generated.Generate1.Config ()
import qualified Generated.Generate1.Coordinates ()
import qualified Generated.Generate1.Employee ()
import qualified Generated.Generate1.Energy ()
import qualified Generated.Generate1.Ext_restrict ()
import qualified Generated.Generate1.Extension_attrs ()
import qualified Generated.Generate1.Invoice ()
import qualified Generated.Generate1.Library ()
import qualified Generated.Generate1.Measurement ()
import qualified Generated.Generate1.Messages ()
import qualified Generated.Generate1.Product ()
import qualified Generated.Generate1.Restriction ()
import qualified Generated.Generate1.Restriction_attrs ()
import qualified Generated.Generate1.Sensor ()
import qualified Generated.Generate1.Shapes ()
import qualified Generated.Generate1.Simple ()
import qualified Generated.Generate1.Student ()
import qualified Generated.Generate1.Top_level_type ()
import qualified Generated.Generate1.Typeref ()
import qualified Generated.Generate1.Vehicles ()
import qualified Generated.Generate1.Weather ()
-- Generate2
import qualified Generated.Generate2.Address ()
import qualified Generated.Generate2.Book ()
import qualified Generated.Generate2.Childtype ()
import qualified Generated.Generate2.Choicelist ()
import qualified Generated.Generate2.Config ()
import qualified Generated.Generate2.Coordinates ()
import qualified Generated.Generate2.Employee ()
import qualified Generated.Generate2.Energy ()
import qualified Generated.Generate2.Ext_restrict ()
import qualified Generated.Generate2.Extension_attrs ()
import qualified Generated.Generate2.Invoice ()
import qualified Generated.Generate2.Library ()
import qualified Generated.Generate2.Measurement ()
import qualified Generated.Generate2.Messages ()
import qualified Generated.Generate2.Product ()
import qualified Generated.Generate2.Restriction ()
import qualified Generated.Generate2.Restriction_attrs ()
import qualified Generated.Generate2.Sensor ()
import qualified Generated.Generate2.Shapes ()
import qualified Generated.Generate2.Simple ()
import qualified Generated.Generate2.Student ()
import qualified Generated.Generate2.Top_level_type ()
import qualified Generated.Generate2.Typeref ()
import qualified Generated.Generate2.Vehicles ()
import qualified Generated.Generate2.Weather ()

-- =========================================================
--  Core types
-- =========================================================

-- | A single test case: the generator name, the schema name, and a
-- type-erased root parser (result shown via 'show').
data SchemaTestCase = SchemaTestCase
  { stcGenerator :: String
  , stcSchema    :: String
  , stcParser    :: Data.XML.Types.Element -> Validation String
  }

-- | Description of one generator variant, used for codegen regression tests.
data GeneratorSpec = GeneratorSpec
  { genSpecName     :: String
  , genSpecDir      :: FilePath
  , genSpecModPfx   :: String
  , genSpecSchemas  :: [String]
  , genSpecGenerate :: String -> FilePath -> IO (Maybe T.Text)
  }

-- =========================================================
--  Derived paths
-- =========================================================

-- | The @test\/schemas\/\<name\>/@ folder for a schema name.
schemaFolder :: String -> FilePath
schemaFolder name = "test" </> "schemas" </> name

-- =========================================================
--  Full matrix (TH-generated)
-- =========================================================

-- | Every @(generator, schema, parser)@ triple discovered at compile
-- time from @XSDParseable Root@ instances in scope.
-- This is the complete, unconditional matrix — no manual listing needed.
allSchemaTestCases :: [SchemaTestCase]
allSchemaTestCases =
  [ SchemaTestCase gen schema parser
  | (gen, schema, parser) <- $(schemaTestCasesQ)
  ]

-- =========================================================
--  Generator specs for codegen regression tests
-- =========================================================

allGeneratorSpecs :: [GeneratorSpec]
allGeneratorSpecs =
  [ GeneratorSpec
      { genSpecName     = "Bootstrap"
      , genSpecDir      = "test" </> "Generated" </> "Bootstrap"
      , genSpecModPfx   = "Generated.Bootstrap"
      , genSpecSchemas  = schemasFor "Bootstrap"
      , genSpecGenerate = generateBootstrap
      }
  , GeneratorSpec
      { genSpecName     = "Generate1"
      , genSpecDir      = "test" </> "Generated" </> "Generate1"
      , genSpecModPfx   = "Generated.Generate1"
      , genSpecSchemas  = schemasFor "Generate1"
      , genSpecGenerate = generateGen1
      }
  , GeneratorSpec
      { genSpecName     = "Generate2"
      , genSpecDir      = "test" </> "Generated" </> "Generate2"
      , genSpecModPfx   = "Generated.Generate2"
      , genSpecSchemas  = schemasFor "Generate2"
      , genSpecGenerate = generateGen2
      }
  ]
  where
    schemasFor gen = [ stcSchema stc | stc <- allSchemaTestCases, stcGenerator stc == gen ]

-- =========================================================
--  Code generators
-- =========================================================

-- | Parse an XSD file into a raw 'Data.XML.Types.Element'.
parseXsdToXmlTypes :: FilePath -> IO Data.XML.Types.Element
parseXsdToXmlTypes xsdFile = do
  content <- TIO.readFile xsdFile
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> error $ "XML parse error in " ++ xsdFile ++ ": " ++ show err
    Right doc -> pure $ xmlConduitToDataXml (XML.documentRoot doc)

-- | Generate code via BootstrapSchema + GenerateBootstrap.
generateBootstrap :: String -> FilePath -> IO (Maybe T.Text)
generateBootstrap modName xsdFile = do
  content <- TIO.readFile xsdFile
  case parseSchema content of
    Left _err  -> pure Nothing
    Right sch  -> Just <$> runQ (XSD.Generate.generateHaskellCode modName sch)

-- | Generate code via GeneratedXSDSchema + Generate1.
generateGen1 :: String -> FilePath -> IO (Maybe T.Text)
generateGen1 modName xsdFile = do
  rawEl <- parseXsdToXmlTypes xsdFile
  case G1.parseSchema rawEl of
    Failure _   -> pure Nothing
    Success sch -> Just <$> runQ (XSD.Generate1.generateHaskellCode modName sch)

-- | Generate code via GeneratedXSDSchema2 + Generate2.
generateGen2 :: String -> FilePath -> IO (Maybe T.Text)
generateGen2 modName xsdFile = do
  rawEl <- parseXsdToXmlTypes xsdFile
  case G2.parseSchema rawEl of
    Failure _   -> pure Nothing
    Success sch -> Just <$> runQ (XSD.Generate2.generateHaskellCode modName sch)
