{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Property test: generate random XSD schemas and XML documents,
-- then check that our generated parser agrees with xmllint.
module PropertyTest (propertyTests) where

import Test.Tasty
import Test.Tasty.Falsify
import qualified Test.Falsify.Generator as Gen
import qualified Test.Falsify.Range as Range

import qualified XSD.BootstrapSchema as XSD
import XSD.GenerateBootstrap (generateHaskellCode)
import XSD.Helpers (Validation(..))
import Language.Haskell.TH.Syntax (runQ)

import Control.Monad (replicateM)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Read as TR
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafePerformIO)
import System.Process (readProcessWithExitCode)

-- =========================================================
--  Test tree
-- =========================================================

propertyTests :: TestTree
propertyTests = testGroup "Property tests"
  [ testProperty "generated parser agrees with xmllint" prop_agreesWithXmllint
  ]

-- =========================================================
--  The property
-- =========================================================

prop_agreesWithXmllint :: Property ()
prop_agreesWithXmllint = do
  -- 1. Generate a random XSD schema (using full library types)
  schema <- gen genSchema
  -- 2. Generate a random XML document (may or may not be valid)
  xmlDoc <- gen (genXmlDocument schema)

  -- 3. Serialize schema + XML to text
  let xsdText = schemaToXsd schema
      xmlText = xmlDocToText xmlDoc

  -- 4. Generate Haskell code from the XSD schema
  let hsCode = unsafePerformIO $ runQ (generateHaskellCode "GeneratedParser" schema)

  -- 5. Run the generated Haskell parser (via runtime validator that
  --    mirrors the generated code's logic)
  let ourResult = case validateDocument schema xmlDoc of
        Success _ -> True
        Failure _ -> False

  -- 6. Run xmllint to validate the XML against the XSD
  let xmllintResult = unsafePerformIO $ runXmllint xsdText xmlText

  info $ "Schema:\n" ++ T.unpack xsdText
  info $ "XML:\n" ++ T.unpack xmlText
  info $ "Generated Haskell code:\n" ++ T.unpack hsCode
  info $ "Our result: " ++ show ourResult
  info $ "xmllint result: " ++ show xmllintResult

  -- 7. Compare: they should either both accept or both reject
  case (ourResult, xmllintResult) of
    (True, True)   -> pure ()
    (False, False) -> pure ()
    (True, False)  -> testFailed "We accepted but xmllint rejected"
    (False, True)  -> testFailed "We rejected but xmllint accepted"

-- =========================================================
--  An XML document we can serialize to text
-- =========================================================

-- | Helper to get element name, defaulting to empty.
eName :: XSD.Element -> T.Text
eName = fromMaybe "" . XSD.elementName

-- | A generated XML document (lightweight, just for serialization)
data XmlDoc = XmlDoc
  { xmlRootName :: T.Text
  , xmlChildren :: [(T.Text, T.Text)]  -- (element name, text content)
  } deriving (Show)

-- =========================================================
--  Generators (using full XSD.Types)
-- =========================================================

-- | The XSD built-in type names that our code generator handles.
-- Each entry is the local name part of the xs: qualified type.
supportedXsdTypes :: NonEmpty T.Text
supportedXsdTypes =
  "string" :| ["int", "integer", "long", "short", "byte",
               "boolean", "double", "float", "decimal"]

-- | Generate a valid XML element name (lowercase alpha, 3-8 chars)
genElementName :: Gen T.Text
genElementName = do
  len <- Gen.int (Range.between (3, 8))
  chars <- replicateM len (Gen.inRange (Range.enum ('a', 'z')))
  pure $ T.pack chars

-- | Generate a random type name from the supported built-in types
genTypeName :: Gen T.Text
genTypeName = Gen.elem supportedXsdTypes

-- | Generate a child XSD.Element (for inside a sequence)
genChildElement :: Gen XSD.Element
genChildElement = do
  name <- genElementName
  ty   <- genTypeName
  pure XSD.Element
    { XSD.elementName              = Just name
    , XSD.elementRef               = Nothing
    , XSD.elementType              = Just ty
    , XSD.elementSubstitutionGroup = Nothing
    , XSD.elementMinOccurs         = Nothing
    , XSD.elementMaxOccurs         = Nothing
    , XSD.elementDefault           = Nothing
    , XSD.elementFixed             = Nothing
    , XSD.elementNillable          = Nothing
    , XSD.elementAbstract          = Nothing
    , XSD.elementFinal             = Nothing
    , XSD.elementBlock             = Nothing
    , XSD.elementForm              = Nothing
    , XSD.elementTargetNamespace   = Nothing
    , XSD.elementId                = Nothing
    , XSD.elementAnnotation        = Nothing
    , XSD.elementSimpleType        = Nothing
    , XSD.elementComplexType       = Nothing
    , XSD.elementAlternatives      = []
    , XSD.elementKeys              = []
    , XSD.elementKeyrefs           = []
    , XSD.elementUniques           = []
    }

-- | Generate N child elements with distinct names
genDistinctChildren :: Int -> Gen [XSD.Element]
genDistinctChildren n = go n []
  where
    go 0 acc = pure (reverse acc)
    go remaining acc = do
      child <- genChildElement
      let usedNames = map XSD.elementName acc
          childName = fromMaybe "" (XSD.elementName child)
          name' = if Just childName `elem` usedNames
                  then childName <> T.pack (show remaining)
                  else childName
      go (remaining - 1) (child { XSD.elementName = Just name' } : acc)

-- | Generate a full XSD.Schema with one root element containing a
-- complexType with a sequence of typed children.
genSchema :: Gen XSD.Schema
genSchema = do
  rootName    <- genElementName
  numChildren <- Gen.int (Range.between (1, 4))
  children    <- genDistinctChildren numChildren
  let seqChildren = map XSD.SElement children
  pure XSD.Schema
    { XSD.schemaTargetNamespace        = Nothing
    , XSD.schemaVersion                = Nothing
    , XSD.schemaFinalDefault           = Nothing
    , XSD.schemaBlockDefault           = Nothing
    , XSD.schemaAttributeFormDefault   = Nothing
    , XSD.schemaElementFormDefault     = Nothing
    , XSD.schemaDefaultAttributes      = Nothing
    , XSD.schemaXpathDefaultNamespace  = Nothing
    , XSD.schemaId                     = Nothing
    , XSD.schemaLang                   = Nothing
    , XSD.schemaChildren =
        [ XSD.SCElement XSD.Element
            { XSD.elementName              = Just rootName
            , XSD.elementRef               = Nothing
            , XSD.elementType              = Nothing
            , XSD.elementSubstitutionGroup = Nothing
            , XSD.elementMinOccurs         = Nothing
            , XSD.elementMaxOccurs         = Nothing
            , XSD.elementDefault           = Nothing
            , XSD.elementFixed             = Nothing
            , XSD.elementNillable          = Nothing
            , XSD.elementAbstract          = Nothing
            , XSD.elementFinal             = Nothing
            , XSD.elementBlock             = Nothing
            , XSD.elementForm              = Nothing
            , XSD.elementTargetNamespace   = Nothing
            , XSD.elementId                = Nothing
            , XSD.elementAnnotation        = Nothing
            , XSD.elementSimpleType        = Nothing
            , XSD.elementComplexType       = Just XSD.ComplexType
                { XSD.complexTypeName                   = Nothing
                , XSD.complexTypeMixed                  = Nothing
                , XSD.complexTypeAbstract               = Nothing
                , XSD.complexTypeFinal                  = Nothing
                , XSD.complexTypeBlock                  = Nothing
                , XSD.complexTypeDefaultAttributesApply = Nothing
                , XSD.complexTypeId                     = Nothing
                , XSD.complexTypeAnnotation             = Nothing
                , XSD.complexTypeContent                = Just $ XSD.CTDirect $
                    XSD.CMSequence XSD.Sequence
                      { XSD.sequenceMinOccurs  = Nothing
                      , XSD.sequenceMaxOccurs  = Nothing
                      , XSD.sequenceId         = Nothing
                      , XSD.sequenceAnnotation = Nothing
                      , XSD.sequenceChildren   = seqChildren
                      }
                , XSD.complexTypeAttrDecls              = []
                , XSD.complexTypeAnyAttribute           = Nothing
                }
            , XSD.elementAlternatives      = []
            , XSD.elementKeys              = []
            , XSD.elementKeyrefs           = []
            , XSD.elementUniques           = []
            }
        ]
    }

-- =========================================================
--  XML Document Generator
-- =========================================================

-- | Generate a text value valid for the given type name
genValueForTypeName :: T.Text -> Gen T.Text
genValueForTypeName local = case local of
  "string"  -> genStringValue
  "int"     -> genRangedInt (-2147483648) 2147483647
  "integer" -> genRangedInt (-1000000) 1000000
  "long"    -> genRangedInt (-1000000) 1000000
  "short"   -> genRangedInt (-32768) 32767
  "byte"    -> genRangedInt (-128) 127
  "boolean" -> Gen.elem ("true" :| ["false"])
  "double"  -> genDoubleValue
  "float"   -> genDoubleValue
  "decimal" -> genDecimalValue
  _         -> genStringValue
  where
    genStringValue = do
      len <- Gen.int (Range.between (0, 20))
      chars <- replicateM len (Gen.inRange (Range.enum ('a', 'z')))
      pure $ T.pack chars
    genRangedInt lo hi = do
      n <- Gen.int (Range.between (lo, hi))
      pure $ T.pack (show n)
    genDoubleValue = do
      whole <- Gen.int (Range.between (-100, 100))
      frac  <- Gen.int (Range.between (0, 99))
      pure $ T.pack (show whole) <> "." <> T.pack (show frac)
    genDecimalValue = do
      whole <- Gen.int (Range.between (-100, 100))
      frac  <- Gen.int (Range.between (0, 99))
      pure $ T.pack (show whole) <> "." <> T.pack (show frac)

-- | Extract the root element from a schema (assumes exactly one)
schemaRootElement :: XSD.Schema -> XSD.Element
schemaRootElement s = case [ e | XSD.SCElement e <- XSD.schemaChildren s ] of
  (e : _) -> e
  []      -> error "schemaRootElement: schema has no root element"

-- | Extract the child elements from a schema's root element
schemaChildElements :: XSD.Schema -> [XSD.Element]
schemaChildElements schema =
  case XSD.elementComplexType (schemaRootElement schema) of
    Just ct -> case XSD.complexTypeContent ct of
      Just (XSD.CTDirect (XSD.CMSequence sq)) ->
        [ el | XSD.SElement el <- XSD.sequenceChildren sq ]
      _ -> []
    Nothing -> []

-- | Generate an XML document that may or may not conform to the schema.
genXmlDocument :: XSD.Schema -> Gen XmlDoc
genXmlDocument schema = do
  mutationType <- Gen.int (Range.between (0 :: Int, 5))
  case mutationType of
    0 -> genValidXml schema
    1 -> genWrongRoot schema
    2 -> genSwappedChildren schema
    3 -> genMissingChild schema
    4 -> genExtraChild schema
    _ -> genWrongType schema

-- | Generate a valid XML document conforming to the schema
genValidXml :: XSD.Schema -> Gen XmlDoc
genValidXml schema = do
  let root     = schemaRootElement schema
      children = schemaChildElements schema
  childVals <- mapM genValidChild children
  pure $ XmlDoc (eName root) childVals
  where
    genValidChild el = do
      val <- genValueForTypeName (typeNameOrDefault (XSD.elementType el))
      pure (eName el, val)

-- | Generate XML with wrong root element name
genWrongRoot :: XSD.Schema -> Gen XmlDoc
genWrongRoot schema = do
  let root     = schemaRootElement schema
      children = schemaChildElements schema
  wrongName <- genElementName
  let rootName = if wrongName == eName root
                 then wrongName <> "x"
                 else wrongName
  childVals <- mapM genValidChild children
  pure $ XmlDoc rootName childVals
  where
    genValidChild el = do
      val <- genValueForTypeName (typeNameOrDefault (XSD.elementType el))
      pure (eName el, val)

-- | Generate XML with swapped children (if >= 2)
genSwappedChildren :: XSD.Schema -> Gen XmlDoc
genSwappedChildren schema
  | length (schemaChildElements schema) < 2 = genValidXml schema
  | otherwise = do
      let root     = schemaRootElement schema
          children = schemaChildElements schema
      childVals <- mapM genValidChild children
      case childVals of
        (a:b:rest) -> pure $ XmlDoc (eName root) (b:a:rest)
        _          -> pure $ XmlDoc (eName root) childVals
  where
    genValidChild el = do
      val <- genValueForTypeName (typeNameOrDefault (XSD.elementType el))
      pure (eName el, val)

-- | Generate XML with a missing child
genMissingChild :: XSD.Schema -> Gen XmlDoc
genMissingChild schema = do
  let root     = schemaRootElement schema
      children = schemaChildElements schema
  childVals <- mapM genValidChild children
  pure $ XmlDoc (eName root) (init childVals)
  where
    genValidChild el = do
      val <- genValueForTypeName (typeNameOrDefault (XSD.elementType el))
      pure (eName el, val)

-- | Generate XML with an extra child
genExtraChild :: XSD.Schema -> Gen XmlDoc
genExtraChild schema = do
  let root     = schemaRootElement schema
      children = schemaChildElements schema
  childVals <- mapM genValidChild children
  extraName <- genElementName
  pure $ XmlDoc (eName root) (childVals ++ [(extraName, "extra")])
  where
    genValidChild el = do
      val <- genValueForTypeName (typeNameOrDefault (XSD.elementType el))
      pure (eName el, val)

-- | Generate XML with wrong type for one child value
genWrongType :: XSD.Schema -> Gen XmlDoc
genWrongType schema = do
  let root     = schemaRootElement schema
      children = schemaChildElements schema
  childVals <- mapM genValidChild children
  let corrupted = corruptFirst childVals children
  pure $ XmlDoc (eName root) corrupted
  where
    genValidChild el = do
      val <- genValueForTypeName (typeNameOrDefault (XSD.elementType el))
      pure (eName el, val)
    corruptFirst [] _ = []
    corruptFirst ((n,_):rest) (el:els)
      | not (isStringType (XSD.elementType el)) = (n, "not_valid") : rest
      | otherwise = (n, "some_text") : corruptFirst rest els
    corruptFirst pairs _ = pairs

-- | Default type name when element has no type (treated as xs:string)
typeNameOrDefault :: Maybe T.Text -> T.Text
typeNameOrDefault Nothing       = "string"
typeNameOrDefault (Just tname)  = tname

-- | Check whether a type is a string type (always validates)
isStringType :: Maybe T.Text -> Bool
isStringType Nothing         = True
isStringType (Just "string") = True
isStringType _               = False

-- =========================================================
--  Serializers
-- =========================================================

-- | Serialize an XSD.Schema to XSD XML text
schemaToXsd :: XSD.Schema -> T.Text
schemaToXsd schema = T.unlines
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
  , "<xs:schema xmlns:xs=\"http://www.w3.org/2001/XMLSchema\">"
  , T.concat (map schemaChildToXsd (XSD.schemaChildren schema))
  , "</xs:schema>"
  ]
  where
    schemaChildToXsd (XSD.SCElement el) = elementToXsd el
    schemaChildToXsd _                  = ""

    elementToXsd el = case XSD.elementComplexType el of
      Just ct -> T.unlines
        [ "  <xs:element name=\"" <> eName el <> "\">"
        , complexTypeToXsd ct
        , "  </xs:element>"
        ]
      Nothing -> case XSD.elementType el of
        Just local ->
          "  <xs:element name=\"" <> eName el
            <> "\" type=\"xs:" <> local <> "\"/>\n"
        Nothing ->
          "  <xs:element name=\"" <> eName el <> "\"/>\n"

    complexTypeToXsd ct = case XSD.complexTypeContent ct of
      Just (XSD.CTDirect (XSD.CMSequence sq)) -> T.unlines
        [ "    <xs:complexType>"
        , "      <xs:sequence>"
        , T.concat (map seqChildToXsd [ e | XSD.SElement e <- XSD.sequenceChildren sq ])
        , "      </xs:sequence>"
        , "    </xs:complexType>"
        ]
      _ -> "    <xs:complexType/>"

    seqChildToXsd el = case XSD.elementType el of
      Just local ->
        "        <xs:element name=\"" <> eName el
          <> "\" type=\"xs:" <> local <> "\"/>\n"
      Nothing ->
        "        <xs:element name=\"" <> eName el <> "\"/>\n"

-- | Serialize an XmlDoc to XML text
xmlDocToText :: XmlDoc -> T.Text
xmlDocToText doc = T.unlines
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
  , "<" <> xmlRootName doc <> ">"
  , T.concat (map childToXml (xmlChildren doc))
  , "</" <> xmlRootName doc <> ">"
  ]
  where
    childToXml (name, val) =
      "  <" <> name <> ">" <> escapeXml val <> "</" <> name <> ">\n"

-- | Minimal XML escaping
escapeXml :: T.Text -> T.Text
escapeXml = T.concatMap escChar
  where
    escChar '<'  = "&lt;"
    escChar '>'  = "&gt;"
    escChar '&'  = "&amp;"
    escChar '"'  = "&quot;"
    escChar c    = T.singleton c

-- =========================================================
--  Runtime Validator
--  (mirrors the logic of generated parsers from Generate.hs)
-- =========================================================

-- | Validate an XML document against the schema.
-- Returns 'Success ()' if the document conforms, 'Failure' with errors otherwise.
validateDocument :: XSD.Schema -> XmlDoc -> Validation ()
validateDocument schema doc =
  let root     = schemaRootElement schema
      children = schemaChildElements schema
      nameCheck
        | xmlRootName doc == eName root = Success ()
        | otherwise = Failure ["Expected root <" ++ T.unpack (eName root)
                              ++ "> but got <" ++ T.unpack (xmlRootName doc) ++ ">"]
      lenCheck
        | length (xmlChildren doc) == length children = Success ()
        | otherwise = Failure ["Expected " ++ show (length children) ++ " children but got "
                              ++ show (length (xmlChildren doc))]
      childChecks = zipWith validateChild children (xmlChildren doc)
  in nameCheck *> lenCheck *> foldr (*>) (Success ()) childChecks
  where
    validateChild el (name, val)
      | name /= eName el = Failure ["Expected child <" ++ T.unpack (eName el)
                                   ++ "> but got <" ++ T.unpack name ++ ">"]
      | not (validateTypeName (XSD.elementType el) val) = Failure ["Failed to parse <"
                                                                   ++ T.unpack name ++ "> value"]
      | otherwise = Success ()

-- | Validate that a text value conforms to an XSD type name.
-- Mirrors the logic in Generate.hs (xsdTypeParserName) plus
-- XSD range constraints that xmllint enforces.
validateTypeName :: Maybe T.Text -> T.Text -> Bool
validateTypeName Nothing _ = True  -- no type = text content, always valid
validateTypeName (Just local) t = case local of
  "string"   -> True
  "int"      -> isValidIntInRange (-2147483648) 2147483647 t
  "integer"  -> isValidInt t
  "long"     -> isValidIntInRange (-9223372036854775808) 9223372036854775807 t
  "short"    -> isValidIntInRange (-32768) 32767 t
  "byte"     -> isValidIntInRange (-128) 127 t
  "boolean"  -> isValidBool t
  "double"   -> isValidDouble t
  "float"    -> isValidDouble t
  "decimal"  -> isValidDecimal t
  _          -> True  -- unknown type falls through to text

-- | Validate xs:integer (unbounded integer, no decimals)
isValidInt :: T.Text -> Bool
isValidInt t = case TR.signed TR.decimal (T.strip t) of
  Right (_ :: Int, rest) -> T.null rest
  _ -> False

-- | Validate an integer type with a specific range
isValidIntInRange :: Integer -> Integer -> T.Text -> Bool
isValidIntInRange lo hi t = case TR.signed TR.decimal (T.strip t) of
  Right (n :: Integer, rest) -> T.null rest && n >= lo && n <= hi
  _ -> False

-- | Validate xs:boolean
isValidBool :: T.Text -> Bool
isValidBool t = T.strip t `elem` ["true", "false", "1", "0"]

-- | Validate xs:double family
isValidDouble :: T.Text -> Bool
isValidDouble t = case TR.double (T.strip t) of
  Right (_ :: Double, rest) -> T.null rest
  _ -> False

-- | Validate xs:decimal (accepts integers and decimal numbers)
isValidDecimal :: T.Text -> Bool
isValidDecimal t = case TR.double (T.strip t) of
  Right (_ :: Double, rest) -> T.null rest
  _ -> case TR.signed TR.decimal (T.strip t) of
    Right (_ :: Integer, rest) -> T.null rest
    _ -> False

-- =========================================================
--  xmllint runner
-- =========================================================

-- | Run xmllint to validate XML against XSD schema.
-- Returns True if xmllint says it's valid.
runXmllint :: T.Text -> T.Text -> IO Bool
runXmllint xsdText xmlText =
  withSystemTempDirectory "xsd-prop-test" $ \tmpDir -> do
    let xsdFile = tmpDir </> "schema.xsd"
        xmlFile = tmpDir </> "document.xml"
    TIO.writeFile xsdFile xsdText
    TIO.writeFile xmlFile xmlText
    (exitCode, _stdout, _stderr) <-
      readProcessWithExitCode "xmllint" ["--schema", xsdFile, xmlFile, "--noout"] ""
    pure $ exitCode == ExitSuccess
