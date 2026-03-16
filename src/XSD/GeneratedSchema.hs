{-# LANGUAGE OverloadedStrings #-}

module XSD.GeneratedSchema where

import qualified Data.Text as T
import qualified Data.XML.Types as XML
import Data.Time (Day, UTCTime)
import qualified XSD.Types as XSD

-- Generated types
-- Qualified name (namespace URI, local name)
type QName = (Maybe T.Text, T.Text)

-- A name referring to a type, possibly qualified.
type TypeName = QName

-- Basic XML Schema built-in datatypes as Haskell synonyms.
type XsdString = T.Text
type XsdInt = Integer
type XsdBool = Bool
type XsdDate = Day
type XsdDateTime = UTCTime

-- Facets on simple type restrictions.
data Facet
  = MinLength Int
  | MaxLength Int
  | Pattern T.Text
  | Enumeration [T.Text]
  deriving (Eq, Show)

-- Restriction base and its facets.
data Restriction = Restriction
  { restrictionBase :: TypeName
  , restrictionFacets :: [Facet]
  }
  deriving (Eq, Show)

-- Simple type definition.
data SimpleType = SimpleType
  { simpleTypeName :: Maybe T.Text
  , simpleTypeRestriction :: Maybe Restriction
  }
  deriving (Eq, Show)

-- Complex type content model (simple subset).
data ComplexType = ComplexType
  { complexTypeName :: Maybe T.Text
  , complexTypeElements :: [Element]
  }
  deriving (Eq, Show)

-- Element declaration.
data Element = Element
  { elementName :: T.Text
  , elementType :: Maybe TypeName
  , elementComplex :: Maybe ComplexType
  , elementSimple :: Maybe SimpleType
  }
  deriving (Eq, Show)

-- Top-level schema container.
data Schema = Schema
  { schemaTargetNamespace :: Maybe T.Text
  , schemaElements :: [Element]
  , schemaSimpleTypes :: [SimpleType]
  , schemaComplexTypes :: [ComplexType]
  }
  deriving (Eq, Show)

-- Utility functions
isElement :: T.Text -> XML.Element -> Bool
isElement name el = XML.nameLocalName (XML.elementName el) == name

parseElementWith :: T.Text -> (T.Text -> a) -> XML.Element -> Maybe a
parseElementWith name ctor el = if isElement name el then Just (ctor (nodeContentToText el)) else Nothing

renderElementWith :: T.Text -> T.Text -> XML.Element
renderElementWith name content = XML.Element { XML.elementName = XML.Name name Nothing Nothing, XML.elementAttributes = [], XML.elementNodes = [XML.NodeContent (XML.ContentText content)] }

nodeContentToText :: XML.Element -> T.Text
nodeContentToText e = T.concat [t | XML.NodeContent (XML.ContentText t) <- XML.elementNodes e]

-- Element parsers
parseSchema :: XML.Element -> Maybe XSD.Schema
parseSchema el = if XML.nameLocalName (XML.elementName el) == "schema" then Just (XSD.Schema Nothing [] [] []) else Nothing
parseAnyAttribute :: XML.Element -> Maybe XSD.AnyAttribute
parseAnyAttribute el = if XML.nameLocalName (XML.elementName el) == "anyAttribute" then Just XSD.AnyAttribute else Nothing
parseComplexContent :: XML.Element -> Maybe XSD.ComplexContent
parseComplexContent el = if XML.nameLocalName (XML.elementName el) == "complexContent" then Just XSD.ComplexContent else Nothing
parseOpenContent :: XML.Element -> Maybe XSD.OpenContent
parseOpenContent el = if XML.nameLocalName (XML.elementName el) == "openContent" then Just XSD.OpenContent else Nothing
parseDefaultOpenContent :: XML.Element -> Maybe XSD.DefaultOpenContent
parseDefaultOpenContent el = if XML.nameLocalName (XML.elementName el) == "defaultOpenContent" then Just XSD.DefaultOpenContent else Nothing
parseSimpleContent :: XML.Element -> Maybe XSD.SimpleContent
parseSimpleContent el = if XML.nameLocalName (XML.elementName el) == "simpleContent" then Just XSD.SimpleContent else Nothing
parseComplexType :: XML.Element -> Maybe XSD.ComplexType
parseComplexType el = if XML.nameLocalName (XML.elementName el) == "complexType" then Just (XSD.ComplexType Nothing [] Nothing) else Nothing
parseElement :: XML.Element -> Maybe XSD.Element
parseElement el = if XML.nameLocalName (XML.elementName el) == "element" then Just (XSD.Element "" Nothing Nothing Nothing False False Nothing Nothing Nothing) else Nothing
parseAll :: XML.Element -> Maybe XSD.All
parseAll el = if XML.nameLocalName (XML.elementName el) == "all" then Just XSD.All else Nothing
parseChoice :: XML.Element -> Maybe XSD.Choice
parseChoice el = if XML.nameLocalName (XML.elementName el) == "choice" then Just XSD.Choice else Nothing
parseSequence :: XML.Element -> Maybe XSD.Sequence
parseSequence el = if XML.nameLocalName (XML.elementName el) == "sequence" then Just (XSD.Sequence []) else Nothing
parseGroup :: XML.Element -> Maybe XSD.Group
parseGroup el = if XML.nameLocalName (XML.elementName el) == "group" then Just XSD.Group else Nothing
parseAny :: XML.Element -> Maybe XSD.Any
parseAny el = if XML.nameLocalName (XML.elementName el) == "any" then Just XSD.Any else Nothing
parseAttribute :: XML.Element -> Maybe XSD.Attribute
parseAttribute el = if XML.nameLocalName (XML.elementName el) == "attribute" then Just (XSD.Attribute "" Nothing) else Nothing
parseAttributeGroup :: XML.Element -> Maybe XSD.AttributeGroup
parseAttributeGroup el = if XML.nameLocalName (XML.elementName el) == "attributeGroup" then Just XSD.AttributeGroup else Nothing
parseInclude :: XML.Element -> Maybe XSD.Include
parseInclude el = if XML.nameLocalName (XML.elementName el) == "include" then Just XSD.Include else Nothing
parseRedefine :: XML.Element -> Maybe XSD.Redefine
parseRedefine el = if XML.nameLocalName (XML.elementName el) == "redefine" then Just XSD.Redefine else Nothing
parseOverride :: XML.Element -> Maybe XSD.Override
parseOverride el = if XML.nameLocalName (XML.elementName el) == "override" then Just XSD.Override else Nothing
parseImport :: XML.Element -> Maybe XSD.Import
parseImport el = if XML.nameLocalName (XML.elementName el) == "import" then Just XSD.Import else Nothing
parseSelector :: XML.Element -> Maybe XSD.Selector
parseSelector el = if XML.nameLocalName (XML.elementName el) == "selector" then Just XSD.Selector else Nothing
parseField :: XML.Element -> Maybe XSD.Field
parseField el = if XML.nameLocalName (XML.elementName el) == "field" then Just XSD.Field else Nothing
parseUnique :: XML.Element -> Maybe XSD.Unique
parseUnique el = if XML.nameLocalName (XML.elementName el) == "unique" then Just XSD.Unique else Nothing
parseKey :: XML.Element -> Maybe XSD.Key
parseKey el = if XML.nameLocalName (XML.elementName el) == "key" then Just XSD.Key else Nothing
parseKeyref :: XML.Element -> Maybe XSD.Keyref
parseKeyref el = if XML.nameLocalName (XML.elementName el) == "keyref" then Just XSD.Keyref else Nothing
parseNotation :: XML.Element -> Maybe XSD.Notation
parseNotation el = if XML.nameLocalName (XML.elementName el) == "notation" then Just XSD.Notation else Nothing
parseAppinfo :: XML.Element -> Maybe XSD.Appinfo
parseAppinfo el = if XML.nameLocalName (XML.elementName el) == "appinfo" then Just XSD.Appinfo else Nothing
parseDocumentation :: XML.Element -> Maybe XSD.Documentation
parseDocumentation el = if XML.nameLocalName (XML.elementName el) == "documentation" then Just XSD.Documentation else Nothing
parseAnnotation :: XML.Element -> Maybe XSD.Annotation
parseAnnotation el = if XML.nameLocalName (XML.elementName el) == "annotation" then Just XSD.Annotation else Nothing
parseSimpleType :: XML.Element -> Maybe XSD.SimpleType
parseSimpleType el = if XML.nameLocalName (XML.elementName el) == "simpleType" then Just (XSD.SimpleType Nothing Nothing) else Nothing
parseFacet :: XML.Element -> Maybe XSD.Facet
parseFacet el = if XML.nameLocalName (XML.elementName el) == "facet" then Just (XSD.MinLength 0) else Nothing
parseRestriction :: XML.Element -> Maybe XSD.Restriction
parseRestriction el = if XML.nameLocalName (XML.elementName el) == "restriction" then Just (XSD.Restriction (Nothing, "") []) else Nothing
parseList :: XML.Element -> Maybe XSD.List
parseList el = if XML.nameLocalName (XML.elementName el) == "list" then Just XSD.List else Nothing
parseUnion :: XML.Element -> Maybe XSD.Union
parseUnion el = if XML.nameLocalName (XML.elementName el) == "union" then Just XSD.Union else Nothing
parseMinExclusive :: XML.Element -> Maybe XSD.MinExclusive
parseMinExclusive el = if XML.nameLocalName (XML.elementName el) == "minExclusive" then Just XSD.MinExclusive else Nothing
parseMinInclusive :: XML.Element -> Maybe XSD.MinInclusive
parseMinInclusive el = if XML.nameLocalName (XML.elementName el) == "minInclusive" then Just XSD.MinInclusive else Nothing
parseMaxExclusive :: XML.Element -> Maybe XSD.MaxExclusive
parseMaxExclusive el = if XML.nameLocalName (XML.elementName el) == "maxExclusive" then Just XSD.MaxExclusive else Nothing
parseMaxInclusive :: XML.Element -> Maybe XSD.MaxInclusive
parseMaxInclusive el = if XML.nameLocalName (XML.elementName el) == "maxInclusive" then Just XSD.MaxInclusive else Nothing
parseTotalDigits :: XML.Element -> Maybe XSD.TotalDigits
parseTotalDigits el = if XML.nameLocalName (XML.elementName el) == "totalDigits" then Just XSD.TotalDigits else Nothing
parseFractionDigits :: XML.Element -> Maybe XSD.FractionDigits
parseFractionDigits el = if XML.nameLocalName (XML.elementName el) == "fractionDigits" then Just XSD.FractionDigits else Nothing
parseLength :: XML.Element -> Maybe XSD.Length
parseLength el = if XML.nameLocalName (XML.elementName el) == "length" then Just XSD.Length else Nothing
parseMinLength :: XML.Element -> Maybe XSD.Facet
parseMinLength el = if XML.nameLocalName (XML.elementName el) == "minLength" then Just (XSD.MinLength (read (T.unpack (nodeContentToText el)))) else Nothing
parseMaxLength :: XML.Element -> Maybe XSD.Facet
parseMaxLength el = if XML.nameLocalName (XML.elementName el) == "maxLength" then Just (XSD.MaxLength (read (T.unpack (nodeContentToText el)))) else Nothing
parseEnumeration :: XML.Element -> Maybe XSD.Facet
parseEnumeration el = if XML.nameLocalName (XML.elementName el) == "enumeration" then Just (XSD.Enumeration [nodeContentToText el]) else Nothing
parseWhiteSpace :: XML.Element -> Maybe XSD.WhiteSpace
parseWhiteSpace el = if XML.nameLocalName (XML.elementName el) == "whiteSpace" then Just XSD.WhiteSpace else Nothing
parsePattern :: XML.Element -> Maybe XSD.Facet
parsePattern el = if XML.nameLocalName (XML.elementName el) == "pattern" then Just (XSD.Pattern (nodeContentToText el)) else Nothing
parseAssertion :: XML.Element -> Maybe XSD.Assertion
parseAssertion el = if XML.nameLocalName (XML.elementName el) == "assertion" then Just XSD.Assertion else Nothing
parseExplicitTimezone :: XML.Element -> Maybe XSD.ExplicitTimezone
parseExplicitTimezone el = if XML.nameLocalName (XML.elementName el) == "explicitTimezone" then Just XSD.ExplicitTimezone else Nothing

-- Element renderers
renderSchema :: T.Text -> XML.Element
renderSchema = renderElementWith "schema"
renderAnyAttribute :: T.Text -> XML.Element
renderAnyAttribute = renderElementWith "anyAttribute"
renderComplexContent :: T.Text -> XML.Element
renderComplexContent = renderElementWith "complexContent"
renderOpenContent :: T.Text -> XML.Element
renderOpenContent = renderElementWith "openContent"
renderDefaultOpenContent :: T.Text -> XML.Element
renderDefaultOpenContent = renderElementWith "defaultOpenContent"
renderSimpleContent :: T.Text -> XML.Element
renderSimpleContent = renderElementWith "simpleContent"
renderComplexType :: T.Text -> XML.Element
renderComplexType = renderElementWith "complexType"
renderElement :: T.Text -> XML.Element
renderElement = renderElementWith "element"
renderAll :: T.Text -> XML.Element
renderAll = renderElementWith "all"
renderChoice :: T.Text -> XML.Element
renderChoice = renderElementWith "choice"
renderSequence :: T.Text -> XML.Element
renderSequence = renderElementWith "sequence"
renderGroup :: T.Text -> XML.Element
renderGroup = renderElementWith "group"
renderAny :: T.Text -> XML.Element
renderAny = renderElementWith "any"
renderAttribute :: T.Text -> XML.Element
renderAttribute = renderElementWith "attribute"
renderAttributeGroup :: T.Text -> XML.Element
renderAttributeGroup = renderElementWith "attributeGroup"
renderInclude :: T.Text -> XML.Element
renderInclude = renderElementWith "include"
renderRedefine :: T.Text -> XML.Element
renderRedefine = renderElementWith "redefine"
renderOverride :: T.Text -> XML.Element
renderOverride = renderElementWith "override"
renderImport :: T.Text -> XML.Element
renderImport = renderElementWith "import"
renderSelector :: T.Text -> XML.Element
renderSelector = renderElementWith "selector"
renderField :: T.Text -> XML.Element
renderField = renderElementWith "field"
renderUnique :: T.Text -> XML.Element
renderUnique = renderElementWith "unique"
renderKey :: T.Text -> XML.Element
renderKey = renderElementWith "key"
renderKeyref :: T.Text -> XML.Element
renderKeyref = renderElementWith "keyref"
renderNotation :: T.Text -> XML.Element
renderNotation = renderElementWith "notation"
renderAppinfo :: T.Text -> XML.Element
renderAppinfo = renderElementWith "appinfo"
renderDocumentation :: T.Text -> XML.Element
renderDocumentation = renderElementWith "documentation"
renderAnnotation :: T.Text -> XML.Element
renderAnnotation = renderElementWith "annotation"
renderSimpleType :: T.Text -> XML.Element
renderSimpleType = renderElementWith "simpleType"
renderFacet :: T.Text -> XML.Element
renderFacet = renderElementWith "facet"
renderRestriction :: T.Text -> XML.Element
renderRestriction = renderElementWith "restriction"
renderList :: T.Text -> XML.Element
renderList = renderElementWith "list"
renderUnion :: T.Text -> XML.Element
renderUnion = renderElementWith "union"
renderMinExclusive :: T.Text -> XML.Element
renderMinExclusive = renderElementWith "minExclusive"
renderMinInclusive :: T.Text -> XML.Element
renderMinInclusive = renderElementWith "minInclusive"
renderMaxExclusive :: T.Text -> XML.Element
renderMaxExclusive = renderElementWith "maxExclusive"
renderMaxInclusive :: T.Text -> XML.Element
renderMaxInclusive = renderElementWith "maxInclusive"
renderTotalDigits :: T.Text -> XML.Element
renderTotalDigits = renderElementWith "totalDigits"
renderFractionDigits :: T.Text -> XML.Element
renderFractionDigits = renderElementWith "fractionDigits"
renderLength :: T.Text -> XML.Element
renderLength = renderElementWith "length"
renderMinLength :: T.Text -> XML.Element
renderMinLength = renderElementWith "minLength"
renderMaxLength :: T.Text -> XML.Element
renderMaxLength = renderElementWith "maxLength"
renderEnumeration :: T.Text -> XML.Element
renderEnumeration = renderElementWith "enumeration"
renderWhiteSpace :: T.Text -> XML.Element
renderWhiteSpace = renderElementWith "whiteSpace"
renderPattern :: T.Text -> XML.Element
renderPattern = renderElementWith "pattern"
renderAssertion :: T.Text -> XML.Element
renderAssertion = renderElementWith "assertion"
renderExplicitTimezone :: T.Text -> XML.Element
renderExplicitTimezone = renderElementWith "explicitTimezone"

