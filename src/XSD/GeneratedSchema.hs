{-# LANGUAGE OverloadedStrings #-}

module XSD.GeneratedSchema where

import qualified Data.Text as T
import qualified Data.XML.Types as XML
import Data.Time (Day, UTCTime)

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
parseSchema :: XML.Element -> Maybe Schema
parseSchema = parseElementWith "schema" Schema
parseAnyAttribute :: XML.Element -> Maybe AnyAttribute
parseAnyAttribute = parseElementWith "anyAttribute" AnyAttribute
parseComplexContent :: XML.Element -> Maybe ComplexContent
parseComplexContent = parseElementWith "complexContent" ComplexContent
parseOpenContent :: XML.Element -> Maybe OpenContent
parseOpenContent = parseElementWith "openContent" OpenContent
parseDefaultOpenContent :: XML.Element -> Maybe DefaultOpenContent
parseDefaultOpenContent = parseElementWith "defaultOpenContent" DefaultOpenContent
parseSimpleContent :: XML.Element -> Maybe SimpleContent
parseSimpleContent = parseElementWith "simpleContent" SimpleContent
parseComplexType :: XML.Element -> Maybe ComplexType
parseComplexType = parseElementWith "complexType" ComplexType
parseElement :: XML.Element -> Maybe Element
parseElement = parseElementWith "element" Element
parseAll :: XML.Element -> Maybe All
parseAll = parseElementWith "all" All
parseChoice :: XML.Element -> Maybe Choice
parseChoice = parseElementWith "choice" Choice
parseSequence :: XML.Element -> Maybe Sequence
parseSequence = parseElementWith "sequence" Sequence
parseGroup :: XML.Element -> Maybe Group
parseGroup = parseElementWith "group" Group
parseAny :: XML.Element -> Maybe Any
parseAny = parseElementWith "any" Any
parseAttribute :: XML.Element -> Maybe Attribute
parseAttribute = parseElementWith "attribute" Attribute
parseAttributeGroup :: XML.Element -> Maybe AttributeGroup
parseAttributeGroup = parseElementWith "attributeGroup" AttributeGroup
parseInclude :: XML.Element -> Maybe Include
parseInclude = parseElementWith "include" Include
parseRedefine :: XML.Element -> Maybe Redefine
parseRedefine = parseElementWith "redefine" Redefine
parseOverride :: XML.Element -> Maybe Override
parseOverride = parseElementWith "override" Override
parseImport :: XML.Element -> Maybe Import
parseImport = parseElementWith "import" Import
parseSelector :: XML.Element -> Maybe Selector
parseSelector = parseElementWith "selector" Selector
parseField :: XML.Element -> Maybe Field
parseField = parseElementWith "field" Field
parseUnique :: XML.Element -> Maybe Unique
parseUnique = parseElementWith "unique" Unique
parseKey :: XML.Element -> Maybe Key
parseKey = parseElementWith "key" Key
parseKeyref :: XML.Element -> Maybe Keyref
parseKeyref = parseElementWith "keyref" Keyref
parseNotation :: XML.Element -> Maybe Notation
parseNotation = parseElementWith "notation" Notation
parseAppinfo :: XML.Element -> Maybe Appinfo
parseAppinfo = parseElementWith "appinfo" Appinfo
parseDocumentation :: XML.Element -> Maybe Documentation
parseDocumentation = parseElementWith "documentation" Documentation
parseAnnotation :: XML.Element -> Maybe Annotation
parseAnnotation = parseElementWith "annotation" Annotation
parseSimpleType :: XML.Element -> Maybe SimpleType
parseSimpleType = parseElementWith "simpleType" SimpleType
parseFacet :: XML.Element -> Maybe Facet
parseFacet = parseElementWith "facet" Facet
parseRestriction :: XML.Element -> Maybe Restriction
parseRestriction = parseElementWith "restriction" Restriction
parseList :: XML.Element -> Maybe List
parseList = parseElementWith "list" List
parseUnion :: XML.Element -> Maybe Union
parseUnion = parseElementWith "union" Union
parseMinExclusive :: XML.Element -> Maybe MinExclusive
parseMinExclusive = parseElementWith "minExclusive" MinExclusive
parseMinInclusive :: XML.Element -> Maybe MinInclusive
parseMinInclusive = parseElementWith "minInclusive" MinInclusive
parseMaxExclusive :: XML.Element -> Maybe MaxExclusive
parseMaxExclusive = parseElementWith "maxExclusive" MaxExclusive
parseMaxInclusive :: XML.Element -> Maybe MaxInclusive
parseMaxInclusive = parseElementWith "maxInclusive" MaxInclusive
parseTotalDigits :: XML.Element -> Maybe TotalDigits
parseTotalDigits = parseElementWith "totalDigits" TotalDigits
parseFractionDigits :: XML.Element -> Maybe FractionDigits
parseFractionDigits = parseElementWith "fractionDigits" FractionDigits
parseLength :: XML.Element -> Maybe Length
parseLength = parseElementWith "length" Length
parseMinLength :: XML.Element -> Maybe MinLength
parseMinLength = parseElementWith "minLength" MinLength
parseMaxLength :: XML.Element -> Maybe MaxLength
parseMaxLength = parseElementWith "maxLength" MaxLength
parseEnumeration :: XML.Element -> Maybe Enumeration
parseEnumeration = parseElementWith "enumeration" Enumeration
parseWhiteSpace :: XML.Element -> Maybe WhiteSpace
parseWhiteSpace = parseElementWith "whiteSpace" WhiteSpace
parsePattern :: XML.Element -> Maybe Pattern
parsePattern = parseElementWith "pattern" Pattern
parseAssertion :: XML.Element -> Maybe Assertion
parseAssertion = parseElementWith "assertion" Assertion
parseExplicitTimezone :: XML.Element -> Maybe ExplicitTimezone
parseExplicitTimezone = parseElementWith "explicitTimezone" ExplicitTimezone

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

