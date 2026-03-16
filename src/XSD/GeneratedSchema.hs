{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module XSD.GeneratedSchema where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

newtype Schema = Schema {_content :: T.Text} deriving (Show, Eq)
parseSchema :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Schema
parseSchema el = XSD.Helpers.checkElement "schema" 0 el *> XSD.Helpers.Success (Schema (XSD.Helpers.nodeContentToText el))
renderSchema :: Schema -> Data.XML.Types.Element
renderSchema (Schema c) = XSD.Helpers.textElement "schema" c
instance XSD.Helpers.XSDParseable Schema
    where {parseXML = parseSchema; renderXML = renderSchema}
newtype AnyAttribute
    = AnyAttribute {_content :: T.Text}
    deriving (Show, Eq)
parseAnyAttribute :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation AnyAttribute
parseAnyAttribute el = XSD.Helpers.checkElement "anyAttribute" 0 el *> XSD.Helpers.Success (AnyAttribute (XSD.Helpers.nodeContentToText el))
renderAnyAttribute :: AnyAttribute -> Data.XML.Types.Element
renderAnyAttribute (AnyAttribute c) = XSD.Helpers.textElement "anyAttribute" c
instance XSD.Helpers.XSDParseable AnyAttribute
    where {parseXML = parseAnyAttribute;
           renderXML = renderAnyAttribute}
newtype ComplexContent
    = ComplexContent {_content :: T.Text}
    deriving (Show, Eq)
parseComplexContent :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation ComplexContent
parseComplexContent el = XSD.Helpers.checkElement "complexContent" 0 el *> XSD.Helpers.Success (ComplexContent (XSD.Helpers.nodeContentToText el))
renderComplexContent :: ComplexContent -> Data.XML.Types.Element
renderComplexContent (ComplexContent c) = XSD.Helpers.textElement "complexContent" c
instance XSD.Helpers.XSDParseable ComplexContent
    where {parseXML = parseComplexContent;
           renderXML = renderComplexContent}
newtype OpenContent
    = OpenContent {_content :: T.Text}
    deriving (Show, Eq)
parseOpenContent :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation OpenContent
parseOpenContent el = XSD.Helpers.checkElement "openContent" 0 el *> XSD.Helpers.Success (OpenContent (XSD.Helpers.nodeContentToText el))
renderOpenContent :: OpenContent -> Data.XML.Types.Element
renderOpenContent (OpenContent c) = XSD.Helpers.textElement "openContent" c
instance XSD.Helpers.XSDParseable OpenContent
    where {parseXML = parseOpenContent; renderXML = renderOpenContent}
newtype DefaultOpenContent
    = DefaultOpenContent {_content :: T.Text}
    deriving (Show, Eq)
parseDefaultOpenContent :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation DefaultOpenContent
parseDefaultOpenContent el = XSD.Helpers.checkElement "defaultOpenContent" 0 el *> XSD.Helpers.Success (DefaultOpenContent (XSD.Helpers.nodeContentToText el))
renderDefaultOpenContent :: DefaultOpenContent ->
                            Data.XML.Types.Element
renderDefaultOpenContent (DefaultOpenContent c) = XSD.Helpers.textElement "defaultOpenContent" c
instance XSD.Helpers.XSDParseable DefaultOpenContent
    where {parseXML = parseDefaultOpenContent;
           renderXML = renderDefaultOpenContent}
newtype SimpleContent
    = SimpleContent {_content :: T.Text}
    deriving (Show, Eq)
parseSimpleContent :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation SimpleContent
parseSimpleContent el = XSD.Helpers.checkElement "simpleContent" 0 el *> XSD.Helpers.Success (SimpleContent (XSD.Helpers.nodeContentToText el))
renderSimpleContent :: SimpleContent -> Data.XML.Types.Element
renderSimpleContent (SimpleContent c) = XSD.Helpers.textElement "simpleContent" c
instance XSD.Helpers.XSDParseable SimpleContent
    where {parseXML = parseSimpleContent;
           renderXML = renderSimpleContent}
newtype ComplexType
    = ComplexType {_content :: T.Text}
    deriving (Show, Eq)
parseComplexType :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation ComplexType
parseComplexType el = XSD.Helpers.checkElement "complexType" 0 el *> XSD.Helpers.Success (ComplexType (XSD.Helpers.nodeContentToText el))
renderComplexType :: ComplexType -> Data.XML.Types.Element
renderComplexType (ComplexType c) = XSD.Helpers.textElement "complexType" c
instance XSD.Helpers.XSDParseable ComplexType
    where {parseXML = parseComplexType; renderXML = renderComplexType}
newtype Element = Element {_content :: T.Text} deriving (Show, Eq)
parseElement :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Element
parseElement el = XSD.Helpers.checkElement "element" 0 el *> XSD.Helpers.Success (Element (XSD.Helpers.nodeContentToText el))
renderElement :: Element -> Data.XML.Types.Element
renderElement (Element c) = XSD.Helpers.textElement "element" c
instance XSD.Helpers.XSDParseable Element
    where {parseXML = parseElement; renderXML = renderElement}
newtype All = All {_content :: T.Text} deriving (Show, Eq)
parseAll :: Data.XML.Types.Element -> XSD.Helpers.Validation All
parseAll el = XSD.Helpers.checkElement "all" 0 el *> XSD.Helpers.Success (All (XSD.Helpers.nodeContentToText el))
renderAll :: All -> Data.XML.Types.Element
renderAll (All c) = XSD.Helpers.textElement "all" c
instance XSD.Helpers.XSDParseable All
    where {parseXML = parseAll; renderXML = renderAll}
newtype Choice = Choice {_content :: T.Text} deriving (Show, Eq)
parseChoice :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Choice
parseChoice el = XSD.Helpers.checkElement "choice" 0 el *> XSD.Helpers.Success (Choice (XSD.Helpers.nodeContentToText el))
renderChoice :: Choice -> Data.XML.Types.Element
renderChoice (Choice c) = XSD.Helpers.textElement "choice" c
instance XSD.Helpers.XSDParseable Choice
    where {parseXML = parseChoice; renderXML = renderChoice}
newtype Sequence
    = Sequence {_content :: T.Text}
    deriving (Show, Eq)
parseSequence :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Sequence
parseSequence el = XSD.Helpers.checkElement "sequence" 0 el *> XSD.Helpers.Success (Sequence (XSD.Helpers.nodeContentToText el))
renderSequence :: Sequence -> Data.XML.Types.Element
renderSequence (Sequence c) = XSD.Helpers.textElement "sequence" c
instance XSD.Helpers.XSDParseable Sequence
    where {parseXML = parseSequence; renderXML = renderSequence}
newtype Group = Group {_content :: T.Text} deriving (Show, Eq)
parseGroup :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Group
parseGroup el = XSD.Helpers.checkElement "group" 0 el *> XSD.Helpers.Success (Group (XSD.Helpers.nodeContentToText el))
renderGroup :: Group -> Data.XML.Types.Element
renderGroup (Group c) = XSD.Helpers.textElement "group" c
instance XSD.Helpers.XSDParseable Group
    where {parseXML = parseGroup; renderXML = renderGroup}
newtype Any = Any {_content :: T.Text} deriving (Show, Eq)
parseAny :: Data.XML.Types.Element -> XSD.Helpers.Validation Any
parseAny el = XSD.Helpers.checkElement "any" 0 el *> XSD.Helpers.Success (Any (XSD.Helpers.nodeContentToText el))
renderAny :: Any -> Data.XML.Types.Element
renderAny (Any c) = XSD.Helpers.textElement "any" c
instance XSD.Helpers.XSDParseable Any
    where {parseXML = parseAny; renderXML = renderAny}
newtype Attribute
    = Attribute {_content :: T.Text}
    deriving (Show, Eq)
parseAttribute :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Attribute
parseAttribute el = XSD.Helpers.checkElement "attribute" 0 el *> XSD.Helpers.Success (Attribute (XSD.Helpers.nodeContentToText el))
renderAttribute :: Attribute -> Data.XML.Types.Element
renderAttribute (Attribute c) = XSD.Helpers.textElement "attribute" c
instance XSD.Helpers.XSDParseable Attribute
    where {parseXML = parseAttribute; renderXML = renderAttribute}
newtype AttributeGroup
    = AttributeGroup {_content :: T.Text}
    deriving (Show, Eq)
parseAttributeGroup :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation AttributeGroup
parseAttributeGroup el = XSD.Helpers.checkElement "attributeGroup" 0 el *> XSD.Helpers.Success (AttributeGroup (XSD.Helpers.nodeContentToText el))
renderAttributeGroup :: AttributeGroup -> Data.XML.Types.Element
renderAttributeGroup (AttributeGroup c) = XSD.Helpers.textElement "attributeGroup" c
instance XSD.Helpers.XSDParseable AttributeGroup
    where {parseXML = parseAttributeGroup;
           renderXML = renderAttributeGroup}
newtype Include = Include {_content :: T.Text} deriving (Show, Eq)
parseInclude :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Include
parseInclude el = XSD.Helpers.checkElement "include" 0 el *> XSD.Helpers.Success (Include (XSD.Helpers.nodeContentToText el))
renderInclude :: Include -> Data.XML.Types.Element
renderInclude (Include c) = XSD.Helpers.textElement "include" c
instance XSD.Helpers.XSDParseable Include
    where {parseXML = parseInclude; renderXML = renderInclude}
newtype Redefine
    = Redefine {_content :: T.Text}
    deriving (Show, Eq)
parseRedefine :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Redefine
parseRedefine el = XSD.Helpers.checkElement "redefine" 0 el *> XSD.Helpers.Success (Redefine (XSD.Helpers.nodeContentToText el))
renderRedefine :: Redefine -> Data.XML.Types.Element
renderRedefine (Redefine c) = XSD.Helpers.textElement "redefine" c
instance XSD.Helpers.XSDParseable Redefine
    where {parseXML = parseRedefine; renderXML = renderRedefine}
newtype Override
    = Override {_content :: T.Text}
    deriving (Show, Eq)
parseOverride :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Override
parseOverride el = XSD.Helpers.checkElement "override" 0 el *> XSD.Helpers.Success (Override (XSD.Helpers.nodeContentToText el))
renderOverride :: Override -> Data.XML.Types.Element
renderOverride (Override c) = XSD.Helpers.textElement "override" c
instance XSD.Helpers.XSDParseable Override
    where {parseXML = parseOverride; renderXML = renderOverride}
newtype Import = Import {_content :: T.Text} deriving (Show, Eq)
parseImport :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Import
parseImport el = XSD.Helpers.checkElement "import" 0 el *> XSD.Helpers.Success (Import (XSD.Helpers.nodeContentToText el))
renderImport :: Import -> Data.XML.Types.Element
renderImport (Import c) = XSD.Helpers.textElement "import" c
instance XSD.Helpers.XSDParseable Import
    where {parseXML = parseImport; renderXML = renderImport}
newtype Selector
    = Selector {_content :: T.Text}
    deriving (Show, Eq)
parseSelector :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Selector
parseSelector el = XSD.Helpers.checkElement "selector" 0 el *> XSD.Helpers.Success (Selector (XSD.Helpers.nodeContentToText el))
renderSelector :: Selector -> Data.XML.Types.Element
renderSelector (Selector c) = XSD.Helpers.textElement "selector" c
instance XSD.Helpers.XSDParseable Selector
    where {parseXML = parseSelector; renderXML = renderSelector}
newtype Field = Field {_content :: T.Text} deriving (Show, Eq)
parseField :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Field
parseField el = XSD.Helpers.checkElement "field" 0 el *> XSD.Helpers.Success (Field (XSD.Helpers.nodeContentToText el))
renderField :: Field -> Data.XML.Types.Element
renderField (Field c) = XSD.Helpers.textElement "field" c
instance XSD.Helpers.XSDParseable Field
    where {parseXML = parseField; renderXML = renderField}
newtype Unique = Unique {_content :: T.Text} deriving (Show, Eq)
parseUnique :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Unique
parseUnique el = XSD.Helpers.checkElement "unique" 0 el *> XSD.Helpers.Success (Unique (XSD.Helpers.nodeContentToText el))
renderUnique :: Unique -> Data.XML.Types.Element
renderUnique (Unique c) = XSD.Helpers.textElement "unique" c
instance XSD.Helpers.XSDParseable Unique
    where {parseXML = parseUnique; renderXML = renderUnique}
newtype Key = Key {_content :: T.Text} deriving (Show, Eq)
parseKey :: Data.XML.Types.Element -> XSD.Helpers.Validation Key
parseKey el = XSD.Helpers.checkElement "key" 0 el *> XSD.Helpers.Success (Key (XSD.Helpers.nodeContentToText el))
renderKey :: Key -> Data.XML.Types.Element
renderKey (Key c) = XSD.Helpers.textElement "key" c
instance XSD.Helpers.XSDParseable Key
    where {parseXML = parseKey; renderXML = renderKey}
newtype Keyref = Keyref {_content :: T.Text} deriving (Show, Eq)
parseKeyref :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Keyref
parseKeyref el = XSD.Helpers.checkElement "keyref" 0 el *> XSD.Helpers.Success (Keyref (XSD.Helpers.nodeContentToText el))
renderKeyref :: Keyref -> Data.XML.Types.Element
renderKeyref (Keyref c) = XSD.Helpers.textElement "keyref" c
instance XSD.Helpers.XSDParseable Keyref
    where {parseXML = parseKeyref; renderXML = renderKeyref}
newtype Notation
    = Notation {_content :: T.Text}
    deriving (Show, Eq)
parseNotation :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Notation
parseNotation el = XSD.Helpers.checkElement "notation" 0 el *> XSD.Helpers.Success (Notation (XSD.Helpers.nodeContentToText el))
renderNotation :: Notation -> Data.XML.Types.Element
renderNotation (Notation c) = XSD.Helpers.textElement "notation" c
instance XSD.Helpers.XSDParseable Notation
    where {parseXML = parseNotation; renderXML = renderNotation}
data Appinfo = Appinfo {} deriving (Show, Eq)
parseAppinfo :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Appinfo
parseAppinfo el = XSD.Helpers.checkElement "appinfo" 0 el *> XSD.Helpers.Success Appinfo
renderAppinfo :: Appinfo -> Data.XML.Types.Element
renderAppinfo _v = XSD.Helpers.wrapElement "appinfo" []
instance XSD.Helpers.XSDParseable Appinfo
    where {parseXML = parseAppinfo; renderXML = renderAppinfo}
data Documentation = Documentation {} deriving (Show, Eq)
parseDocumentation :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation Documentation
parseDocumentation el = XSD.Helpers.checkElement "documentation" 0 el *> XSD.Helpers.Success Documentation
renderDocumentation :: Documentation -> Data.XML.Types.Element
renderDocumentation _v = XSD.Helpers.wrapElement "documentation" []
instance XSD.Helpers.XSDParseable Documentation
    where {parseXML = parseDocumentation;
           renderXML = renderDocumentation}
newtype Annotation
    = Annotation {_content :: T.Text}
    deriving (Show, Eq)
parseAnnotation :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation Annotation
parseAnnotation el = XSD.Helpers.checkElement "annotation" 0 el *> XSD.Helpers.Success (Annotation (XSD.Helpers.nodeContentToText el))
renderAnnotation :: Annotation -> Data.XML.Types.Element
renderAnnotation (Annotation c) = XSD.Helpers.textElement "annotation" c
instance XSD.Helpers.XSDParseable Annotation
    where {parseXML = parseAnnotation; renderXML = renderAnnotation}
newtype SimpleType
    = SimpleType {_content :: T.Text}
    deriving (Show, Eq)
parseSimpleType :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation SimpleType
parseSimpleType el = XSD.Helpers.checkElement "simpleType" 0 el *> XSD.Helpers.Success (SimpleType (XSD.Helpers.nodeContentToText el))
renderSimpleType :: SimpleType -> Data.XML.Types.Element
renderSimpleType (SimpleType c) = XSD.Helpers.textElement "simpleType" c
instance XSD.Helpers.XSDParseable SimpleType
    where {parseXML = parseSimpleType; renderXML = renderSimpleType}
newtype Facet = Facet {_content :: T.Text} deriving (Show, Eq)
parseFacet :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Facet
parseFacet el = XSD.Helpers.checkElement "facet" 0 el *> XSD.Helpers.Success (Facet (XSD.Helpers.nodeContentToText el))
renderFacet :: Facet -> Data.XML.Types.Element
renderFacet (Facet c) = XSD.Helpers.textElement "facet" c
instance XSD.Helpers.XSDParseable Facet
    where {parseXML = parseFacet; renderXML = renderFacet}
newtype Restriction
    = Restriction {_content :: T.Text}
    deriving (Show, Eq)
parseRestriction :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Restriction
parseRestriction el = XSD.Helpers.checkElement "restriction" 0 el *> XSD.Helpers.Success (Restriction (XSD.Helpers.nodeContentToText el))
renderRestriction :: Restriction -> Data.XML.Types.Element
renderRestriction (Restriction c) = XSD.Helpers.textElement "restriction" c
instance XSD.Helpers.XSDParseable Restriction
    where {parseXML = parseRestriction; renderXML = renderRestriction}
newtype List = List {_content :: T.Text} deriving (Show, Eq)
parseList :: Data.XML.Types.Element -> XSD.Helpers.Validation List
parseList el = XSD.Helpers.checkElement "list" 0 el *> XSD.Helpers.Success (List (XSD.Helpers.nodeContentToText el))
renderList :: List -> Data.XML.Types.Element
renderList (List c) = XSD.Helpers.textElement "list" c
instance XSD.Helpers.XSDParseable List
    where {parseXML = parseList; renderXML = renderList}
newtype Union = Union {_content :: T.Text} deriving (Show, Eq)
parseUnion :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Union
parseUnion el = XSD.Helpers.checkElement "union" 0 el *> XSD.Helpers.Success (Union (XSD.Helpers.nodeContentToText el))
renderUnion :: Union -> Data.XML.Types.Element
renderUnion (Union c) = XSD.Helpers.textElement "union" c
instance XSD.Helpers.XSDParseable Union
    where {parseXML = parseUnion; renderXML = renderUnion}
newtype MinExclusive
    = MinExclusive {_content :: T.Text}
    deriving (Show, Eq)
parseMinExclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MinExclusive
parseMinExclusive el = XSD.Helpers.checkElement "minExclusive" 0 el *> XSD.Helpers.Success (MinExclusive (XSD.Helpers.nodeContentToText el))
renderMinExclusive :: MinExclusive -> Data.XML.Types.Element
renderMinExclusive (MinExclusive c) = XSD.Helpers.textElement "minExclusive" c
instance XSD.Helpers.XSDParseable MinExclusive
    where {parseXML = parseMinExclusive;
           renderXML = renderMinExclusive}
newtype MinInclusive
    = MinInclusive {_content :: T.Text}
    deriving (Show, Eq)
parseMinInclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MinInclusive
parseMinInclusive el = XSD.Helpers.checkElement "minInclusive" 0 el *> XSD.Helpers.Success (MinInclusive (XSD.Helpers.nodeContentToText el))
renderMinInclusive :: MinInclusive -> Data.XML.Types.Element
renderMinInclusive (MinInclusive c) = XSD.Helpers.textElement "minInclusive" c
instance XSD.Helpers.XSDParseable MinInclusive
    where {parseXML = parseMinInclusive;
           renderXML = renderMinInclusive}
newtype MaxExclusive
    = MaxExclusive {_content :: T.Text}
    deriving (Show, Eq)
parseMaxExclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MaxExclusive
parseMaxExclusive el = XSD.Helpers.checkElement "maxExclusive" 0 el *> XSD.Helpers.Success (MaxExclusive (XSD.Helpers.nodeContentToText el))
renderMaxExclusive :: MaxExclusive -> Data.XML.Types.Element
renderMaxExclusive (MaxExclusive c) = XSD.Helpers.textElement "maxExclusive" c
instance XSD.Helpers.XSDParseable MaxExclusive
    where {parseXML = parseMaxExclusive;
           renderXML = renderMaxExclusive}
newtype MaxInclusive
    = MaxInclusive {_content :: T.Text}
    deriving (Show, Eq)
parseMaxInclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MaxInclusive
parseMaxInclusive el = XSD.Helpers.checkElement "maxInclusive" 0 el *> XSD.Helpers.Success (MaxInclusive (XSD.Helpers.nodeContentToText el))
renderMaxInclusive :: MaxInclusive -> Data.XML.Types.Element
renderMaxInclusive (MaxInclusive c) = XSD.Helpers.textElement "maxInclusive" c
instance XSD.Helpers.XSDParseable MaxInclusive
    where {parseXML = parseMaxInclusive;
           renderXML = renderMaxInclusive}
newtype TotalDigits
    = TotalDigits {_content :: T.Text}
    deriving (Show, Eq)
parseTotalDigits :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation TotalDigits
parseTotalDigits el = XSD.Helpers.checkElement "totalDigits" 0 el *> XSD.Helpers.Success (TotalDigits (XSD.Helpers.nodeContentToText el))
renderTotalDigits :: TotalDigits -> Data.XML.Types.Element
renderTotalDigits (TotalDigits c) = XSD.Helpers.textElement "totalDigits" c
instance XSD.Helpers.XSDParseable TotalDigits
    where {parseXML = parseTotalDigits; renderXML = renderTotalDigits}
newtype FractionDigits
    = FractionDigits {_content :: T.Text}
    deriving (Show, Eq)
parseFractionDigits :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation FractionDigits
parseFractionDigits el = XSD.Helpers.checkElement "fractionDigits" 0 el *> XSD.Helpers.Success (FractionDigits (XSD.Helpers.nodeContentToText el))
renderFractionDigits :: FractionDigits -> Data.XML.Types.Element
renderFractionDigits (FractionDigits c) = XSD.Helpers.textElement "fractionDigits" c
instance XSD.Helpers.XSDParseable FractionDigits
    where {parseXML = parseFractionDigits;
           renderXML = renderFractionDigits}
newtype Length = Length {_content :: T.Text} deriving (Show, Eq)
parseLength :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Length
parseLength el = XSD.Helpers.checkElement "length" 0 el *> XSD.Helpers.Success (Length (XSD.Helpers.nodeContentToText el))
renderLength :: Length -> Data.XML.Types.Element
renderLength (Length c) = XSD.Helpers.textElement "length" c
instance XSD.Helpers.XSDParseable Length
    where {parseXML = parseLength; renderXML = renderLength}
newtype MinLength
    = MinLength {_content :: T.Text}
    deriving (Show, Eq)
parseMinLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MinLength
parseMinLength el = XSD.Helpers.checkElement "minLength" 0 el *> XSD.Helpers.Success (MinLength (XSD.Helpers.nodeContentToText el))
renderMinLength :: MinLength -> Data.XML.Types.Element
renderMinLength (MinLength c) = XSD.Helpers.textElement "minLength" c
instance XSD.Helpers.XSDParseable MinLength
    where {parseXML = parseMinLength; renderXML = renderMinLength}
newtype MaxLength
    = MaxLength {_content :: T.Text}
    deriving (Show, Eq)
parseMaxLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MaxLength
parseMaxLength el = XSD.Helpers.checkElement "maxLength" 0 el *> XSD.Helpers.Success (MaxLength (XSD.Helpers.nodeContentToText el))
renderMaxLength :: MaxLength -> Data.XML.Types.Element
renderMaxLength (MaxLength c) = XSD.Helpers.textElement "maxLength" c
instance XSD.Helpers.XSDParseable MaxLength
    where {parseXML = parseMaxLength; renderXML = renderMaxLength}
newtype Enumeration
    = Enumeration {_content :: T.Text}
    deriving (Show, Eq)
parseEnumeration :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Enumeration
parseEnumeration el = XSD.Helpers.checkElement "enumeration" 0 el *> XSD.Helpers.Success (Enumeration (XSD.Helpers.nodeContentToText el))
renderEnumeration :: Enumeration -> Data.XML.Types.Element
renderEnumeration (Enumeration c) = XSD.Helpers.textElement "enumeration" c
instance XSD.Helpers.XSDParseable Enumeration
    where {parseXML = parseEnumeration; renderXML = renderEnumeration}
newtype WhiteSpace
    = WhiteSpace {_content :: T.Text}
    deriving (Show, Eq)
parseWhiteSpace :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation WhiteSpace
parseWhiteSpace el = XSD.Helpers.checkElement "whiteSpace" 0 el *> XSD.Helpers.Success (WhiteSpace (XSD.Helpers.nodeContentToText el))
renderWhiteSpace :: WhiteSpace -> Data.XML.Types.Element
renderWhiteSpace (WhiteSpace c) = XSD.Helpers.textElement "whiteSpace" c
instance XSD.Helpers.XSDParseable WhiteSpace
    where {parseXML = parseWhiteSpace; renderXML = renderWhiteSpace}
newtype Pattern = Pattern {_content :: T.Text} deriving (Show, Eq)
parsePattern :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Pattern
parsePattern el = XSD.Helpers.checkElement "pattern" 0 el *> XSD.Helpers.Success (Pattern (XSD.Helpers.nodeContentToText el))
renderPattern :: Pattern -> Data.XML.Types.Element
renderPattern (Pattern c) = XSD.Helpers.textElement "pattern" c
instance XSD.Helpers.XSDParseable Pattern
    where {parseXML = parsePattern; renderXML = renderPattern}
newtype Assertion
    = Assertion {_content :: T.Text}
    deriving (Show, Eq)
parseAssertion :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Assertion
parseAssertion el = XSD.Helpers.checkElement "assertion" 0 el *> XSD.Helpers.Success (Assertion (XSD.Helpers.nodeContentToText el))
renderAssertion :: Assertion -> Data.XML.Types.Element
renderAssertion (Assertion c) = XSD.Helpers.textElement "assertion" c
instance XSD.Helpers.XSDParseable Assertion
    where {parseXML = parseAssertion; renderXML = renderAssertion}
newtype ExplicitTimezone
    = ExplicitTimezone {_content :: T.Text}
    deriving (Show, Eq)
parseExplicitTimezone :: Data.XML.Types.Element ->
                         XSD.Helpers.Validation ExplicitTimezone
parseExplicitTimezone el = XSD.Helpers.checkElement "explicitTimezone" 0 el *> XSD.Helpers.Success (ExplicitTimezone (XSD.Helpers.nodeContentToText el))
renderExplicitTimezone :: ExplicitTimezone ->
                          Data.XML.Types.Element
renderExplicitTimezone (ExplicitTimezone c) = XSD.Helpers.textElement "explicitTimezone" c
instance XSD.Helpers.XSDParseable ExplicitTimezone
    where {parseXML = parseExplicitTimezone;
           renderXML = renderExplicitTimezone}
data Root
    = RootSchema Schema
    | RootAnyAttribute AnyAttribute
    | RootComplexContent ComplexContent
    | RootOpenContent OpenContent
    | RootDefaultOpenContent DefaultOpenContent
    | RootSimpleContent SimpleContent
    | RootComplexType ComplexType
    | RootElement Element
    | RootAll All
    | RootChoice Choice
    | RootSequence Sequence
    | RootGroup Group
    | RootAny Any
    | RootAttribute Attribute
    | RootAttributeGroup AttributeGroup
    | RootInclude Include
    | RootRedefine Redefine
    | RootOverride Override
    | RootImport Import
    | RootSelector Selector
    | RootField Field
    | RootUnique Unique
    | RootKey Key
    | RootKeyref Keyref
    | RootNotation Notation
    | RootAppinfo Appinfo
    | RootDocumentation Documentation
    | RootAnnotation Annotation
    | RootSimpleType SimpleType
    | RootFacet Facet
    | RootRestriction Restriction
    | RootList List
    | RootUnion Union
    | RootMinExclusive MinExclusive
    | RootMinInclusive MinInclusive
    | RootMaxExclusive MaxExclusive
    | RootMaxInclusive MaxInclusive
    | RootTotalDigits TotalDigits
    | RootFractionDigits FractionDigits
    | RootLength Length
    | RootMinLength MinLength
    | RootMaxLength MaxLength
    | RootEnumeration Enumeration
    | RootWhiteSpace WhiteSpace
    | RootPattern Pattern
    | RootAssertion Assertion
    | RootExplicitTimezone ExplicitTimezone
    deriving (Show, Eq)
parseRoot :: Data.XML.Types.Element -> XSD.Helpers.Validation Root
parseRoot el = case XSD.Helpers.localName el of
               {"schema" -> RootSchema `fmap` parseSchema el;
                "anyAttribute" -> RootAnyAttribute `fmap` parseAnyAttribute el;
                "complexContent" -> RootComplexContent `fmap` parseComplexContent el;
                "openContent" -> RootOpenContent `fmap` parseOpenContent el;
                "defaultOpenContent" -> RootDefaultOpenContent `fmap` parseDefaultOpenContent el;
                "simpleContent" -> RootSimpleContent `fmap` parseSimpleContent el;
                "complexType" -> RootComplexType `fmap` parseComplexType el;
                "element" -> RootElement `fmap` parseElement el;
                "all" -> RootAll `fmap` parseAll el;
                "choice" -> RootChoice `fmap` parseChoice el;
                "sequence" -> RootSequence `fmap` parseSequence el;
                "group" -> RootGroup `fmap` parseGroup el;
                "any" -> RootAny `fmap` parseAny el;
                "attribute" -> RootAttribute `fmap` parseAttribute el;
                "attributeGroup" -> RootAttributeGroup `fmap` parseAttributeGroup el;
                "include" -> RootInclude `fmap` parseInclude el;
                "redefine" -> RootRedefine `fmap` parseRedefine el;
                "override" -> RootOverride `fmap` parseOverride el;
                "import" -> RootImport `fmap` parseImport el;
                "selector" -> RootSelector `fmap` parseSelector el;
                "field" -> RootField `fmap` parseField el;
                "unique" -> RootUnique `fmap` parseUnique el;
                "key" -> RootKey `fmap` parseKey el;
                "keyref" -> RootKeyref `fmap` parseKeyref el;
                "notation" -> RootNotation `fmap` parseNotation el;
                "appinfo" -> RootAppinfo `fmap` parseAppinfo el;
                "documentation" -> RootDocumentation `fmap` parseDocumentation el;
                "annotation" -> RootAnnotation `fmap` parseAnnotation el;
                "simpleType" -> RootSimpleType `fmap` parseSimpleType el;
                "facet" -> RootFacet `fmap` parseFacet el;
                "restriction" -> RootRestriction `fmap` parseRestriction el;
                "list" -> RootList `fmap` parseList el;
                "union" -> RootUnion `fmap` parseUnion el;
                "minExclusive" -> RootMinExclusive `fmap` parseMinExclusive el;
                "minInclusive" -> RootMinInclusive `fmap` parseMinInclusive el;
                "maxExclusive" -> RootMaxExclusive `fmap` parseMaxExclusive el;
                "maxInclusive" -> RootMaxInclusive `fmap` parseMaxInclusive el;
                "totalDigits" -> RootTotalDigits `fmap` parseTotalDigits el;
                "fractionDigits" -> RootFractionDigits `fmap` parseFractionDigits el;
                "length" -> RootLength `fmap` parseLength el;
                "minLength" -> RootMinLength `fmap` parseMinLength el;
                "maxLength" -> RootMaxLength `fmap` parseMaxLength el;
                "enumeration" -> RootEnumeration `fmap` parseEnumeration el;
                "whiteSpace" -> RootWhiteSpace `fmap` parseWhiteSpace el;
                "pattern" -> RootPattern `fmap` parsePattern el;
                "assertion" -> RootAssertion `fmap` parseAssertion el;
                "explicitTimezone" -> RootExplicitTimezone `fmap` parseExplicitTimezone el;
                _ -> XSD.Helpers.vError ("Expected one of [\"schema\",\"anyAttribute\",\"complexContent\",\"openContent\",\"defaultOpenContent\",\"simpleContent\",\"complexType\",\"element\",\"all\",\"choice\",\"sequence\",\"group\",\"any\",\"attribute\",\"attributeGroup\",\"include\",\"redefine\",\"override\",\"import\",\"selector\",\"field\",\"unique\",\"key\",\"keyref\",\"notation\",\"appinfo\",\"documentation\",\"annotation\",\"simpleType\",\"facet\",\"restriction\",\"list\",\"union\",\"minExclusive\",\"minInclusive\",\"maxExclusive\",\"maxInclusive\",\"totalDigits\",\"fractionDigits\",\"length\",\"minLength\",\"maxLength\",\"enumeration\",\"whiteSpace\",\"pattern\",\"assertion\",\"explicitTimezone\"] but got <" ++ (T.unpack (XSD.Helpers.localName el) ++ ">"))}
renderRoot :: Root -> Data.XML.Types.Element
renderRoot (RootSchema x) = renderSchema x
renderRoot (RootAnyAttribute x) = renderAnyAttribute x
renderRoot (RootComplexContent x) = renderComplexContent x
renderRoot (RootOpenContent x) = renderOpenContent x
renderRoot (RootDefaultOpenContent x) = renderDefaultOpenContent x
renderRoot (RootSimpleContent x) = renderSimpleContent x
renderRoot (RootComplexType x) = renderComplexType x
renderRoot (RootElement x) = renderElement x
renderRoot (RootAll x) = renderAll x
renderRoot (RootChoice x) = renderChoice x
renderRoot (RootSequence x) = renderSequence x
renderRoot (RootGroup x) = renderGroup x
renderRoot (RootAny x) = renderAny x
renderRoot (RootAttribute x) = renderAttribute x
renderRoot (RootAttributeGroup x) = renderAttributeGroup x
renderRoot (RootInclude x) = renderInclude x
renderRoot (RootRedefine x) = renderRedefine x
renderRoot (RootOverride x) = renderOverride x
renderRoot (RootImport x) = renderImport x
renderRoot (RootSelector x) = renderSelector x
renderRoot (RootField x) = renderField x
renderRoot (RootUnique x) = renderUnique x
renderRoot (RootKey x) = renderKey x
renderRoot (RootKeyref x) = renderKeyref x
renderRoot (RootNotation x) = renderNotation x
renderRoot (RootAppinfo x) = renderAppinfo x
renderRoot (RootDocumentation x) = renderDocumentation x
renderRoot (RootAnnotation x) = renderAnnotation x
renderRoot (RootSimpleType x) = renderSimpleType x
renderRoot (RootFacet x) = renderFacet x
renderRoot (RootRestriction x) = renderRestriction x
renderRoot (RootList x) = renderList x
renderRoot (RootUnion x) = renderUnion x
renderRoot (RootMinExclusive x) = renderMinExclusive x
renderRoot (RootMinInclusive x) = renderMinInclusive x
renderRoot (RootMaxExclusive x) = renderMaxExclusive x
renderRoot (RootMaxInclusive x) = renderMaxInclusive x
renderRoot (RootTotalDigits x) = renderTotalDigits x
renderRoot (RootFractionDigits x) = renderFractionDigits x
renderRoot (RootLength x) = renderLength x
renderRoot (RootMinLength x) = renderMinLength x
renderRoot (RootMaxLength x) = renderMaxLength x
renderRoot (RootEnumeration x) = renderEnumeration x
renderRoot (RootWhiteSpace x) = renderWhiteSpace x
renderRoot (RootPattern x) = renderPattern x
renderRoot (RootAssertion x) = renderAssertion x
renderRoot (RootExplicitTimezone x) = renderExplicitTimezone x
instance XSD.Helpers.XSDParseable Root
    where {parseXML = parseRoot; renderXML = renderRoot}