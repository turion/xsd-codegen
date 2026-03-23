{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module XSD.GeneratedXSDSchema where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Attribute
    = Attribute {attributeName :: T.Text,
                 attributeType :: (Maybe T.Text),
                 attributeUse :: (Maybe T.Text)}
    deriving (Show, Eq)
parseAttribute :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Attribute
parseAttribute el = XSD.Helpers.parseSequenceChildren "attribute" el (((Attribute <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "use" el))
renderAttribute :: Attribute -> Data.XML.Types.Element
renderAttribute v = XSD.Helpers.wrapElementAttrs "attribute" (concat [[XSD.Helpers.mkAttr "name" (attributeName v)],
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (attributeType v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "use" x]) (attributeUse v)]) []
instance XSD.Helpers.XSDParseable Attribute
    where {parseXML = parseAttribute; renderXML = renderAttribute}
data Sequence
    = Sequence {sequenceElements :: [Element]}
    deriving (Show, Eq)
parseSequence :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Sequence
parseSequence el = XSD.Helpers.parseSequenceChildren "sequence" el (Sequence <$> XSD.Helpers.seqOptionalListComplex "element" parseElement)
renderSequence :: Sequence -> Data.XML.Types.Element
renderSequence v = XSD.Helpers.wrapElement "sequence" (concat [map renderElement (sequenceElements v)])
instance XSD.Helpers.XSDParseable Sequence
    where {parseXML = parseSequence; renderXML = renderSequence}
data ComplexType
    = ComplexType {complexTypeName :: (Maybe T.Text),
                   complexTypeAttributes :: [Attribute],
                   complexTypeSequence :: (Maybe Sequence)}
    deriving (Show, Eq)
parseComplexType :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation ComplexType
parseComplexType el = XSD.Helpers.parseSequenceChildren "complexType" el (((ComplexType <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalListComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalComplex "sequence" parseSequence)
renderComplexType :: ComplexType -> Data.XML.Types.Element
renderComplexType v = XSD.Helpers.wrapElementAttrs "complexType" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (complexTypeName v)]) (concat [map renderAttribute (complexTypeAttributes v),
                                                                                                                                                        maybe [] (\x -> [renderSequence x]) (complexTypeSequence v)])
instance XSD.Helpers.XSDParseable ComplexType
    where {parseXML = parseComplexType; renderXML = renderComplexType}
data Element
    = Element {elementName :: T.Text,
               elementType :: (Maybe T.Text),
               elementMinOccurs :: (Maybe Int),
               elementMaxOccurs :: (Maybe T.Text),
               elementNillable :: (Maybe Bool),
               elementAbstract :: (Maybe Bool),
               elementSubstitutionGroup :: (Maybe T.Text),
               elementDefault :: (Maybe T.Text),
               elementFixed :: (Maybe T.Text),
               elementComplexType :: (Maybe ComplexType)}
    deriving (Show, Eq)
parseElement :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Element
parseElement el = XSD.Helpers.parseSequenceChildren "element" el ((((((((((Element <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "minOccurs" XSD.Helpers.parseXsInt el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "nillable" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "abstract" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "substitutionGroup" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "default" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "fixed" el)) <*> XSD.Helpers.seqOptionalComplex "complexType" parseComplexType)
renderElement :: Element -> Data.XML.Types.Element
renderElement v = XSD.Helpers.wrapElementAttrs "element" (concat [[XSD.Helpers.mkAttr "name" (elementName v)],
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (elementType v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" (XSD.Helpers.renderXsInt x)]) (elementMinOccurs v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (elementMaxOccurs v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "nillable" (XSD.Helpers.renderXsBool x)]) (elementNillable v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "abstract" (XSD.Helpers.renderXsBool x)]) (elementAbstract v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "substitutionGroup" x]) (elementSubstitutionGroup v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "default" x]) (elementDefault v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" x]) (elementFixed v)]) (concat [maybe [] (\x -> [renderComplexType x]) (elementComplexType v)])
instance XSD.Helpers.XSDParseable Element
    where {parseXML = parseElement; renderXML = renderElement}
data MinLength
    = MinLength {minLengthValue :: Int}
    deriving (Show, Eq)
parseMinLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MinLength
parseMinLength el = XSD.Helpers.parseSequenceChildren "minLength" el (MinLength <$> XSD.Helpers.seqLift (XSD.Helpers.getAttrAs "value" XSD.Helpers.parseXsInt el))
renderMinLength :: MinLength -> Data.XML.Types.Element
renderMinLength v = XSD.Helpers.wrapElementAttrs "minLength" [XSD.Helpers.mkAttr "value" (XSD.Helpers.renderXsInt (minLengthValue v))] []
instance XSD.Helpers.XSDParseable MinLength
    where {parseXML = parseMinLength; renderXML = renderMinLength}
data MaxLength
    = MaxLength {maxLengthValue :: Int}
    deriving (Show, Eq)
parseMaxLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MaxLength
parseMaxLength el = XSD.Helpers.parseSequenceChildren "maxLength" el (MaxLength <$> XSD.Helpers.seqLift (XSD.Helpers.getAttrAs "value" XSD.Helpers.parseXsInt el))
renderMaxLength :: MaxLength -> Data.XML.Types.Element
renderMaxLength v = XSD.Helpers.wrapElementAttrs "maxLength" [XSD.Helpers.mkAttr "value" (XSD.Helpers.renderXsInt (maxLengthValue v))] []
instance XSD.Helpers.XSDParseable MaxLength
    where {parseXML = parseMaxLength; renderXML = renderMaxLength}
data Pattern = Pattern {patternValue :: T.Text} deriving (Show, Eq)
parsePattern :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Pattern
parsePattern el = XSD.Helpers.parseSequenceChildren "pattern" el (Pattern <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el))
renderPattern :: Pattern -> Data.XML.Types.Element
renderPattern v = XSD.Helpers.wrapElementAttrs "pattern" [XSD.Helpers.mkAttr "value" (patternValue v)] []
instance XSD.Helpers.XSDParseable Pattern
    where {parseXML = parsePattern; renderXML = renderPattern}
data Enumeration
    = Enumeration {enumerationValue :: T.Text}
    deriving (Show, Eq)
parseEnumeration :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Enumeration
parseEnumeration el = XSD.Helpers.parseSequenceChildren "enumeration" el (Enumeration <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el))
renderEnumeration :: Enumeration -> Data.XML.Types.Element
renderEnumeration v = XSD.Helpers.wrapElementAttrs "enumeration" [XSD.Helpers.mkAttr "value" (enumerationValue v)] []
instance XSD.Helpers.XSDParseable Enumeration
    where {parseXML = parseEnumeration; renderXML = renderEnumeration}
data Restriction
    = Restriction {restrictionBase :: T.Text,
                   restrictionMinLength :: (Maybe MinLength),
                   restrictionMaxLength :: (Maybe MaxLength),
                   restrictionPattern :: (Maybe Pattern),
                   restrictionEnumerations :: [Enumeration]}
    deriving (Show, Eq)
parseRestriction :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Restriction
parseRestriction el = XSD.Helpers.parseSequenceChildren "restriction" el (((((Restriction <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "base" el)) <*> XSD.Helpers.seqOptionalComplex "minLength" parseMinLength) <*> XSD.Helpers.seqOptionalComplex "maxLength" parseMaxLength) <*> XSD.Helpers.seqOptionalComplex "pattern" parsePattern) <*> XSD.Helpers.seqOptionalListComplex "enumeration" parseEnumeration)
renderRestriction :: Restriction -> Data.XML.Types.Element
renderRestriction v = XSD.Helpers.wrapElementAttrs "restriction" [XSD.Helpers.mkAttr "base" (restrictionBase v)] (concat [maybe [] (\x -> [renderMinLength x]) (restrictionMinLength v),
                                                                                                                          maybe [] (\x -> [renderMaxLength x]) (restrictionMaxLength v),
                                                                                                                          maybe [] (\x -> [renderPattern x]) (restrictionPattern v),
                                                                                                                          map renderEnumeration (restrictionEnumerations v)])
instance XSD.Helpers.XSDParseable Restriction
    where {parseXML = parseRestriction; renderXML = renderRestriction}
data SimpleType
    = SimpleType {simpleTypeName :: (Maybe T.Text),
                  simpleTypeRestriction :: (Maybe Restriction)}
    deriving (Show, Eq)
parseSimpleType :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation SimpleType
parseSimpleType el = XSD.Helpers.parseSequenceChildren "simpleType" el ((SimpleType <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalComplex "restriction" parseRestriction)
renderSimpleType :: SimpleType -> Data.XML.Types.Element
renderSimpleType v = XSD.Helpers.wrapElementAttrs "simpleType" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (simpleTypeName v)]) (concat [maybe [] (\x -> [renderRestriction x]) (simpleTypeRestriction v)])
instance XSD.Helpers.XSDParseable SimpleType
    where {parseXML = parseSimpleType; renderXML = renderSimpleType}
data Schema
    = Schema {schemaTargetNamespace :: (Maybe T.Text),
              schemaElements :: [Element],
              schemaSimpleTypes :: [SimpleType],
              schemaComplexTypes :: [ComplexType]}
    deriving (Show, Eq)
parseSchema :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Schema
parseSchema el = XSD.Helpers.parseSequenceChildren "schema" el ((((Schema <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqOptionalListComplex "element" parseElement) <*> XSD.Helpers.seqOptionalListComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalListComplex "complexType" parseComplexType)
renderSchema :: Schema -> Data.XML.Types.Element
renderSchema v = XSD.Helpers.wrapElementAttrs "schema" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "targetNamespace" x]) (schemaTargetNamespace v)]) (concat [map renderElement (schemaElements v),
                                                                                                                                                               map renderSimpleType (schemaSimpleTypes v),
                                                                                                                                                               map renderComplexType (schemaComplexTypes v)])
instance XSD.Helpers.XSDParseable Schema
    where {parseXML = parseSchema; renderXML = renderSchema}