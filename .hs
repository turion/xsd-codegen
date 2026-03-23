{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Main where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Sequence
    = Sequence {sequenceElement :: [Element]}
    deriving (Show, Eq)
parseSequence :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Sequence
parseSequence el = XSD.Helpers.parseSequenceChildren "sequence" el (Sequence <$> XSD.Helpers.seqOptionalListComplex "element" parseElement)
renderSequence :: Sequence -> Data.XML.Types.Element
renderSequence v = XSD.Helpers.wrapElement "sequence" (concat [map renderElement (sequenceElement v)])
instance XSD.Helpers.XSDParseable Sequence
    where {parseXML = parseSequence; renderXML = renderSequence}
data ComplexType
    = ComplexType {complexTypeName :: (Maybe T.Text),
                   complexTypeSequence :: (Maybe Sequence)}
    deriving (Show, Eq)
parseComplexType :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation ComplexType
parseComplexType el = XSD.Helpers.parseSequenceChildren "complexType" el ((ComplexType <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalComplex "sequence" parseSequence)
renderComplexType :: ComplexType -> Data.XML.Types.Element
renderComplexType v = XSD.Helpers.wrapElementAttrs "complexType" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (complexTypeName v)]) (concat [maybe [] (\x -> [renderSequence x]) (complexTypeSequence v)])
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
parseElement el = XSD.Helpers.parseSequenceChildren "element" el ((((((((((Element <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "nillable" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "abstract" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "substitutionGroup" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "default" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "fixed" el)) <*> XSD.Helpers.seqOptionalComplex "complexType" parseComplexType)
renderElement :: Element -> Data.XML.Types.Element
renderElement v = XSD.Helpers.wrapElementAttrs "element" (concat [[XSD.Helpers.mkAttr "name" (elementName v)],
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (elementType v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (elementMinOccurs v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (elementMaxOccurs v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "nillable" x]) (elementNillable v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "abstract" x]) (elementAbstract v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "substitutionGroup" x]) (elementSubstitutionGroup v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "default" x]) (elementDefault v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" x]) (elementFixed v)]) (concat [maybe [] (\x -> [renderComplexType x]) (elementComplexType v)])
instance XSD.Helpers.XSDParseable Element
    where {parseXML = parseElement; renderXML = renderElement}
data Restriction
    = Restriction {restrictionBase :: T.Text,
                   restrictionMinLength :: (Maybe T.Text),
                   restrictionMaxLength :: (Maybe T.Text),
                   restrictionPattern :: (Maybe T.Text),
                   restrictionEnumeration :: [T.Text]}
    deriving (Show, Eq)
parseRestriction :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Restriction
parseRestriction el = XSD.Helpers.parseSequenceChildren "restriction" el (((((Restriction <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "base" el)) <*> XSD.Helpers.seqOptional "minLength" Just) <*> XSD.Helpers.seqOptional "maxLength" Just) <*> XSD.Helpers.seqOptional "pattern" Just) <*> XSD.Helpers.seqOptionalList "enumeration" Just)
renderRestriction :: Restriction -> Data.XML.Types.Element
renderRestriction v = XSD.Helpers.wrapElementAttrs "restriction" [XSD.Helpers.mkAttr "base" (restrictionBase v)] (concat [maybe [] (\x -> [XSD.Helpers.textElement "minLength" x]) (restrictionMinLength v),
                                                                                                                          maybe [] (\x -> [XSD.Helpers.textElement "maxLength" x]) (restrictionMaxLength v),
                                                                                                                          maybe [] (\x -> [XSD.Helpers.textElement "pattern" x]) (restrictionPattern v),
                                                                                                                          map (\x -> XSD.Helpers.textElement "enumeration" x) (restrictionEnumeration v)])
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
              schemaElement :: [Element],
              schemaSimpleType :: [SimpleType],
              schemaComplexType :: [ComplexType]}
    deriving (Show, Eq)
parseSchema :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Schema
parseSchema el = XSD.Helpers.parseSequenceChildren "schema" el ((((Schema <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqOptionalListComplex "element" parseElement) <*> XSD.Helpers.seqOptionalListComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalListComplex "complexType" parseComplexType)
renderSchema :: Schema -> Data.XML.Types.Element
renderSchema v = XSD.Helpers.wrapElementAttrs "schema" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "targetNamespace" x]) (schemaTargetNamespace v)]) (concat [map renderElement (schemaElement v),
                                                                                                                                                               map renderSimpleType (schemaSimpleType v),
                                                                                                                                                               map renderComplexType (schemaComplexType v)])
instance XSD.Helpers.XSDParseable Schema
    where {parseXML = parseSchema; renderXML = renderSchema}