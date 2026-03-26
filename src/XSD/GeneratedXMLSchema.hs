{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module XSD.GeneratedXMLSchema where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Appinfo = Appinfo {} deriving (Show, Eq)
parseAppinfo :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Appinfo
parseAppinfo el = XSD.Helpers.parseSequenceChildren "appinfo" el (pure Appinfo)
renderAppinfo :: Appinfo -> Data.XML.Types.Element
renderAppinfo _v = XSD.Helpers.wrapElement "appinfo" []
instance XSD.Helpers.XSDParseable Appinfo
    where {parseXML = parseAppinfo; renderXML = renderAppinfo}
data Documentation = Documentation {} deriving (Show, Eq)
parseDocumentation :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation Documentation
parseDocumentation el = XSD.Helpers.parseSequenceChildren "documentation" el (pure Documentation)
renderDocumentation :: Documentation -> Data.XML.Types.Element
renderDocumentation _v = XSD.Helpers.wrapElement "documentation" []
instance XSD.Helpers.XSDParseable Documentation
    where {parseXML = parseDocumentation;
           renderXML = renderDocumentation}
data Annotation
    = Annotation {annotationId :: (Maybe T.Text),
                  annotationAppinfo :: (Maybe Appinfo),
                  annotationDocumentation :: (Maybe Documentation)}
    deriving (Show, Eq)
parseAnnotation :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation Annotation
parseAnnotation el = XSD.Helpers.parseSequenceChildren "annotation" el (((Annotation <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqOptionalComplex "appinfo" parseAppinfo) <*> XSD.Helpers.seqOptionalComplex "documentation" parseDocumentation)
renderAnnotation :: Annotation -> Data.XML.Types.Element
renderAnnotation v = XSD.Helpers.wrapElementAttrs "annotation" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (annotationId v)]) (concat [maybe [] (\x -> [renderAppinfo x]) (annotationAppinfo v),
                                                                                                                                                 maybe [] (\x -> [renderDocumentation x]) (annotationDocumentation v)])
instance XSD.Helpers.XSDParseable Annotation
    where {parseXML = parseAnnotation; renderXML = renderAnnotation}
data Include
    = Include {includeId :: (Maybe T.Text),
               includeSchemaLocation :: T.Text,
               includeAnnotation :: Annotation}
    deriving (Show, Eq)
parseInclude :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Include
parseInclude el = XSD.Helpers.parseSequenceChildren "include" el (((Include <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderInclude :: Include -> Data.XML.Types.Element
renderInclude v = XSD.Helpers.wrapElementAttrs "include" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (includeId v),
                                                                  [XSD.Helpers.mkAttr "schemaLocation" (includeSchemaLocation v)]]) [renderAnnotation (includeAnnotation v)]
instance XSD.Helpers.XSDParseable Include
    where {parseXML = parseInclude; renderXML = renderInclude}
data Import
    = Import {importId :: (Maybe T.Text),
              importNamespace :: (Maybe T.Text),
              importSchemaLocation :: (Maybe T.Text),
              importAnnotation :: Annotation}
    deriving (Show, Eq)
parseImport :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Import
parseImport el = XSD.Helpers.parseSequenceChildren "import" el ((((Import <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "namespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "schemaLocation" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderImport :: Import -> Data.XML.Types.Element
renderImport v = XSD.Helpers.wrapElementAttrs "import" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (importId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "namespace" x]) (importNamespace v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "schemaLocation" x]) (importSchemaLocation v)]) [renderAnnotation (importAnnotation v)]
instance XSD.Helpers.XSDParseable Import
    where {parseXML = parseImport; renderXML = renderImport}
data Restriction
    = Restriction {restrictionId :: (Maybe T.Text),
                   restrictionBase :: (Maybe T.Text),
                   restrictionSimpleType :: (Maybe T.Text),
                   restrictionFacet :: (Maybe T.Text)}
    deriving (Show, Eq)
parseRestriction :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Restriction
parseRestriction el = XSD.Helpers.parseSequenceChildren "restriction" el ((((Restriction <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "base" el)) <*> XSD.Helpers.seqOptional "simpleType" Just) <*> XSD.Helpers.seqOptional "facet" Just)
renderRestriction :: Restriction -> Data.XML.Types.Element
renderRestriction v = XSD.Helpers.wrapElementAttrs "restriction" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (restrictionId v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "base" x]) (restrictionBase v)]) (concat [maybe [] (\x -> [XSD.Helpers.textElement "simpleType" x]) (restrictionSimpleType v),
                                                                                                                                                        maybe [] (\x -> [XSD.Helpers.textElement "facet" x]) (restrictionFacet v)])
instance XSD.Helpers.XSDParseable Restriction
    where {parseXML = parseRestriction; renderXML = renderRestriction}
data List
    = List {listId :: (Maybe T.Text),
            listItemType :: (Maybe T.Text),
            listSimpleType :: (Maybe T.Text)}
    deriving (Show, Eq)
parseList :: Data.XML.Types.Element -> XSD.Helpers.Validation List
parseList el = XSD.Helpers.parseSequenceChildren "list" el (((List <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "itemType" el)) <*> XSD.Helpers.seqOptional "simpleType" Just)
renderList :: List -> Data.XML.Types.Element
renderList v = XSD.Helpers.wrapElementAttrs "list" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (listId v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "itemType" x]) (listItemType v)]) (concat [maybe [] (\x -> [XSD.Helpers.textElement "simpleType" x]) (listSimpleType v)])
instance XSD.Helpers.XSDParseable List
    where {parseXML = parseList; renderXML = renderList}
data Union
    = Union {unionId :: (Maybe T.Text),
             unionMemberTypes :: (Maybe T.Text),
             unionSimpleTypes :: [T.Text]}
    deriving (Show, Eq)
parseUnion :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Union
parseUnion el = XSD.Helpers.parseSequenceChildren "union" el (((Union <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "memberTypes" el)) <*> XSD.Helpers.seqOptionalList "simpleType" Just)
renderUnion :: Union -> Data.XML.Types.Element
renderUnion v = XSD.Helpers.wrapElementAttrs "union" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (unionId v),
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "memberTypes" x]) (unionMemberTypes v)]) (concat [map (\x -> XSD.Helpers.textElement "simpleType" x) (unionSimpleTypes v)])
instance XSD.Helpers.XSDParseable Union
    where {parseXML = parseUnion; renderXML = renderUnion}
data SimpleType
    = SimpleType {simpleTypeName :: T.Text,
                  simpleTypeAnnotation :: Annotation,
                  simpleTypeRestriction :: (Maybe Restriction),
                  simpleTypeList :: (Maybe List),
                  simpleTypeUnion :: (Maybe Union)}
    deriving (Show, Eq)
parseSimpleType :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation SimpleType
parseSimpleType el = XSD.Helpers.parseSequenceChildren "simpleType" el (((((SimpleType <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "restriction" parseRestriction) <*> XSD.Helpers.seqOptionalComplex "list" parseList) <*> XSD.Helpers.seqOptionalComplex "union" parseUnion)
renderSimpleType :: SimpleType -> Data.XML.Types.Element
renderSimpleType v = XSD.Helpers.wrapElementAttrs "simpleType" [XSD.Helpers.mkAttr "name" (simpleTypeName v)] (concat [[renderAnnotation (simpleTypeAnnotation v)],
                                                                                                                       maybe [] (\x -> [renderRestriction x]) (simpleTypeRestriction v),
                                                                                                                       maybe [] (\x -> [renderList x]) (simpleTypeList v),
                                                                                                                       maybe [] (\x -> [renderUnion x]) (simpleTypeUnion v)])
instance XSD.Helpers.XSDParseable SimpleType
    where {parseXML = parseSimpleType; renderXML = renderSimpleType}
data Attribute
    = Attribute {attributeId :: (Maybe T.Text),
                 attributeType :: (Maybe T.Text),
                 attributeUse :: (Maybe T.Text),
                 attributeDefault :: (Maybe T.Text),
                 attributeFixed :: (Maybe T.Text),
                 attributeForm :: (Maybe T.Text),
                 attributeTargetNamespace :: (Maybe T.Text),
                 attributeInheritable :: (Maybe Bool),
                 attributeName :: (Maybe T.Text),
                 attributeRef :: (Maybe T.Text),
                 attributeSimpleType :: (Maybe SimpleType)}
    deriving (Show, Eq)
parseAttribute :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Attribute
parseAttribute el = XSD.Helpers.parseSequenceChildren "attribute" el (((((((((((Attribute <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "use" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "default" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "fixed" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "form" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "inheritable" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType)
renderAttribute :: Attribute -> Data.XML.Types.Element
renderAttribute v = XSD.Helpers.wrapElementAttrs "attribute" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (attributeId v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (attributeType v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "use" x]) (attributeUse v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "default" x]) (attributeDefault v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" x]) (attributeFixed v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "form" x]) (attributeForm v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "targetNamespace" x]) (attributeTargetNamespace v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "inheritable" (XSD.Helpers.renderXsBool x)]) (attributeInheritable v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (attributeName v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (attributeRef v)]) (concat [maybe [] (\x -> [renderSimpleType x]) (attributeSimpleType v)])
instance XSD.Helpers.XSDParseable Attribute
    where {parseXML = parseAttribute; renderXML = renderAttribute}
data AttributeGroup
    = AttributeGroup {attributeGroupRef :: T.Text,
                      attributeGroupName :: (Maybe T.Text),
                      attributeGroupAnnotation :: Annotation}
    deriving (Show, Eq)
parseAttributeGroup :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation AttributeGroup
parseAttributeGroup el = XSD.Helpers.parseSequenceChildren "attributeGroup" el (((AttributeGroup <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderAttributeGroup :: AttributeGroup -> Data.XML.Types.Element
renderAttributeGroup v = XSD.Helpers.wrapElementAttrs "attributeGroup" (concat [[XSD.Helpers.mkAttr "ref" (attributeGroupRef v)],
                                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (attributeGroupName v)]) [renderAnnotation (attributeGroupAnnotation v)]
instance XSD.Helpers.XSDParseable AttributeGroup
    where {parseXML = parseAttributeGroup;
           renderXML = renderAttributeGroup}
data AnyAttribute
    = AnyAttribute {anyAttributeId :: (Maybe T.Text),
                    anyAttributeNamespace :: (Maybe T.Text),
                    anyAttributeNotNamespace :: (Maybe T.Text),
                    anyAttributeProcessContents :: (Maybe T.Text),
                    anyAttributeNotQName :: (Maybe T.Text),
                    anyAttributeAnnotation :: Annotation}
    deriving (Show, Eq)
parseAnyAttribute :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation AnyAttribute
parseAnyAttribute el = XSD.Helpers.parseSequenceChildren "anyAttribute" el ((((((AnyAttribute <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "namespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "processContents" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notQName" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderAnyAttribute :: AnyAttribute -> Data.XML.Types.Element
renderAnyAttribute v = XSD.Helpers.wrapElementAttrs "anyAttribute" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (anyAttributeId v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "namespace" x]) (anyAttributeNamespace v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "notNamespace" x]) (anyAttributeNotNamespace v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "processContents" x]) (anyAttributeProcessContents v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "notQName" x]) (anyAttributeNotQName v)]) [renderAnnotation (anyAttributeAnnotation v)]
instance XSD.Helpers.XSDParseable AnyAttribute
    where {parseXML = parseAnyAttribute;
           renderXML = renderAnyAttribute}
data Assert
    = Assert {assertId :: (Maybe T.Text),
              assertTest :: (Maybe T.Text),
              assertXpathDefaultNamespace :: (Maybe T.Text),
              assertAnnotation :: Annotation}
    deriving (Show, Eq)
parseAssert :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Assert
parseAssert el = XSD.Helpers.parseSequenceChildren "assert" el ((((Assert <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "test" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderAssert :: Assert -> Data.XML.Types.Element
renderAssert v = XSD.Helpers.wrapElementAttrs "assert" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (assertId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "test" x]) (assertTest v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (assertXpathDefaultNamespace v)]) [renderAnnotation (assertAnnotation v)]
instance XSD.Helpers.XSDParseable Assert
    where {parseXML = parseAssert; renderXML = renderAssert}
data Extension
    = Extension {extensionAnnotation :: Annotation,
                 extensionAttribute :: (Maybe Attribute),
                 extensionAttributeGroup :: (Maybe AttributeGroup),
                 extensionAnyAttribute :: AnyAttribute,
                 extensionAsserts :: [Assert]}
    deriving (Show, Eq)
parseExtension :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Extension
parseExtension el = XSD.Helpers.parseSequenceChildren "extension" el (((((Extension <$> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqRequiredComplex "anyAttribute" parseAnyAttribute) <*> XSD.Helpers.seqOptionalListComplex "assert" parseAssert)
renderExtension :: Extension -> Data.XML.Types.Element
renderExtension v = XSD.Helpers.wrapElement "extension" (concat [[renderAnnotation (extensionAnnotation v)],
                                                                 maybe [] (\x -> [renderAttribute x]) (extensionAttribute v),
                                                                 maybe [] (\x -> [renderAttributeGroup x]) (extensionAttributeGroup v),
                                                                 [renderAnyAttribute (extensionAnyAttribute v)],
                                                                 map renderAssert (extensionAsserts v)])
instance XSD.Helpers.XSDParseable Extension
    where {parseXML = parseExtension; renderXML = renderExtension}
data SimpleContent
    = SimpleContent {simpleContentId :: (Maybe T.Text),
                     simpleContentRestriction :: (Maybe Restriction),
                     simpleContentExtension :: (Maybe Extension)}
    deriving (Show, Eq)
parseSimpleContent :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation SimpleContent
parseSimpleContent el = XSD.Helpers.parseSequenceChildren "simpleContent" el (((SimpleContent <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqOptionalComplex "restriction" parseRestriction) <*> XSD.Helpers.seqOptionalComplex "extension" parseExtension)
renderSimpleContent :: SimpleContent -> Data.XML.Types.Element
renderSimpleContent v = XSD.Helpers.wrapElementAttrs "simpleContent" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (simpleContentId v)]) (concat [maybe [] (\x -> [renderRestriction x]) (simpleContentRestriction v),
                                                                                                                                                          maybe [] (\x -> [renderExtension x]) (simpleContentExtension v)])
instance XSD.Helpers.XSDParseable SimpleContent
    where {parseXML = parseSimpleContent;
           renderXML = renderSimpleContent}
data Any
    = Any {anyId :: (Maybe T.Text),
           anyNamespace :: (Maybe T.Text),
           anyNotNamespace :: (Maybe T.Text),
           anyProcessContents :: (Maybe T.Text),
           anyAnnotation :: Annotation}
    deriving (Show, Eq)
parseAny :: Data.XML.Types.Element -> XSD.Helpers.Validation Any
parseAny el = XSD.Helpers.parseSequenceChildren "any" el (((((Any <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "namespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "processContents" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderAny :: Any -> Data.XML.Types.Element
renderAny v = XSD.Helpers.wrapElementAttrs "any" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (anyId v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "namespace" x]) (anyNamespace v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "notNamespace" x]) (anyNotNamespace v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "processContents" x]) (anyProcessContents v)]) [renderAnnotation (anyAnnotation v)]
instance XSD.Helpers.XSDParseable Any
    where {parseXML = parseAny; renderXML = renderAny}
data OpenContent
    = OpenContent {openContentId :: (Maybe T.Text),
                   openContentMode :: (Maybe T.Text),
                   openContentAny :: (Maybe Any)}
    deriving (Show, Eq)
parseOpenContent :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation OpenContent
parseOpenContent el = XSD.Helpers.parseSequenceChildren "openContent" el (((OpenContent <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "mode" el)) <*> XSD.Helpers.seqOptionalComplex "any" parseAny)
renderOpenContent :: OpenContent -> Data.XML.Types.Element
renderOpenContent v = XSD.Helpers.wrapElementAttrs "openContent" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (openContentId v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "mode" x]) (openContentMode v)]) (concat [maybe [] (\x -> [renderAny x]) (openContentAny v)])
instance XSD.Helpers.XSDParseable OpenContent
    where {parseXML = parseOpenContent; renderXML = renderOpenContent}
data Group
    = Group {groupRef :: T.Text,
             groupName :: (Maybe T.Text),
             groupAnnotation :: Annotation}
    deriving (Show, Eq)
parseGroup :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Group
parseGroup el = XSD.Helpers.parseSequenceChildren "group" el (((Group <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderGroup :: Group -> Data.XML.Types.Element
renderGroup v = XSD.Helpers.wrapElementAttrs "group" (concat [[XSD.Helpers.mkAttr "ref" (groupRef v)],
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (groupName v)]) [renderAnnotation (groupAnnotation v)]
instance XSD.Helpers.XSDParseable Group
    where {parseXML = parseGroup; renderXML = renderGroup}
data Alternative
    = Alternative {alternativeId :: (Maybe T.Text),
                   alternativeTest :: (Maybe T.Text),
                   alternativeType :: (Maybe T.Text),
                   alternativeXpathDefaultNamespace :: (Maybe T.Text),
                   alternativeSimpleType :: (Maybe SimpleType),
                   alternativeComplexType :: (Maybe T.Text)}
    deriving (Show, Eq)
parseAlternative :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Alternative
parseAlternative el = XSD.Helpers.parseSequenceChildren "alternative" el ((((((Alternative <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "test" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptional "complexType" Just)
renderAlternative :: Alternative -> Data.XML.Types.Element
renderAlternative v = XSD.Helpers.wrapElementAttrs "alternative" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (alternativeId v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "test" x]) (alternativeTest v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (alternativeType v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (alternativeXpathDefaultNamespace v)]) (concat [maybe [] (\x -> [renderSimpleType x]) (alternativeSimpleType v),
                                                                                                                                                                                          maybe [] (\x -> [XSD.Helpers.textElement "complexType" x]) (alternativeComplexType v)])
instance XSD.Helpers.XSDParseable Alternative
    where {parseXML = parseAlternative; renderXML = renderAlternative}
data Selector
    = Selector {selectorId :: (Maybe T.Text),
                selectorXpath :: T.Text,
                selectorXpathDefaultNamespace :: (Maybe T.Text),
                selectorAnnotation :: Annotation}
    deriving (Show, Eq)
parseSelector :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Selector
parseSelector el = XSD.Helpers.parseSequenceChildren "selector" el ((((Selector <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "xpath" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderSelector :: Selector -> Data.XML.Types.Element
renderSelector v = XSD.Helpers.wrapElementAttrs "selector" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (selectorId v),
                                                                    [XSD.Helpers.mkAttr "xpath" (selectorXpath v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (selectorXpathDefaultNamespace v)]) [renderAnnotation (selectorAnnotation v)]
instance XSD.Helpers.XSDParseable Selector
    where {parseXML = parseSelector; renderXML = renderSelector}
data Field
    = Field {fieldId :: (Maybe T.Text),
             fieldXpath :: T.Text,
             fieldXpathDefaultNamespace :: (Maybe T.Text),
             fieldAnnotation :: Annotation}
    deriving (Show, Eq)
parseField :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Field
parseField el = XSD.Helpers.parseSequenceChildren "field" el ((((Field <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "xpath" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderField :: Field -> Data.XML.Types.Element
renderField v = XSD.Helpers.wrapElementAttrs "field" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (fieldId v),
                                                              [XSD.Helpers.mkAttr "xpath" (fieldXpath v)],
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (fieldXpathDefaultNamespace v)]) [renderAnnotation (fieldAnnotation v)]
instance XSD.Helpers.XSDParseable Field
    where {parseXML = parseField; renderXML = renderField}
data Unique
    = Unique {uniqueId :: (Maybe T.Text),
              uniqueName :: (Maybe T.Text),
              uniqueRef :: (Maybe T.Text),
              uniqueSelector :: Selector,
              uniqueField :: Field}
    deriving (Show, Eq)
parseUnique :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Unique
parseUnique el = XSD.Helpers.parseSequenceChildren "unique" el (((((Unique <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqRequiredComplex "selector" parseSelector) <*> XSD.Helpers.seqRequiredComplex "field" parseField)
renderUnique :: Unique -> Data.XML.Types.Element
renderUnique v = XSD.Helpers.wrapElementAttrs "unique" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (uniqueId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (uniqueName v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (uniqueRef v)]) [renderSelector (uniqueSelector v),
                                                                                                                               renderField (uniqueField v)]
instance XSD.Helpers.XSDParseable Unique
    where {parseXML = parseUnique; renderXML = renderUnique}
data Key
    = Key {keyId :: (Maybe T.Text),
           keyName :: (Maybe T.Text),
           keyRef :: (Maybe T.Text),
           keySelector :: Selector,
           keyField :: Field}
    deriving (Show, Eq)
parseKey :: Data.XML.Types.Element -> XSD.Helpers.Validation Key
parseKey el = XSD.Helpers.parseSequenceChildren "key" el (((((Key <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqRequiredComplex "selector" parseSelector) <*> XSD.Helpers.seqRequiredComplex "field" parseField)
renderKey :: Key -> Data.XML.Types.Element
renderKey v = XSD.Helpers.wrapElementAttrs "key" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (keyId v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (keyName v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (keyRef v)]) [renderSelector (keySelector v),
                                                                                                                      renderField (keyField v)]
instance XSD.Helpers.XSDParseable Key
    where {parseXML = parseKey; renderXML = renderKey}
data Keyref
    = Keyref {keyrefId :: (Maybe T.Text),
              keyrefName :: (Maybe T.Text),
              keyrefRef :: (Maybe T.Text),
              keyrefRefer :: (Maybe T.Text),
              keyrefSelector :: Selector,
              keyrefField :: Field}
    deriving (Show, Eq)
parseKeyref :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Keyref
parseKeyref el = XSD.Helpers.parseSequenceChildren "keyref" el ((((((Keyref <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "refer" el)) <*> XSD.Helpers.seqRequiredComplex "selector" parseSelector) <*> XSD.Helpers.seqRequiredComplex "field" parseField)
renderKeyref :: Keyref -> Data.XML.Types.Element
renderKeyref v = XSD.Helpers.wrapElementAttrs "keyref" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (keyrefId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (keyrefName v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (keyrefRef v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "refer" x]) (keyrefRefer v)]) [renderSelector (keyrefSelector v),
                                                                                                                                   renderField (keyrefField v)]
instance XSD.Helpers.XSDParseable Keyref
    where {parseXML = parseKeyref; renderXML = renderKeyref}
data Element
    = Element {elementSubstitutionGroup :: (Maybe T.Text),
               elementFinal :: (Maybe T.Text),
               elementAbstract :: (Maybe T.Text),
               elementAnnotation :: Annotation,
               elementSimpleType :: (Maybe SimpleType),
               elementComplexType :: (Maybe T.Text),
               elementAlternatives :: [Alternative],
               elementUnique :: (Maybe Unique),
               elementKey :: (Maybe Key),
               elementKeyref :: (Maybe Keyref)}
    deriving (Show, Eq)
parseElement :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Element
parseElement el = XSD.Helpers.parseSequenceChildren "element" el ((((((((((Element <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "substitutionGroup" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "final" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "abstract" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptional "complexType" Just) <*> XSD.Helpers.seqOptionalListComplex "alternative" parseAlternative) <*> XSD.Helpers.seqOptionalComplex "unique" parseUnique) <*> XSD.Helpers.seqOptionalComplex "key" parseKey) <*> XSD.Helpers.seqOptionalComplex "keyref" parseKeyref)
renderElement :: Element -> Data.XML.Types.Element
renderElement v = XSD.Helpers.wrapElementAttrs "element" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "substitutionGroup" x]) (elementSubstitutionGroup v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "final" x]) (elementFinal v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "abstract" x]) (elementAbstract v)]) (concat [[renderAnnotation (elementAnnotation v)],
                                                                                                                                                    maybe [] (\x -> [renderSimpleType x]) (elementSimpleType v),
                                                                                                                                                    maybe [] (\x -> [XSD.Helpers.textElement "complexType" x]) (elementComplexType v),
                                                                                                                                                    map renderAlternative (elementAlternatives v),
                                                                                                                                                    maybe [] (\x -> [renderUnique x]) (elementUnique v),
                                                                                                                                                    maybe [] (\x -> [renderKey x]) (elementKey v),
                                                                                                                                                    maybe [] (\x -> [renderKeyref x]) (elementKeyref v)])
instance XSD.Helpers.XSDParseable Element
    where {parseXML = parseElement; renderXML = renderElement}
data All
    = All {allMinOccurs :: (Maybe T.Text),
           allMaxOccurs :: (Maybe T.Text),
           allAnnotation :: Annotation,
           allElement :: (Maybe Element),
           allAny :: (Maybe Any),
           allGroup :: (Maybe Group)}
    deriving (Show, Eq)
parseAll :: Data.XML.Types.Element -> XSD.Helpers.Validation All
parseAll el = XSD.Helpers.parseSequenceChildren "all" el ((((((All <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "element" parseElement) <*> XSD.Helpers.seqOptionalComplex "any" parseAny) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup)
renderAll :: All -> Data.XML.Types.Element
renderAll v = XSD.Helpers.wrapElementAttrs "all" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (allMinOccurs v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (allMaxOccurs v)]) (concat [[renderAnnotation (allAnnotation v)],
                                                                                                                                          maybe [] (\x -> [renderElement x]) (allElement v),
                                                                                                                                          maybe [] (\x -> [renderAny x]) (allAny v),
                                                                                                                                          maybe [] (\x -> [renderGroup x]) (allGroup v)])
instance XSD.Helpers.XSDParseable All
    where {parseXML = parseAll; renderXML = renderAll}
data Sequence
    = Sequence {sequenceName :: (Maybe T.Text),
                sequenceRef :: (Maybe T.Text),
                sequenceAnnotation :: Annotation,
                sequenceElement :: (Maybe Element),
                sequenceGroup :: (Maybe Group),
                sequenceChoice :: (Maybe T.Text),
                sequenceSequence :: (Maybe T.Text),
                sequenceAny :: (Maybe Any)}
    deriving (Show, Eq)
parseSequence :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Sequence
parseSequence el = XSD.Helpers.parseSequenceChildren "sequence" el ((((((((Sequence <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "element" parseElement) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptional "choice" Just) <*> XSD.Helpers.seqOptional "sequence" Just) <*> XSD.Helpers.seqOptionalComplex "any" parseAny)
renderSequence :: Sequence -> Data.XML.Types.Element
renderSequence v = XSD.Helpers.wrapElementAttrs "sequence" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (sequenceName v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (sequenceRef v)]) (concat [[renderAnnotation (sequenceAnnotation v)],
                                                                                                                                             maybe [] (\x -> [renderElement x]) (sequenceElement v),
                                                                                                                                             maybe [] (\x -> [renderGroup x]) (sequenceGroup v),
                                                                                                                                             maybe [] (\x -> [XSD.Helpers.textElement "choice" x]) (sequenceChoice v),
                                                                                                                                             maybe [] (\x -> [XSD.Helpers.textElement "sequence" x]) (sequenceSequence v),
                                                                                                                                             maybe [] (\x -> [renderAny x]) (sequenceAny v)])
instance XSD.Helpers.XSDParseable Sequence
    where {parseXML = parseSequence; renderXML = renderSequence}
data Choice
    = Choice {choiceName :: (Maybe T.Text),
              choiceRef :: (Maybe T.Text),
              choiceAnnotation :: Annotation,
              choiceElement :: (Maybe Element),
              choiceGroup :: (Maybe Group),
              choiceChoice :: (Maybe T.Text),
              choiceSequence :: (Maybe Sequence),
              choiceAny :: (Maybe Any)}
    deriving (Show, Eq)
parseChoice :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Choice
parseChoice el = XSD.Helpers.parseSequenceChildren "choice" el ((((((((Choice <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "element" parseElement) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptional "choice" Just) <*> XSD.Helpers.seqOptionalComplex "sequence" parseSequence) <*> XSD.Helpers.seqOptionalComplex "any" parseAny)
renderChoice :: Choice -> Data.XML.Types.Element
renderChoice v = XSD.Helpers.wrapElementAttrs "choice" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (choiceName v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (choiceRef v)]) (concat [[renderAnnotation (choiceAnnotation v)],
                                                                                                                                       maybe [] (\x -> [renderElement x]) (choiceElement v),
                                                                                                                                       maybe [] (\x -> [renderGroup x]) (choiceGroup v),
                                                                                                                                       maybe [] (\x -> [XSD.Helpers.textElement "choice" x]) (choiceChoice v),
                                                                                                                                       maybe [] (\x -> [renderSequence x]) (choiceSequence v),
                                                                                                                                       maybe [] (\x -> [renderAny x]) (choiceAny v)])
instance XSD.Helpers.XSDParseable Choice
    where {parseXML = parseChoice; renderXML = renderChoice}
data ComplexContent
    = ComplexContent {complexContentId :: (Maybe T.Text),
                      complexContentMixed :: (Maybe Bool),
                      complexContentRestriction :: (Maybe Restriction),
                      complexContentExtension :: (Maybe Extension)}
    deriving (Show, Eq)
parseComplexContent :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation ComplexContent
parseComplexContent el = XSD.Helpers.parseSequenceChildren "complexContent" el ((((ComplexContent <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "mixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptionalComplex "restriction" parseRestriction) <*> XSD.Helpers.seqOptionalComplex "extension" parseExtension)
renderComplexContent :: ComplexContent -> Data.XML.Types.Element
renderComplexContent v = XSD.Helpers.wrapElementAttrs "complexContent" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (complexContentId v),
                                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "mixed" (XSD.Helpers.renderXsBool x)]) (complexContentMixed v)]) (concat [maybe [] (\x -> [renderRestriction x]) (complexContentRestriction v),
                                                                                                                                                                                              maybe [] (\x -> [renderExtension x]) (complexContentExtension v)])
instance XSD.Helpers.XSDParseable ComplexContent
    where {parseXML = parseComplexContent;
           renderXML = renderComplexContent}
data ComplexType
    = ComplexType {complexTypeName :: T.Text,
                   complexTypeAnnotation :: Annotation,
                   complexTypeSimpleContent :: (Maybe SimpleContent),
                   complexTypeComplexContent :: (Maybe ComplexContent),
                   complexTypeOpenContent :: (Maybe OpenContent),
                   complexTypeGroup :: (Maybe Group),
                   complexTypeAll :: (Maybe All),
                   complexTypeChoice :: (Maybe Choice),
                   complexTypeSequence :: (Maybe Sequence),
                   complexTypeAttribute :: (Maybe Attribute),
                   complexTypeAttributeGroup :: (Maybe AttributeGroup),
                   complexTypeAnyAttribute :: (Maybe AnyAttribute),
                   complexTypeAsserts :: [Assert]}
    deriving (Show, Eq)
parseComplexType :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation ComplexType
parseComplexType el = XSD.Helpers.parseSequenceChildren "complexType" el (((((((((((((ComplexType <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleContent" parseSimpleContent) <*> XSD.Helpers.seqOptionalComplex "complexContent" parseComplexContent) <*> XSD.Helpers.seqOptionalComplex "openContent" parseOpenContent) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalComplex "all" parseAll) <*> XSD.Helpers.seqOptionalComplex "choice" parseChoice) <*> XSD.Helpers.seqOptionalComplex "sequence" parseSequence) <*> XSD.Helpers.seqOptionalComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalComplex "anyAttribute" parseAnyAttribute) <*> XSD.Helpers.seqOptionalListComplex "assert" parseAssert)
renderComplexType :: ComplexType -> Data.XML.Types.Element
renderComplexType v = XSD.Helpers.wrapElementAttrs "complexType" [XSD.Helpers.mkAttr "name" (complexTypeName v)] (concat [[renderAnnotation (complexTypeAnnotation v)],
                                                                                                                          maybe [] (\x -> [renderSimpleContent x]) (complexTypeSimpleContent v),
                                                                                                                          maybe [] (\x -> [renderComplexContent x]) (complexTypeComplexContent v),
                                                                                                                          maybe [] (\x -> [renderOpenContent x]) (complexTypeOpenContent v),
                                                                                                                          maybe [] (\x -> [renderGroup x]) (complexTypeGroup v),
                                                                                                                          maybe [] (\x -> [renderAll x]) (complexTypeAll v),
                                                                                                                          maybe [] (\x -> [renderChoice x]) (complexTypeChoice v),
                                                                                                                          maybe [] (\x -> [renderSequence x]) (complexTypeSequence v),
                                                                                                                          maybe [] (\x -> [renderAttribute x]) (complexTypeAttribute v),
                                                                                                                          maybe [] (\x -> [renderAttributeGroup x]) (complexTypeAttributeGroup v),
                                                                                                                          maybe [] (\x -> [renderAnyAttribute x]) (complexTypeAnyAttribute v),
                                                                                                                          map renderAssert (complexTypeAsserts v)])
instance XSD.Helpers.XSDParseable ComplexType
    where {parseXML = parseComplexType; renderXML = renderComplexType}
data Redefine
    = Redefine {redefineSchemaLocation :: T.Text,
                redefineId :: (Maybe T.Text),
                redefineAnnotation :: (Maybe Annotation),
                redefineSimpleType :: (Maybe SimpleType),
                redefineComplexType :: (Maybe ComplexType),
                redefineGroup :: (Maybe Group),
                redefineAttributeGroup :: (Maybe AttributeGroup)}
    deriving (Show, Eq)
parseRedefine :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Redefine
parseRedefine el = XSD.Helpers.parseSequenceChildren "redefine" el (((((((Redefine <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalComplex "complexType" parseComplexType) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalComplex "attributeGroup" parseAttributeGroup)
renderRedefine :: Redefine -> Data.XML.Types.Element
renderRedefine v = XSD.Helpers.wrapElementAttrs "redefine" (concat [[XSD.Helpers.mkAttr "schemaLocation" (redefineSchemaLocation v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (redefineId v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (redefineAnnotation v),
                                                                                                                                           maybe [] (\x -> [renderSimpleType x]) (redefineSimpleType v),
                                                                                                                                           maybe [] (\x -> [renderComplexType x]) (redefineComplexType v),
                                                                                                                                           maybe [] (\x -> [renderGroup x]) (redefineGroup v),
                                                                                                                                           maybe [] (\x -> [renderAttributeGroup x]) (redefineAttributeGroup v)])
instance XSD.Helpers.XSDParseable Redefine
    where {parseXML = parseRedefine; renderXML = renderRedefine}
data Notation
    = Notation {notationId :: (Maybe T.Text),
                notationName :: T.Text,
                notationPublic :: (Maybe T.Text),
                notationSystem :: (Maybe T.Text),
                notationAnnotation :: Annotation}
    deriving (Show, Eq)
parseNotation :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Notation
parseNotation el = XSD.Helpers.parseSequenceChildren "notation" el (((((Notation <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "public" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "system" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderNotation :: Notation -> Data.XML.Types.Element
renderNotation v = XSD.Helpers.wrapElementAttrs "notation" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (notationId v),
                                                                    [XSD.Helpers.mkAttr "name" (notationName v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "public" x]) (notationPublic v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "system" x]) (notationSystem v)]) [renderAnnotation (notationAnnotation v)]
instance XSD.Helpers.XSDParseable Notation
    where {parseXML = parseNotation; renderXML = renderNotation}
data Override
    = Override {overrideSchemaLocation :: T.Text,
                overrideId :: (Maybe T.Text),
                overrideAnnotation :: Annotation,
                overrideSimpleType :: (Maybe SimpleType),
                overrideComplexType :: (Maybe ComplexType),
                overrideGroup :: (Maybe Group),
                overrideAttributeGroup :: (Maybe AttributeGroup),
                overrideElement :: (Maybe Element),
                overrideAttribute :: (Maybe Attribute),
                overrideNotation :: (Maybe Notation)}
    deriving (Show, Eq)
parseOverride :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Override
parseOverride el = XSD.Helpers.parseSequenceChildren "override" el ((((((((((Override <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalComplex "complexType" parseComplexType) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalComplex "element" parseElement) <*> XSD.Helpers.seqOptionalComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalComplex "notation" parseNotation)
renderOverride :: Override -> Data.XML.Types.Element
renderOverride v = XSD.Helpers.wrapElementAttrs "override" (concat [[XSD.Helpers.mkAttr "schemaLocation" (overrideSchemaLocation v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (overrideId v)]) (concat [[renderAnnotation (overrideAnnotation v)],
                                                                                                                                           maybe [] (\x -> [renderSimpleType x]) (overrideSimpleType v),
                                                                                                                                           maybe [] (\x -> [renderComplexType x]) (overrideComplexType v),
                                                                                                                                           maybe [] (\x -> [renderGroup x]) (overrideGroup v),
                                                                                                                                           maybe [] (\x -> [renderAttributeGroup x]) (overrideAttributeGroup v),
                                                                                                                                           maybe [] (\x -> [renderElement x]) (overrideElement v),
                                                                                                                                           maybe [] (\x -> [renderAttribute x]) (overrideAttribute v),
                                                                                                                                           maybe [] (\x -> [renderNotation x]) (overrideNotation v)])
instance XSD.Helpers.XSDParseable Override
    where {parseXML = parseOverride; renderXML = renderOverride}
data DefaultOpenContent
    = DefaultOpenContent {defaultOpenContentId :: (Maybe T.Text),
                          defaultOpenContentAppliesToEmpty :: (Maybe Bool),
                          defaultOpenContentMode :: (Maybe T.Text),
                          defaultOpenContentAny :: Any}
    deriving (Show, Eq)
parseDefaultOpenContent :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation DefaultOpenContent
parseDefaultOpenContent el = XSD.Helpers.parseSequenceChildren "defaultOpenContent" el ((((DefaultOpenContent <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "appliesToEmpty" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "mode" el)) <*> XSD.Helpers.seqRequiredComplex "any" parseAny)
renderDefaultOpenContent :: DefaultOpenContent ->
                            Data.XML.Types.Element
renderDefaultOpenContent v = XSD.Helpers.wrapElementAttrs "defaultOpenContent" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (defaultOpenContentId v),
                                                                                        maybe [] (\x -> [XSD.Helpers.mkAttr "appliesToEmpty" (XSD.Helpers.renderXsBool x)]) (defaultOpenContentAppliesToEmpty v),
                                                                                        maybe [] (\x -> [XSD.Helpers.mkAttr "mode" x]) (defaultOpenContentMode v)]) [renderAny (defaultOpenContentAny v)]
instance XSD.Helpers.XSDParseable DefaultOpenContent
    where {parseXML = parseDefaultOpenContent;
           renderXML = renderDefaultOpenContent}
data Schema
    = Schema {schemaTargetNamespace :: (Maybe T.Text),
              schemaVersion :: (Maybe T.Text),
              schemaFinalDefault :: (Maybe T.Text),
              schemaBlockDefault :: (Maybe T.Text),
              schemaAttributeFormDefault :: (Maybe T.Text),
              schemaElementFormDefault :: (Maybe T.Text),
              schemaDefaultAttributes :: (Maybe T.Text),
              schemaXpathDefaultNamespace :: (Maybe T.Text),
              schemaId :: (Maybe T.Text),
              schema :: (Maybe T.Text),
              schemaInclude :: (Maybe Include),
              schemaImport :: (Maybe Import),
              schemaRedefine :: (Maybe Redefine),
              schemaOverride :: (Maybe Override),
              schemaAnnotation :: (Maybe Annotation),
              schemaDefaultOpenContent :: DefaultOpenContent,
              schemaAnnotation1 :: Annotation,
              schemaSimpleType :: (Maybe SimpleType),
              schemaComplexType :: (Maybe ComplexType),
              schemaGroup :: (Maybe Group),
              schemaAttributeGroup :: (Maybe AttributeGroup),
              schemaElement :: (Maybe Element),
              schemaAttribute :: (Maybe Attribute),
              schemaNotation :: (Maybe Notation),
              schemaAnnotation2 :: Annotation}
    deriving (Show, Eq)
parseSchema :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Schema
parseSchema el = XSD.Helpers.parseSequenceChildren "schema" el (((((((((((((((((((((((((Schema <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "version" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "finalDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "blockDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "attributeFormDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "elementFormDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "defaultAttributes" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "" el)) <*> XSD.Helpers.seqOptionalComplex "include" parseInclude) <*> XSD.Helpers.seqOptionalComplex "import" parseImport) <*> XSD.Helpers.seqOptionalComplex "redefine" parseRedefine) <*> XSD.Helpers.seqOptionalComplex "override" parseOverride) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqRequiredComplex "defaultOpenContent" parseDefaultOpenContent) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalComplex "complexType" parseComplexType) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalComplex "element" parseElement) <*> XSD.Helpers.seqOptionalComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalComplex "notation" parseNotation) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderSchema :: Schema -> Data.XML.Types.Element
renderSchema v = XSD.Helpers.wrapElementAttrs "schema" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "targetNamespace" x]) (schemaTargetNamespace v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "version" x]) (schemaVersion v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "finalDefault" x]) (schemaFinalDefault v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "blockDefault" x]) (schemaBlockDefault v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "attributeFormDefault" x]) (schemaAttributeFormDefault v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "elementFormDefault" x]) (schemaElementFormDefault v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "defaultAttributes" x]) (schemaDefaultAttributes v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (schemaXpathDefaultNamespace v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (schemaId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "" x]) (schema v)]) (concat [maybe [] (\x -> [renderInclude x]) (schemaInclude v),
                                                                                                                                 maybe [] (\x -> [renderImport x]) (schemaImport v),
                                                                                                                                 maybe [] (\x -> [renderRedefine x]) (schemaRedefine v),
                                                                                                                                 maybe [] (\x -> [renderOverride x]) (schemaOverride v),
                                                                                                                                 maybe [] (\x -> [renderAnnotation x]) (schemaAnnotation v),
                                                                                                                                 [renderDefaultOpenContent (schemaDefaultOpenContent v)],
                                                                                                                                 [renderAnnotation (schemaAnnotation1 v)],
                                                                                                                                 maybe [] (\x -> [renderSimpleType x]) (schemaSimpleType v),
                                                                                                                                 maybe [] (\x -> [renderComplexType x]) (schemaComplexType v),
                                                                                                                                 maybe [] (\x -> [renderGroup x]) (schemaGroup v),
                                                                                                                                 maybe [] (\x -> [renderAttributeGroup x]) (schemaAttributeGroup v),
                                                                                                                                 maybe [] (\x -> [renderElement x]) (schemaElement v),
                                                                                                                                 maybe [] (\x -> [renderAttribute x]) (schemaAttribute v),
                                                                                                                                 maybe [] (\x -> [renderNotation x]) (schemaNotation v),
                                                                                                                                 [renderAnnotation (schemaAnnotation2 v)]])
instance XSD.Helpers.XSDParseable Schema
    where {parseXML = parseSchema; renderXML = renderSchema}
newtype Facet = Facet {_content :: T.Text} deriving (Show, Eq)
parseFacet :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Facet
parseFacet el = XSD.Helpers.checkElement "facet" 0 el *> XSD.Helpers.Success (Facet (XSD.Helpers.nodeContentToText el))
renderFacet :: Facet -> Data.XML.Types.Element
renderFacet (Facet c) = XSD.Helpers.textElement "facet" c
instance XSD.Helpers.XSDParseable Facet
    where {parseXML = parseFacet; renderXML = renderFacet}
data MinExclusive
    = MinExclusive {minExclusiveId :: (Maybe T.Text),
                    minExclusiveValue :: T.Text,
                    minExclusiveFixed :: (Maybe Bool),
                    minExclusiveAnnotation :: Annotation}
    deriving (Show, Eq)
parseMinExclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MinExclusive
parseMinExclusive el = XSD.Helpers.parseSequenceChildren "minExclusive" el ((((MinExclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderMinExclusive :: MinExclusive -> Data.XML.Types.Element
renderMinExclusive v = XSD.Helpers.wrapElementAttrs "minExclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (minExclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (minExclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (minExclusiveFixed v)]) [renderAnnotation (minExclusiveAnnotation v)]
instance XSD.Helpers.XSDParseable MinExclusive
    where {parseXML = parseMinExclusive;
           renderXML = renderMinExclusive}
data MinInclusive
    = MinInclusive {minInclusiveId :: (Maybe T.Text),
                    minInclusiveValue :: T.Text,
                    minInclusiveFixed :: (Maybe Bool),
                    minInclusiveAnnotation :: Annotation}
    deriving (Show, Eq)
parseMinInclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MinInclusive
parseMinInclusive el = XSD.Helpers.parseSequenceChildren "minInclusive" el ((((MinInclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderMinInclusive :: MinInclusive -> Data.XML.Types.Element
renderMinInclusive v = XSD.Helpers.wrapElementAttrs "minInclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (minInclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (minInclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (minInclusiveFixed v)]) [renderAnnotation (minInclusiveAnnotation v)]
instance XSD.Helpers.XSDParseable MinInclusive
    where {parseXML = parseMinInclusive;
           renderXML = renderMinInclusive}
data MaxExclusive
    = MaxExclusive {maxExclusiveId :: (Maybe T.Text),
                    maxExclusiveValue :: T.Text,
                    maxExclusiveFixed :: (Maybe Bool),
                    maxExclusiveAnnotation :: Annotation}
    deriving (Show, Eq)
parseMaxExclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MaxExclusive
parseMaxExclusive el = XSD.Helpers.parseSequenceChildren "maxExclusive" el ((((MaxExclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderMaxExclusive :: MaxExclusive -> Data.XML.Types.Element
renderMaxExclusive v = XSD.Helpers.wrapElementAttrs "maxExclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (maxExclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (maxExclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (maxExclusiveFixed v)]) [renderAnnotation (maxExclusiveAnnotation v)]
instance XSD.Helpers.XSDParseable MaxExclusive
    where {parseXML = parseMaxExclusive;
           renderXML = renderMaxExclusive}
data MaxInclusive
    = MaxInclusive {maxInclusiveId :: (Maybe T.Text),
                    maxInclusiveValue :: T.Text,
                    maxInclusiveFixed :: (Maybe Bool),
                    maxInclusiveAnnotation :: Annotation}
    deriving (Show, Eq)
parseMaxInclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MaxInclusive
parseMaxInclusive el = XSD.Helpers.parseSequenceChildren "maxInclusive" el ((((MaxInclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderMaxInclusive :: MaxInclusive -> Data.XML.Types.Element
renderMaxInclusive v = XSD.Helpers.wrapElementAttrs "maxInclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (maxInclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (maxInclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (maxInclusiveFixed v)]) [renderAnnotation (maxInclusiveAnnotation v)]
instance XSD.Helpers.XSDParseable MaxInclusive
    where {parseXML = parseMaxInclusive;
           renderXML = renderMaxInclusive}
data TotalDigits
    = TotalDigits {totalDigitsValue :: T.Text,
                   totalDigitsAnnotation :: Annotation}
    deriving (Show, Eq)
parseTotalDigits :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation TotalDigits
parseTotalDigits el = XSD.Helpers.parseSequenceChildren "totalDigits" el ((TotalDigits <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderTotalDigits :: TotalDigits -> Data.XML.Types.Element
renderTotalDigits v = XSD.Helpers.wrapElementAttrs "totalDigits" [XSD.Helpers.mkAttr "value" (totalDigitsValue v)] [renderAnnotation (totalDigitsAnnotation v)]
instance XSD.Helpers.XSDParseable TotalDigits
    where {parseXML = parseTotalDigits; renderXML = renderTotalDigits}
data FractionDigits
    = FractionDigits {fractionDigitsValue :: T.Text,
                      fractionDigitsAnnotation :: Annotation}
    deriving (Show, Eq)
parseFractionDigits :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation FractionDigits
parseFractionDigits el = XSD.Helpers.parseSequenceChildren "fractionDigits" el ((FractionDigits <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderFractionDigits :: FractionDigits -> Data.XML.Types.Element
renderFractionDigits v = XSD.Helpers.wrapElementAttrs "fractionDigits" [XSD.Helpers.mkAttr "value" (fractionDigitsValue v)] [renderAnnotation (fractionDigitsAnnotation v)]
instance XSD.Helpers.XSDParseable FractionDigits
    where {parseXML = parseFractionDigits;
           renderXML = renderFractionDigits}
data Length
    = Length {lengthValue :: T.Text, lengthAnnotation :: Annotation}
    deriving (Show, Eq)
parseLength :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Length
parseLength el = XSD.Helpers.parseSequenceChildren "length" el ((Length <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderLength :: Length -> Data.XML.Types.Element
renderLength v = XSD.Helpers.wrapElementAttrs "length" [XSD.Helpers.mkAttr "value" (lengthValue v)] [renderAnnotation (lengthAnnotation v)]
instance XSD.Helpers.XSDParseable Length
    where {parseXML = parseLength; renderXML = renderLength}
data MinLength
    = MinLength {minLengthValue :: T.Text,
                 minLengthAnnotation :: Annotation}
    deriving (Show, Eq)
parseMinLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MinLength
parseMinLength el = XSD.Helpers.parseSequenceChildren "minLength" el ((MinLength <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderMinLength :: MinLength -> Data.XML.Types.Element
renderMinLength v = XSD.Helpers.wrapElementAttrs "minLength" [XSD.Helpers.mkAttr "value" (minLengthValue v)] [renderAnnotation (minLengthAnnotation v)]
instance XSD.Helpers.XSDParseable MinLength
    where {parseXML = parseMinLength; renderXML = renderMinLength}
data MaxLength
    = MaxLength {maxLengthValue :: T.Text,
                 maxLengthAnnotation :: Annotation}
    deriving (Show, Eq)
parseMaxLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MaxLength
parseMaxLength el = XSD.Helpers.parseSequenceChildren "maxLength" el ((MaxLength <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderMaxLength :: MaxLength -> Data.XML.Types.Element
renderMaxLength v = XSD.Helpers.wrapElementAttrs "maxLength" [XSD.Helpers.mkAttr "value" (maxLengthValue v)] [renderAnnotation (maxLengthAnnotation v)]
instance XSD.Helpers.XSDParseable MaxLength
    where {parseXML = parseMaxLength; renderXML = renderMaxLength}
data Enumeration
    = Enumeration {enumerationFixed :: (Maybe T.Text),
                   enumerationAnnotation :: Annotation}
    deriving (Show, Eq)
parseEnumeration :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Enumeration
parseEnumeration el = XSD.Helpers.parseSequenceChildren "enumeration" el ((Enumeration <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "fixed" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderEnumeration :: Enumeration -> Data.XML.Types.Element
renderEnumeration v = XSD.Helpers.wrapElementAttrs "enumeration" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" x]) (enumerationFixed v)]) [renderAnnotation (enumerationAnnotation v)]
instance XSD.Helpers.XSDParseable Enumeration
    where {parseXML = parseEnumeration; renderXML = renderEnumeration}
data WhiteSpace
    = WhiteSpace {whiteSpaceValue :: T.Text,
                  whiteSpaceAnnotation :: Annotation}
    deriving (Show, Eq)
parseWhiteSpace :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation WhiteSpace
parseWhiteSpace el = XSD.Helpers.parseSequenceChildren "whiteSpace" el ((WhiteSpace <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderWhiteSpace :: WhiteSpace -> Data.XML.Types.Element
renderWhiteSpace v = XSD.Helpers.wrapElementAttrs "whiteSpace" [XSD.Helpers.mkAttr "value" (whiteSpaceValue v)] [renderAnnotation (whiteSpaceAnnotation v)]
instance XSD.Helpers.XSDParseable WhiteSpace
    where {parseXML = parseWhiteSpace; renderXML = renderWhiteSpace}
data Pattern
    = Pattern {patternValue :: T.Text, patternAnnotation :: Annotation}
    deriving (Show, Eq)
parsePattern :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Pattern
parsePattern el = XSD.Helpers.parseSequenceChildren "pattern" el ((Pattern <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderPattern :: Pattern -> Data.XML.Types.Element
renderPattern v = XSD.Helpers.wrapElementAttrs "pattern" [XSD.Helpers.mkAttr "value" (patternValue v)] [renderAnnotation (patternAnnotation v)]
instance XSD.Helpers.XSDParseable Pattern
    where {parseXML = parsePattern; renderXML = renderPattern}
data Assertion
    = Assertion {assertionId :: (Maybe T.Text),
                 assertionTest :: (Maybe T.Text),
                 assertionXpathDefaultNamespace :: (Maybe T.Text),
                 assertionAnnotation :: Annotation}
    deriving (Show, Eq)
parseAssertion :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Assertion
parseAssertion el = XSD.Helpers.parseSequenceChildren "assertion" el ((((Assertion <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "test" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderAssertion :: Assertion -> Data.XML.Types.Element
renderAssertion v = XSD.Helpers.wrapElementAttrs "assertion" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (assertionId v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "test" x]) (assertionTest v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (assertionXpathDefaultNamespace v)]) [renderAnnotation (assertionAnnotation v)]
instance XSD.Helpers.XSDParseable Assertion
    where {parseXML = parseAssertion; renderXML = renderAssertion}
data ExplicitTimezone
    = ExplicitTimezone {explicitTimezoneValue :: T.Text,
                        explicitTimezoneAnnotation :: Annotation}
    deriving (Show, Eq)
parseExplicitTimezone :: Data.XML.Types.Element ->
                         XSD.Helpers.Validation ExplicitTimezone
parseExplicitTimezone el = XSD.Helpers.parseSequenceChildren "explicitTimezone" el ((ExplicitTimezone <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqRequiredComplex "annotation" parseAnnotation)
renderExplicitTimezone :: ExplicitTimezone ->
                          Data.XML.Types.Element
renderExplicitTimezone v = XSD.Helpers.wrapElementAttrs "explicitTimezone" [XSD.Helpers.mkAttr "value" (explicitTimezoneValue v)] [renderAnnotation (explicitTimezoneAnnotation v)]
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
