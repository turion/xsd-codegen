{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module XSD.GeneratedXSDSchema2 where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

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
              schemaXml_lang :: (Maybe T.Text)}
    deriving (Show, Eq)
parseSchema :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Schema
parseSchema el = XSD.Helpers.parseSequenceChildren "schema" el ((((((((((Schema <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "version" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "finalDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "blockDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "attributeFormDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "elementFormDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "defaultAttributes" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xml:lang" el))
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
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "xml:lang" x]) (schemaXml_lang v)]) []
instance XSD.Helpers.XSDParseable Schema
    where {parseXML = parseSchema; renderXML = renderSchema}
data AnyAttribute
    = AnyAttribute {anyAttributeNotQName :: (Maybe T.Text)}
    deriving (Show, Eq)
parseAnyAttribute :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation AnyAttribute
parseAnyAttribute el = XSD.Helpers.parseSequenceChildren "anyAttribute" el (AnyAttribute <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notQName" el))
renderAnyAttribute :: AnyAttribute -> Data.XML.Types.Element
renderAnyAttribute v = XSD.Helpers.wrapElementAttrs "anyAttribute" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "notQName" x]) (anyAttributeNotQName v)]) []
instance XSD.Helpers.XSDParseable AnyAttribute
    where {parseXML = parseAnyAttribute;
           renderXML = renderAnyAttribute}
data ComplexContent
    = ComplexContent {complexContentMixed :: (Maybe Bool),
                      complexContentRestriction :: (Maybe T.Text),
                      complexContentExtension :: (Maybe T.Text)}
    deriving (Show, Eq)
parseComplexContent :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation ComplexContent
parseComplexContent el = XSD.Helpers.parseSequenceChildren "complexContent" el (((ComplexContent <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "mixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptional "restriction" Just) <*> XSD.Helpers.seqOptional "extension" Just)
renderComplexContent :: ComplexContent -> Data.XML.Types.Element
renderComplexContent v = XSD.Helpers.wrapElementAttrs "complexContent" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "mixed" (XSD.Helpers.renderXsBool x)]) (complexContentMixed v)]) (concat [maybe [] (\x -> [XSD.Helpers.textElement "restriction" x]) (complexContentRestriction v),
                                                                                                                                                                                              maybe [] (\x -> [XSD.Helpers.textElement "extension" x]) (complexContentExtension v)])
instance XSD.Helpers.XSDParseable ComplexContent
    where {parseXML = parseComplexContent;
           renderXML = renderComplexContent}
data OpenContent
    = OpenContent {openContentMode :: (Maybe T.Text),
                   openContentAny :: T.Text}
    deriving (Show, Eq)
parseOpenContent :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation OpenContent
parseOpenContent el = XSD.Helpers.parseSequenceChildren "openContent" el ((OpenContent <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "mode" el)) <*> XSD.Helpers.seqRequired "any" Just)
renderOpenContent :: OpenContent -> Data.XML.Types.Element
renderOpenContent v = XSD.Helpers.wrapElementAttrs "openContent" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "mode" x]) (openContentMode v)]) [XSD.Helpers.textElement "any" (openContentAny v)]
instance XSD.Helpers.XSDParseable OpenContent
    where {parseXML = parseOpenContent; renderXML = renderOpenContent}
data DefaultOpenContent
    = DefaultOpenContent {defaultOpenContentAppliesToEmpty :: (Maybe Bool),
                          defaultOpenContentMode :: (Maybe T.Text),
                          defaultOpenContentAny :: T.Text}
    deriving (Show, Eq)
parseDefaultOpenContent :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation DefaultOpenContent
parseDefaultOpenContent el = XSD.Helpers.parseSequenceChildren "defaultOpenContent" el (((DefaultOpenContent <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "appliesToEmpty" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "mode" el)) <*> XSD.Helpers.seqRequired "any" Just)
renderDefaultOpenContent :: DefaultOpenContent ->
                            Data.XML.Types.Element
renderDefaultOpenContent v = XSD.Helpers.wrapElementAttrs "defaultOpenContent" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "appliesToEmpty" (XSD.Helpers.renderXsBool x)]) (defaultOpenContentAppliesToEmpty v),
                                                                                        maybe [] (\x -> [XSD.Helpers.mkAttr "mode" x]) (defaultOpenContentMode v)]) [XSD.Helpers.textElement "any" (defaultOpenContentAny v)]
instance XSD.Helpers.XSDParseable DefaultOpenContent
    where {parseXML = parseDefaultOpenContent;
           renderXML = renderDefaultOpenContent}
data SimpleContent
    = SimpleContent {simpleContentRestriction :: (Maybe T.Text),
                     simpleContentExtension :: (Maybe T.Text)}
    deriving (Show, Eq)
parseSimpleContent :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation SimpleContent
parseSimpleContent el = XSD.Helpers.parseSequenceChildren "simpleContent" el ((SimpleContent <$> XSD.Helpers.seqOptional "restriction" Just) <*> XSD.Helpers.seqOptional "extension" Just)
renderSimpleContent :: SimpleContent -> Data.XML.Types.Element
renderSimpleContent v = XSD.Helpers.wrapElement "simpleContent" (concat [maybe [] (\x -> [XSD.Helpers.textElement "restriction" x]) (simpleContentRestriction v),
                                                                         maybe [] (\x -> [XSD.Helpers.textElement "extension" x]) (simpleContentExtension v)])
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
data Any = Any {anyNotQName :: (Maybe T.Text)} deriving (Show, Eq)
parseAny :: Data.XML.Types.Element -> XSD.Helpers.Validation Any
parseAny el = XSD.Helpers.parseSequenceChildren "any" el (Any <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notQName" el))
renderAny :: Any -> Data.XML.Types.Element
renderAny v = XSD.Helpers.wrapElementAttrs "any" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "notQName" x]) (anyNotQName v)]) []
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
data Include
    = Include {includeSchemaLocation :: T.Text}
    deriving (Show, Eq)
parseInclude :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Include
parseInclude el = XSD.Helpers.parseSequenceChildren "include" el (Include <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el))
renderInclude :: Include -> Data.XML.Types.Element
renderInclude v = XSD.Helpers.wrapElementAttrs "include" [XSD.Helpers.mkAttr "schemaLocation" (includeSchemaLocation v)] []
instance XSD.Helpers.XSDParseable Include
    where {parseXML = parseInclude; renderXML = renderInclude}
data Redefine
    = Redefine {redefineSchemaLocation :: T.Text,
                redefineId :: (Maybe T.Text)}
    deriving (Show, Eq)
parseRedefine :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Redefine
parseRedefine el = XSD.Helpers.parseSequenceChildren "redefine" el ((Redefine <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el))
renderRedefine :: Redefine -> Data.XML.Types.Element
renderRedefine v = XSD.Helpers.wrapElementAttrs "redefine" (concat [[XSD.Helpers.mkAttr "schemaLocation" (redefineSchemaLocation v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (redefineId v)]) []
instance XSD.Helpers.XSDParseable Redefine
    where {parseXML = parseRedefine; renderXML = renderRedefine}
data Override
    = Override {overrideSchemaLocation :: T.Text,
                overrideId :: (Maybe T.Text)}
    deriving (Show, Eq)
parseOverride :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Override
parseOverride el = XSD.Helpers.parseSequenceChildren "override" el ((Override <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el))
renderOverride :: Override -> Data.XML.Types.Element
renderOverride v = XSD.Helpers.wrapElementAttrs "override" (concat [[XSD.Helpers.mkAttr "schemaLocation" (overrideSchemaLocation v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (overrideId v)]) []
instance XSD.Helpers.XSDParseable Override
    where {parseXML = parseOverride; renderXML = renderOverride}
data Import
    = Import {importNamespace :: (Maybe T.Text),
              importSchemaLocation :: (Maybe T.Text)}
    deriving (Show, Eq)
parseImport :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Import
parseImport el = XSD.Helpers.parseSequenceChildren "import" el ((Import <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "namespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "schemaLocation" el))
renderImport :: Import -> Data.XML.Types.Element
renderImport v = XSD.Helpers.wrapElementAttrs "import" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "namespace" x]) (importNamespace v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "schemaLocation" x]) (importSchemaLocation v)]) []
instance XSD.Helpers.XSDParseable Import
    where {parseXML = parseImport; renderXML = renderImport}
data Selector
    = Selector {selectorXpath :: T.Text,
                selectorXpathDefaultNamespace :: (Maybe T.Text)}
    deriving (Show, Eq)
parseSelector :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Selector
parseSelector el = XSD.Helpers.parseSequenceChildren "selector" el ((Selector <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "xpath" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el))
renderSelector :: Selector -> Data.XML.Types.Element
renderSelector v = XSD.Helpers.wrapElementAttrs "selector" (concat [[XSD.Helpers.mkAttr "xpath" (selectorXpath v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (selectorXpathDefaultNamespace v)]) []
instance XSD.Helpers.XSDParseable Selector
    where {parseXML = parseSelector; renderXML = renderSelector}
data Field
    = Field {fieldXpath :: T.Text,
             fieldXpathDefaultNamespace :: (Maybe T.Text)}
    deriving (Show, Eq)
parseField :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Field
parseField el = XSD.Helpers.parseSequenceChildren "field" el ((Field <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "xpath" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el))
renderField :: Field -> Data.XML.Types.Element
renderField v = XSD.Helpers.wrapElementAttrs "field" (concat [[XSD.Helpers.mkAttr "xpath" (fieldXpath v)],
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (fieldXpathDefaultNamespace v)]) []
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
data Keyref
    = Keyref {keyrefRefer :: (Maybe T.Text)}
    deriving (Show, Eq)
parseKeyref :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Keyref
parseKeyref el = XSD.Helpers.parseSequenceChildren "keyref" el (Keyref <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "refer" el))
renderKeyref :: Keyref -> Data.XML.Types.Element
renderKeyref v = XSD.Helpers.wrapElementAttrs "keyref" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "refer" x]) (keyrefRefer v)]) []
instance XSD.Helpers.XSDParseable Keyref
    where {parseXML = parseKeyref; renderXML = renderKeyref}
data Notation
    = Notation {notationName :: T.Text,
                notationPublic :: (Maybe T.Text),
                notationSystem :: (Maybe T.Text)}
    deriving (Show, Eq)
parseNotation :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Notation
parseNotation el = XSD.Helpers.parseSequenceChildren "notation" el (((Notation <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "public" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "system" el))
renderNotation :: Notation -> Data.XML.Types.Element
renderNotation v = XSD.Helpers.wrapElementAttrs "notation" (concat [[XSD.Helpers.mkAttr "name" (notationName v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "public" x]) (notationPublic v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "system" x]) (notationSystem v)]) []
instance XSD.Helpers.XSDParseable Notation
    where {parseXML = parseNotation; renderXML = renderNotation}
data Appinfo
    = Appinfo {appinfoSource :: (Maybe T.Text)}
    deriving (Show, Eq)
parseAppinfo :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Appinfo
parseAppinfo el = XSD.Helpers.parseSequenceChildren "appinfo" el (Appinfo <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "source" el))
renderAppinfo :: Appinfo -> Data.XML.Types.Element
renderAppinfo v = XSD.Helpers.wrapElementAttrs "appinfo" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "source" x]) (appinfoSource v)]) []
instance XSD.Helpers.XSDParseable Appinfo
    where {parseXML = parseAppinfo; renderXML = renderAppinfo}
data Documentation
    = Documentation {documentationSource :: (Maybe T.Text),
                     documentationXml_lang :: (Maybe T.Text)}
    deriving (Show, Eq)
parseDocumentation :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation Documentation
parseDocumentation el = XSD.Helpers.parseSequenceChildren "documentation" el ((Documentation <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "source" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xml:lang" el))
renderDocumentation :: Documentation -> Data.XML.Types.Element
renderDocumentation v = XSD.Helpers.wrapElementAttrs "documentation" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "source" x]) (documentationSource v),
                                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "xml:lang" x]) (documentationXml_lang v)]) []
instance XSD.Helpers.XSDParseable Documentation
    where {parseXML = parseDocumentation;
           renderXML = renderDocumentation}
data Annotation
    = Annotation {annotationId :: (Maybe T.Text)}
    deriving (Show, Eq)
parseAnnotation :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation Annotation
parseAnnotation el = XSD.Helpers.parseSequenceChildren "annotation" el (Annotation <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el))
renderAnnotation :: Annotation -> Data.XML.Types.Element
renderAnnotation v = XSD.Helpers.wrapElementAttrs "annotation" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (annotationId v)]) []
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
data Restriction
    = Restriction {restrictionBase :: (Maybe T.Text)}
    deriving (Show, Eq)
parseRestriction :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Restriction
parseRestriction el = XSD.Helpers.parseSequenceChildren "restriction" el (Restriction <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "base" el))
renderRestriction :: Restriction -> Data.XML.Types.Element
renderRestriction v = XSD.Helpers.wrapElementAttrs "restriction" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "base" x]) (restrictionBase v)]) []
instance XSD.Helpers.XSDParseable Restriction
    where {parseXML = parseRestriction; renderXML = renderRestriction}
data List
    = List {listItemType :: (Maybe T.Text), listSimpleType :: T.Text}
    deriving (Show, Eq)
parseList :: Data.XML.Types.Element -> XSD.Helpers.Validation List
parseList el = XSD.Helpers.parseSequenceChildren "list" el ((List <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "itemType" el)) <*> XSD.Helpers.seqRequired "simpleType" Just)
renderList :: List -> Data.XML.Types.Element
renderList v = XSD.Helpers.wrapElementAttrs "list" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "itemType" x]) (listItemType v)]) [XSD.Helpers.textElement "simpleType" (listSimpleType v)]
instance XSD.Helpers.XSDParseable List
    where {parseXML = parseList; renderXML = renderList}
data Union
    = Union {unionMemberTypes :: (Maybe T.Text),
             unionSimpleType :: T.Text}
    deriving (Show, Eq)
parseUnion :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Union
parseUnion el = XSD.Helpers.parseSequenceChildren "union" el ((Union <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "memberTypes" el)) <*> XSD.Helpers.seqRequired "simpleType" Just)
renderUnion :: Union -> Data.XML.Types.Element
renderUnion v = XSD.Helpers.wrapElementAttrs "union" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "memberTypes" x]) (unionMemberTypes v)]) [XSD.Helpers.textElement "simpleType" (unionSimpleType v)]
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
data TotalDigits = TotalDigits {} deriving (Show, Eq)
parseTotalDigits :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation TotalDigits
parseTotalDigits el = XSD.Helpers.parseSequenceChildren "totalDigits" el (pure TotalDigits)
renderTotalDigits :: TotalDigits -> Data.XML.Types.Element
renderTotalDigits _v = XSD.Helpers.wrapElement "totalDigits" []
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
data WhiteSpace = WhiteSpace {} deriving (Show, Eq)
parseWhiteSpace :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation WhiteSpace
parseWhiteSpace el = XSD.Helpers.parseSequenceChildren "whiteSpace" el (pure WhiteSpace)
renderWhiteSpace :: WhiteSpace -> Data.XML.Types.Element
renderWhiteSpace _v = XSD.Helpers.wrapElement "whiteSpace" []
instance XSD.Helpers.XSDParseable WhiteSpace
    where {parseXML = parseWhiteSpace; renderXML = renderWhiteSpace}
data Pattern = Pattern {} deriving (Show, Eq)
parsePattern :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Pattern
parsePattern el = XSD.Helpers.parseSequenceChildren "pattern" el (pure Pattern)
renderPattern :: Pattern -> Data.XML.Types.Element
renderPattern _v = XSD.Helpers.wrapElement "pattern" []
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
data ExplicitTimezone = ExplicitTimezone {} deriving (Show, Eq)
parseExplicitTimezone :: Data.XML.Types.Element ->
                         XSD.Helpers.Validation ExplicitTimezone
parseExplicitTimezone el = XSD.Helpers.parseSequenceChildren "explicitTimezone" el (pure ExplicitTimezone)
renderExplicitTimezone :: ExplicitTimezone ->
                          Data.XML.Types.Element
renderExplicitTimezone _v = XSD.Helpers.wrapElement "explicitTimezone" []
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
