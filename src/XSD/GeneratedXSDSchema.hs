{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module XSD.GeneratedXSDSchema where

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
              schemaLang :: (Maybe T.Text),
              schemaIncludes :: [Include],
              schemaImports :: [Import],
              schemaRedefines :: [Redefine],
              schemaOverrides :: [Override],
              schemaAnnotations :: [Annotation],
              schemaDefaultOpenContent :: (Maybe DefaultOpenContent),
              schemaSimpleTypes :: [SimpleType],
              schemaComplexTypes :: [ComplexType],
              schemaGroups :: [Group],
              schemaAttributeGroups :: [AttributeGroup],
              schemaElements :: [Element],
              schemaAttributes :: [Attribute],
              schemaNotations :: [Notation]}
    deriving (Show, Eq)
parseSchema :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Schema
parseSchema el = XSD.Helpers.parseSequenceChildren "schema" el (((((((((((((((((((((((Schema <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "version" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "finalDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "blockDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "attributeFormDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "elementFormDefault" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "defaultAttributes" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "lang" el)) <*> XSD.Helpers.seqOptionalListComplex "include" parseInclude) <*> XSD.Helpers.seqOptionalListComplex "import" parseImport) <*> XSD.Helpers.seqOptionalListComplex "redefine" parseRedefine) <*> XSD.Helpers.seqOptionalListComplex "override" parseOverride) <*> XSD.Helpers.seqOptionalListComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "defaultOpenContent" parseDefaultOpenContent) <*> XSD.Helpers.seqOptionalListComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalListComplex "complexType" parseComplexType) <*> XSD.Helpers.seqOptionalListComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalListComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalListComplex "element" parseElement) <*> XSD.Helpers.seqOptionalListComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalListComplex "notation" parseNotation)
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
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "lang" x]) (schemaLang v)]) (concat [map renderInclude (schemaIncludes v),
                                                                                                                                         map renderImport (schemaImports v),
                                                                                                                                         map renderRedefine (schemaRedefines v),
                                                                                                                                         map renderOverride (schemaOverrides v),
                                                                                                                                         map renderAnnotation (schemaAnnotations v),
                                                                                                                                         maybe [] (\x -> [renderDefaultOpenContent x]) (schemaDefaultOpenContent v),
                                                                                                                                         map renderSimpleType (schemaSimpleTypes v),
                                                                                                                                         map renderComplexType (schemaComplexTypes v),
                                                                                                                                         map renderGroup (schemaGroups v),
                                                                                                                                         map renderAttributeGroup (schemaAttributeGroups v),
                                                                                                                                         map renderElement (schemaElements v),
                                                                                                                                         map renderAttribute (schemaAttributes v),
                                                                                                                                         map renderNotation (schemaNotations v)])
instance XSD.Helpers.XSDParseable Schema
    where {parseXML = parseSchema; renderXML = renderSchema}
data AnyAttribute
    = AnyAttribute {anyAttributeId :: (Maybe T.Text),
                    anyAttributeNamespace :: (Maybe T.Text),
                    anyAttributeNotNamespace :: (Maybe T.Text),
                    anyAttributeProcessContents :: (Maybe T.Text),
                    anyAttributeNotQName :: (Maybe T.Text),
                    anyAttributeAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseAnyAttribute :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation AnyAttribute
parseAnyAttribute el = XSD.Helpers.parseSequenceChildren "anyAttribute" el ((((((AnyAttribute <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "namespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "processContents" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notQName" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderAnyAttribute :: AnyAttribute -> Data.XML.Types.Element
renderAnyAttribute v = XSD.Helpers.wrapElementAttrs "anyAttribute" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (anyAttributeId v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "namespace" x]) (anyAttributeNamespace v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "notNamespace" x]) (anyAttributeNotNamespace v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "processContents" x]) (anyAttributeProcessContents v),
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "notQName" x]) (anyAttributeNotQName v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (anyAttributeAnnotation v)])
instance XSD.Helpers.XSDParseable AnyAttribute
    where {parseXML = parseAnyAttribute;
           renderXML = renderAnyAttribute}
data Assert
    = Assert {assertId :: (Maybe T.Text),
              assertTest :: (Maybe T.Text),
              assertXpathDefaultNamespace :: (Maybe T.Text),
              assertAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseAssert :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Assert
parseAssert el = XSD.Helpers.parseSequenceChildren "assert" el ((((Assert <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "test" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderAssert :: Assert -> Data.XML.Types.Element
renderAssert v = XSD.Helpers.wrapElementAttrs "assert" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (assertId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "test" x]) (assertTest v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (assertXpathDefaultNamespace v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (assertAnnotation v)])
instance XSD.Helpers.XSDParseable Assert
    where {parseXML = parseAssert; renderXML = renderAssert}
data Alternative
    = Alternative {alternativeId :: (Maybe T.Text),
                   alternativeTest :: (Maybe T.Text),
                   alternativeType :: (Maybe T.Text),
                   alternativeXpathDefaultNamespace :: (Maybe T.Text),
                   alternativeSimpleType :: (Maybe SimpleType),
                   alternativeComplexType :: (Maybe ComplexType)}
    deriving (Show, Eq)
parseAlternative :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Alternative
parseAlternative el = XSD.Helpers.parseSequenceChildren "alternative" el ((((((Alternative <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "test" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalComplex "complexType" parseComplexType)
renderAlternative :: Alternative -> Data.XML.Types.Element
renderAlternative v = XSD.Helpers.wrapElementAttrs "alternative" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (alternativeId v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "test" x]) (alternativeTest v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (alternativeType v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (alternativeXpathDefaultNamespace v)]) (concat [maybe [] (\x -> [renderSimpleType x]) (alternativeSimpleType v),
                                                                                                                                                                                          maybe [] (\x -> [renderComplexType x]) (alternativeComplexType v)])
instance XSD.Helpers.XSDParseable Alternative
    where {parseXML = parseAlternative; renderXML = renderAlternative}
data Extension
    = Extension {extensionId :: (Maybe T.Text),
                 extensionBase :: T.Text,
                 extensionOpenContent :: (Maybe OpenContent),
                 extensionGroup :: (Maybe Group),
                 extensionAll :: (Maybe All),
                 extensionChoice :: (Maybe Choice),
                 extensionSequence :: (Maybe Sequence),
                 extensionAttributes :: [Attribute],
                 extensionAttributeGroups :: [AttributeGroup],
                 extensionAnyAttribute :: (Maybe AnyAttribute),
                 extensionAsserts :: [Assert]}
    deriving (Show, Eq)
parseExtension :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Extension
parseExtension el = XSD.Helpers.parseSequenceChildren "extension" el (((((((((((Extension <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "base" el)) <*> XSD.Helpers.seqOptionalComplex "openContent" parseOpenContent) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalComplex "all" parseAll) <*> XSD.Helpers.seqOptionalComplex "choice" parseChoice) <*> XSD.Helpers.seqOptionalComplex "sequence" parseSequence) <*> XSD.Helpers.seqOptionalListComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalListComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalComplex "anyAttribute" parseAnyAttribute) <*> XSD.Helpers.seqOptionalListComplex "assert" parseAssert)
renderExtension :: Extension -> Data.XML.Types.Element
renderExtension v = XSD.Helpers.wrapElementAttrs "extension" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (extensionId v),
                                                                      [XSD.Helpers.mkAttr "base" (extensionBase v)]]) (concat [maybe [] (\x -> [renderOpenContent x]) (extensionOpenContent v),
                                                                                                                               maybe [] (\x -> [renderGroup x]) (extensionGroup v),
                                                                                                                               maybe [] (\x -> [renderAll x]) (extensionAll v),
                                                                                                                               maybe [] (\x -> [renderChoice x]) (extensionChoice v),
                                                                                                                               maybe [] (\x -> [renderSequence x]) (extensionSequence v),
                                                                                                                               map renderAttribute (extensionAttributes v),
                                                                                                                               map renderAttributeGroup (extensionAttributeGroups v),
                                                                                                                               maybe [] (\x -> [renderAnyAttribute x]) (extensionAnyAttribute v),
                                                                                                                               map renderAssert (extensionAsserts v)])
instance XSD.Helpers.XSDParseable Extension
    where {parseXML = parseExtension; renderXML = renderExtension}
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
data ComplexType
    = ComplexType {complexTypeId :: (Maybe T.Text),
                   complexTypeMixed :: (Maybe Bool),
                   complexTypeAbstract :: (Maybe Bool),
                   complexTypeFinal :: (Maybe T.Text),
                   complexTypeBlock :: (Maybe T.Text),
                   complexTypeDefaultAttributesApply :: (Maybe Bool),
                   complexTypeName :: (Maybe T.Text),
                   complexTypeAnnotation :: (Maybe Annotation),
                   complexTypeSimpleContent :: (Maybe SimpleContent),
                   complexTypeComplexContent :: (Maybe ComplexContent),
                   complexTypeOpenContent :: (Maybe OpenContent),
                   complexTypeGroup :: (Maybe Group),
                   complexTypeAll :: (Maybe All),
                   complexTypeChoice :: (Maybe Choice),
                   complexTypeSequence :: (Maybe Sequence),
                   complexTypeAttributes :: [Attribute],
                   complexTypeAttributeGroups :: [AttributeGroup],
                   complexTypeAnyAttribute :: (Maybe AnyAttribute),
                   complexTypeAsserts :: [Assert]}
    deriving (Show, Eq)
parseComplexType :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation ComplexType
parseComplexType el = XSD.Helpers.parseSequenceChildren "complexType" el (((((((((((((((((((ComplexType <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "mixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "abstract" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "final" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "block" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "defaultAttributesApply" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleContent" parseSimpleContent) <*> XSD.Helpers.seqOptionalComplex "complexContent" parseComplexContent) <*> XSD.Helpers.seqOptionalComplex "openContent" parseOpenContent) <*> XSD.Helpers.seqOptionalComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalComplex "all" parseAll) <*> XSD.Helpers.seqOptionalComplex "choice" parseChoice) <*> XSD.Helpers.seqOptionalComplex "sequence" parseSequence) <*> XSD.Helpers.seqOptionalListComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalListComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalComplex "anyAttribute" parseAnyAttribute) <*> XSD.Helpers.seqOptionalListComplex "assert" parseAssert)
renderComplexType :: ComplexType -> Data.XML.Types.Element
renderComplexType v = XSD.Helpers.wrapElementAttrs "complexType" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (complexTypeId v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "mixed" (XSD.Helpers.renderXsBool x)]) (complexTypeMixed v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "abstract" (XSD.Helpers.renderXsBool x)]) (complexTypeAbstract v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "final" x]) (complexTypeFinal v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "block" x]) (complexTypeBlock v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "defaultAttributesApply" (XSD.Helpers.renderXsBool x)]) (complexTypeDefaultAttributesApply v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (complexTypeName v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (complexTypeAnnotation v),
                                                                                                                                                        maybe [] (\x -> [renderSimpleContent x]) (complexTypeSimpleContent v),
                                                                                                                                                        maybe [] (\x -> [renderComplexContent x]) (complexTypeComplexContent v),
                                                                                                                                                        maybe [] (\x -> [renderOpenContent x]) (complexTypeOpenContent v),
                                                                                                                                                        maybe [] (\x -> [renderGroup x]) (complexTypeGroup v),
                                                                                                                                                        maybe [] (\x -> [renderAll x]) (complexTypeAll v),
                                                                                                                                                        maybe [] (\x -> [renderChoice x]) (complexTypeChoice v),
                                                                                                                                                        maybe [] (\x -> [renderSequence x]) (complexTypeSequence v),
                                                                                                                                                        map renderAttribute (complexTypeAttributes v),
                                                                                                                                                        map renderAttributeGroup (complexTypeAttributeGroups v),
                                                                                                                                                        maybe [] (\x -> [renderAnyAttribute x]) (complexTypeAnyAttribute v),
                                                                                                                                                        map renderAssert (complexTypeAsserts v)])
instance XSD.Helpers.XSDParseable ComplexType
    where {parseXML = parseComplexType; renderXML = renderComplexType}
data Element
    = Element {elementId :: (Maybe T.Text),
               elementType :: (Maybe T.Text),
               elementSubstitutionGroup :: (Maybe T.Text),
               elementDefault :: (Maybe T.Text),
               elementFixed :: (Maybe T.Text),
               elementNillable :: (Maybe Bool),
               elementAbstract :: (Maybe Bool),
               elementFinal :: (Maybe T.Text),
               elementBlock :: (Maybe T.Text),
               elementForm :: (Maybe T.Text),
               elementTargetNamespace :: (Maybe T.Text),
               elementRef :: (Maybe T.Text),
               elementMinOccurs :: (Maybe T.Text),
               elementMaxOccurs :: (Maybe T.Text),
               elementName :: (Maybe T.Text),
               elementAnnotation :: (Maybe Annotation),
               elementSimpleType :: (Maybe SimpleType),
               elementComplexType :: (Maybe ComplexType),
               elementAlternatives :: [Alternative],
               elementUniques :: [Unique],
               elementKeys :: [Key],
               elementKeyrefs :: [Keyref]}
    deriving (Show, Eq)
parseElement :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Element
parseElement el = XSD.Helpers.parseSequenceChildren "element" el ((((((((((((((((((((((Element <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "substitutionGroup" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "default" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "fixed" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "nillable" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "abstract" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "final" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "block" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "form" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalComplex "complexType" parseComplexType) <*> XSD.Helpers.seqOptionalListComplex "alternative" parseAlternative) <*> XSD.Helpers.seqOptionalListComplex "unique" parseUnique) <*> XSD.Helpers.seqOptionalListComplex "key" parseKey) <*> XSD.Helpers.seqOptionalListComplex "keyref" parseKeyref)
renderElement :: Element -> Data.XML.Types.Element
renderElement v = XSD.Helpers.wrapElementAttrs "element" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (elementId v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (elementType v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "substitutionGroup" x]) (elementSubstitutionGroup v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "default" x]) (elementDefault v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" x]) (elementFixed v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "nillable" (XSD.Helpers.renderXsBool x)]) (elementNillable v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "abstract" (XSD.Helpers.renderXsBool x)]) (elementAbstract v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "final" x]) (elementFinal v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "block" x]) (elementBlock v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "form" x]) (elementForm v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "targetNamespace" x]) (elementTargetNamespace v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (elementRef v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (elementMinOccurs v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (elementMaxOccurs v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (elementName v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (elementAnnotation v),
                                                                                                                                            maybe [] (\x -> [renderSimpleType x]) (elementSimpleType v),
                                                                                                                                            maybe [] (\x -> [renderComplexType x]) (elementComplexType v),
                                                                                                                                            map renderAlternative (elementAlternatives v),
                                                                                                                                            map renderUnique (elementUniques v),
                                                                                                                                            map renderKey (elementKeys v),
                                                                                                                                            map renderKeyref (elementKeyrefs v)])
instance XSD.Helpers.XSDParseable Element
    where {parseXML = parseElement; renderXML = renderElement}
data All
    = All {allId :: (Maybe T.Text),
           allName :: (Maybe T.Text),
           allRef :: (Maybe T.Text),
           allMinOccurs :: (Maybe T.Text),
           allMaxOccurs :: (Maybe T.Text),
           allAnnotation :: (Maybe Annotation),
           allElements :: [Element],
           allAnys :: [Any],
           allGroups :: [Group]}
    deriving (Show, Eq)
parseAll :: Data.XML.Types.Element -> XSD.Helpers.Validation All
parseAll el = XSD.Helpers.parseSequenceChildren "all" el (((((((((All <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalListComplex "element" parseElement) <*> XSD.Helpers.seqOptionalListComplex "any" parseAny) <*> XSD.Helpers.seqOptionalListComplex "group" parseGroup)
renderAll :: All -> Data.XML.Types.Element
renderAll v = XSD.Helpers.wrapElementAttrs "all" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (allId v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (allName v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (allRef v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (allMinOccurs v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (allMaxOccurs v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (allAnnotation v),
                                                                                                                                          map renderElement (allElements v),
                                                                                                                                          map renderAny (allAnys v),
                                                                                                                                          map renderGroup (allGroups v)])
instance XSD.Helpers.XSDParseable All
    where {parseXML = parseAll; renderXML = renderAll}
data Choice
    = Choice {choiceId :: (Maybe T.Text),
              choiceName :: (Maybe T.Text),
              choiceRef :: (Maybe T.Text),
              choiceMinOccurs :: (Maybe T.Text),
              choiceMaxOccurs :: (Maybe T.Text),
              choiceAnnotation :: (Maybe Annotation),
              choiceElements :: [Element],
              choiceGroups :: [Group],
              choiceChoices :: [Choice],
              choiceSequences :: [Sequence],
              choiceAnys :: [Any]}
    deriving (Show, Eq)
parseChoice :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Choice
parseChoice el = XSD.Helpers.parseSequenceChildren "choice" el (((((((((((Choice <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalListComplex "element" parseElement) <*> XSD.Helpers.seqOptionalListComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalListComplex "choice" parseChoice) <*> XSD.Helpers.seqOptionalListComplex "sequence" parseSequence) <*> XSD.Helpers.seqOptionalListComplex "any" parseAny)
renderChoice :: Choice -> Data.XML.Types.Element
renderChoice v = XSD.Helpers.wrapElementAttrs "choice" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (choiceId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (choiceName v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (choiceRef v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (choiceMinOccurs v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (choiceMaxOccurs v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (choiceAnnotation v),
                                                                                                                                                   map renderElement (choiceElements v),
                                                                                                                                                   map renderGroup (choiceGroups v),
                                                                                                                                                   map renderChoice (choiceChoices v),
                                                                                                                                                   map renderSequence (choiceSequences v),
                                                                                                                                                   map renderAny (choiceAnys v)])
instance XSD.Helpers.XSDParseable Choice
    where {parseXML = parseChoice; renderXML = renderChoice}
data Sequence
    = Sequence {sequenceId :: (Maybe T.Text),
                sequenceName :: (Maybe T.Text),
                sequenceRef :: (Maybe T.Text),
                sequenceMinOccurs :: (Maybe T.Text),
                sequenceMaxOccurs :: (Maybe T.Text),
                sequenceAnnotation :: (Maybe Annotation),
                sequenceElements :: [Element],
                sequenceGroups :: [Group],
                sequenceChoices :: [Choice],
                sequenceSequences :: [Sequence],
                sequenceAnys :: [Any]}
    deriving (Show, Eq)
parseSequence :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Sequence
parseSequence el = XSD.Helpers.parseSequenceChildren "sequence" el (((((((((((Sequence <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalListComplex "element" parseElement) <*> XSD.Helpers.seqOptionalListComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalListComplex "choice" parseChoice) <*> XSD.Helpers.seqOptionalListComplex "sequence" parseSequence) <*> XSD.Helpers.seqOptionalListComplex "any" parseAny)
renderSequence :: Sequence -> Data.XML.Types.Element
renderSequence v = XSD.Helpers.wrapElementAttrs "sequence" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (sequenceId v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (sequenceName v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (sequenceRef v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (sequenceMinOccurs v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (sequenceMaxOccurs v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (sequenceAnnotation v),
                                                                                                                                                         map renderElement (sequenceElements v),
                                                                                                                                                         map renderGroup (sequenceGroups v),
                                                                                                                                                         map renderChoice (sequenceChoices v),
                                                                                                                                                         map renderSequence (sequenceSequences v),
                                                                                                                                                         map renderAny (sequenceAnys v)])
instance XSD.Helpers.XSDParseable Sequence
    where {parseXML = parseSequence; renderXML = renderSequence}
data Group
    = Group {groupId :: (Maybe T.Text),
             groupRef :: (Maybe T.Text),
             groupMinOccurs :: (Maybe T.Text),
             groupMaxOccurs :: (Maybe T.Text),
             groupName :: (Maybe T.Text),
             groupAnnotation :: (Maybe Annotation),
             groupAll :: (Maybe All),
             groupChoice :: (Maybe Choice),
             groupSequence :: (Maybe Sequence)}
    deriving (Show, Eq)
parseGroup :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Group
parseGroup el = XSD.Helpers.parseSequenceChildren "group" el (((((((((Group <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "all" parseAll) <*> XSD.Helpers.seqOptionalComplex "choice" parseChoice) <*> XSD.Helpers.seqOptionalComplex "sequence" parseSequence)
renderGroup :: Group -> Data.XML.Types.Element
renderGroup v = XSD.Helpers.wrapElementAttrs "group" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (groupId v),
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (groupRef v),
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (groupMinOccurs v),
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (groupMaxOccurs v),
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (groupName v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (groupAnnotation v),
                                                                                                                                      maybe [] (\x -> [renderAll x]) (groupAll v),
                                                                                                                                      maybe [] (\x -> [renderChoice x]) (groupChoice v),
                                                                                                                                      maybe [] (\x -> [renderSequence x]) (groupSequence v)])
instance XSD.Helpers.XSDParseable Group
    where {parseXML = parseGroup; renderXML = renderGroup}
data Any
    = Any {anyId :: (Maybe T.Text),
           anyNamespace :: (Maybe T.Text),
           anyNotNamespace :: (Maybe T.Text),
           anyProcessContents :: (Maybe T.Text),
           anyNotQName :: (Maybe T.Text),
           anyMinOccurs :: (Maybe T.Text),
           anyMaxOccurs :: (Maybe T.Text),
           anyAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseAny :: Data.XML.Types.Element -> XSD.Helpers.Validation Any
parseAny el = XSD.Helpers.parseSequenceChildren "any" el ((((((((Any <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "namespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "processContents" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "notQName" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minOccurs" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxOccurs" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderAny :: Any -> Data.XML.Types.Element
renderAny v = XSD.Helpers.wrapElementAttrs "any" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (anyId v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "namespace" x]) (anyNamespace v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "notNamespace" x]) (anyNotNamespace v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "processContents" x]) (anyProcessContents v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "notQName" x]) (anyNotQName v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "minOccurs" x]) (anyMinOccurs v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "maxOccurs" x]) (anyMaxOccurs v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (anyAnnotation v)])
instance XSD.Helpers.XSDParseable Any
    where {parseXML = parseAny; renderXML = renderAny}
data Attribute
    = Attribute {attributeId :: (Maybe T.Text),
                 attributeType :: (Maybe T.Text),
                 attributeUse :: (Maybe T.Text),
                 attributeDefault :: (Maybe T.Text),
                 attributeFixed :: (Maybe T.Text),
                 attributeForm :: (Maybe T.Text),
                 attributeTargetNamespace :: (Maybe T.Text),
                 attributeRef :: (Maybe T.Text),
                 attributeName :: (Maybe T.Text),
                 attributeInheritable :: (Maybe Bool),
                 attributeAnnotation :: (Maybe Annotation),
                 attributeSimpleType :: (Maybe SimpleType)}
    deriving (Show, Eq)
parseAttribute :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Attribute
parseAttribute el = XSD.Helpers.parseSequenceChildren "attribute" el ((((((((((((Attribute <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "type" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "use" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "default" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "fixed" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "form" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "targetNamespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "inheritable" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType)
renderAttribute :: Attribute -> Data.XML.Types.Element
renderAttribute v = XSD.Helpers.wrapElementAttrs "attribute" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (attributeId v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "type" x]) (attributeType v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "use" x]) (attributeUse v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "default" x]) (attributeDefault v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" x]) (attributeFixed v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "form" x]) (attributeForm v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "targetNamespace" x]) (attributeTargetNamespace v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (attributeRef v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (attributeName v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "inheritable" (XSD.Helpers.renderXsBool x)]) (attributeInheritable v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (attributeAnnotation v),
                                                                                                                                                                                           maybe [] (\x -> [renderSimpleType x]) (attributeSimpleType v)])
instance XSD.Helpers.XSDParseable Attribute
    where {parseXML = parseAttribute; renderXML = renderAttribute}
data AttributeGroup
    = AttributeGroup {attributeGroupId :: (Maybe T.Text),
                      attributeGroupRef :: (Maybe T.Text),
                      attributeGroupName :: (Maybe T.Text),
                      attributeGroupAnnotation :: (Maybe Annotation),
                      attributeGroupAttributes :: [Attribute],
                      attributeGroupAttributeGroups :: [AttributeGroup],
                      attributeGroupAnyAttribute :: (Maybe AnyAttribute)}
    deriving (Show, Eq)
parseAttributeGroup :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation AttributeGroup
parseAttributeGroup el = XSD.Helpers.parseSequenceChildren "attributeGroup" el (((((((AttributeGroup <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalListComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalListComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalComplex "anyAttribute" parseAnyAttribute)
renderAttributeGroup :: AttributeGroup -> Data.XML.Types.Element
renderAttributeGroup v = XSD.Helpers.wrapElementAttrs "attributeGroup" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (attributeGroupId v),
                                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (attributeGroupRef v),
                                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (attributeGroupName v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (attributeGroupAnnotation v),
                                                                                                                                                                 map renderAttribute (attributeGroupAttributes v),
                                                                                                                                                                 map renderAttributeGroup (attributeGroupAttributeGroups v),
                                                                                                                                                                 maybe [] (\x -> [renderAnyAttribute x]) (attributeGroupAnyAttribute v)])
instance XSD.Helpers.XSDParseable AttributeGroup
    where {parseXML = parseAttributeGroup;
           renderXML = renderAttributeGroup}
data Include
    = Include {includeId :: (Maybe T.Text),
               includeSchemaLocation :: T.Text,
               includeAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseInclude :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Include
parseInclude el = XSD.Helpers.parseSequenceChildren "include" el (((Include <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderInclude :: Include -> Data.XML.Types.Element
renderInclude v = XSD.Helpers.wrapElementAttrs "include" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (includeId v),
                                                                  [XSD.Helpers.mkAttr "schemaLocation" (includeSchemaLocation v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (includeAnnotation v)])
instance XSD.Helpers.XSDParseable Include
    where {parseXML = parseInclude; renderXML = renderInclude}
data Redefine
    = Redefine {redefineSchemaLocation :: T.Text,
                redefineId :: (Maybe T.Text),
                redefineAnnotations :: [Annotation],
                redefineSimpleTypes :: [SimpleType],
                redefineComplexTypes :: [ComplexType],
                redefineGroups :: [Group],
                redefineAttributeGroups :: [AttributeGroup]}
    deriving (Show, Eq)
parseRedefine :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Redefine
parseRedefine el = XSD.Helpers.parseSequenceChildren "redefine" el (((((((Redefine <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqOptionalListComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalListComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalListComplex "complexType" parseComplexType) <*> XSD.Helpers.seqOptionalListComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalListComplex "attributeGroup" parseAttributeGroup)
renderRedefine :: Redefine -> Data.XML.Types.Element
renderRedefine v = XSD.Helpers.wrapElementAttrs "redefine" (concat [[XSD.Helpers.mkAttr "schemaLocation" (redefineSchemaLocation v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (redefineId v)]) (concat [map renderAnnotation (redefineAnnotations v),
                                                                                                                                           map renderSimpleType (redefineSimpleTypes v),
                                                                                                                                           map renderComplexType (redefineComplexTypes v),
                                                                                                                                           map renderGroup (redefineGroups v),
                                                                                                                                           map renderAttributeGroup (redefineAttributeGroups v)])
instance XSD.Helpers.XSDParseable Redefine
    where {parseXML = parseRedefine; renderXML = renderRedefine}
data Override
    = Override {overrideSchemaLocation :: T.Text,
                overrideId :: (Maybe T.Text),
                overrideAnnotation :: (Maybe Annotation),
                overrideSimpleTypes :: [SimpleType],
                overrideComplexTypes :: [ComplexType],
                overrideGroups :: [Group],
                overrideAttributeGroups :: [AttributeGroup],
                overrideElements :: [Element],
                overrideAttributes :: [Attribute],
                overrideNotations :: [Notation]}
    deriving (Show, Eq)
parseOverride :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Override
parseOverride el = XSD.Helpers.parseSequenceChildren "override" el ((((((((((Override <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "schemaLocation" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalListComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalListComplex "complexType" parseComplexType) <*> XSD.Helpers.seqOptionalListComplex "group" parseGroup) <*> XSD.Helpers.seqOptionalListComplex "attributeGroup" parseAttributeGroup) <*> XSD.Helpers.seqOptionalListComplex "element" parseElement) <*> XSD.Helpers.seqOptionalListComplex "attribute" parseAttribute) <*> XSD.Helpers.seqOptionalListComplex "notation" parseNotation)
renderOverride :: Override -> Data.XML.Types.Element
renderOverride v = XSD.Helpers.wrapElementAttrs "override" (concat [[XSD.Helpers.mkAttr "schemaLocation" (overrideSchemaLocation v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (overrideId v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (overrideAnnotation v),
                                                                                                                                           map renderSimpleType (overrideSimpleTypes v),
                                                                                                                                           map renderComplexType (overrideComplexTypes v),
                                                                                                                                           map renderGroup (overrideGroups v),
                                                                                                                                           map renderAttributeGroup (overrideAttributeGroups v),
                                                                                                                                           map renderElement (overrideElements v),
                                                                                                                                           map renderAttribute (overrideAttributes v),
                                                                                                                                           map renderNotation (overrideNotations v)])
instance XSD.Helpers.XSDParseable Override
    where {parseXML = parseOverride; renderXML = renderOverride}
data Import
    = Import {importId :: (Maybe T.Text),
              importNamespace :: (Maybe T.Text),
              importSchemaLocation :: (Maybe T.Text),
              importAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseImport :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Import
parseImport el = XSD.Helpers.parseSequenceChildren "import" el ((((Import <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "namespace" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "schemaLocation" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderImport :: Import -> Data.XML.Types.Element
renderImport v = XSD.Helpers.wrapElementAttrs "import" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (importId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "namespace" x]) (importNamespace v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "schemaLocation" x]) (importSchemaLocation v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (importAnnotation v)])
instance XSD.Helpers.XSDParseable Import
    where {parseXML = parseImport; renderXML = renderImport}
data Selector
    = Selector {selectorId :: (Maybe T.Text),
                selectorXpath :: T.Text,
                selectorXpathDefaultNamespace :: (Maybe T.Text),
                selectorAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseSelector :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Selector
parseSelector el = XSD.Helpers.parseSequenceChildren "selector" el ((((Selector <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "xpath" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderSelector :: Selector -> Data.XML.Types.Element
renderSelector v = XSD.Helpers.wrapElementAttrs "selector" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (selectorId v),
                                                                    [XSD.Helpers.mkAttr "xpath" (selectorXpath v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (selectorXpathDefaultNamespace v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (selectorAnnotation v)])
instance XSD.Helpers.XSDParseable Selector
    where {parseXML = parseSelector; renderXML = renderSelector}
data Field
    = Field {fieldId :: (Maybe T.Text),
             fieldXpath :: T.Text,
             fieldXpathDefaultNamespace :: (Maybe T.Text),
             fieldAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseField :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Field
parseField el = XSD.Helpers.parseSequenceChildren "field" el ((((Field <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "xpath" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderField :: Field -> Data.XML.Types.Element
renderField v = XSD.Helpers.wrapElementAttrs "field" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (fieldId v),
                                                              [XSD.Helpers.mkAttr "xpath" (fieldXpath v)],
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (fieldXpathDefaultNamespace v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (fieldAnnotation v)])
instance XSD.Helpers.XSDParseable Field
    where {parseXML = parseField; renderXML = renderField}
data Unique
    = Unique {uniqueId :: (Maybe T.Text),
              uniqueName :: (Maybe T.Text),
              uniqueRef :: (Maybe T.Text),
              uniqueSelector :: (Maybe Selector),
              uniqueFields :: [Field]}
    deriving (Show, Eq)
parseUnique :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Unique
parseUnique el = XSD.Helpers.parseSequenceChildren "unique" el (((((Unique <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqOptionalComplex "selector" parseSelector) <*> XSD.Helpers.seqOptionalListComplex "field" parseField)
renderUnique :: Unique -> Data.XML.Types.Element
renderUnique v = XSD.Helpers.wrapElementAttrs "unique" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (uniqueId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (uniqueName v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (uniqueRef v)]) (concat [maybe [] (\x -> [renderSelector x]) (uniqueSelector v),
                                                                                                                                       map renderField (uniqueFields v)])
instance XSD.Helpers.XSDParseable Unique
    where {parseXML = parseUnique; renderXML = renderUnique}
data Key
    = Key {keyId :: (Maybe T.Text),
           keyName :: (Maybe T.Text),
           keyRef :: (Maybe T.Text),
           keySelector :: (Maybe Selector),
           keyFields :: [Field]}
    deriving (Show, Eq)
parseKey :: Data.XML.Types.Element -> XSD.Helpers.Validation Key
parseKey el = XSD.Helpers.parseSequenceChildren "key" el (((((Key <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqOptionalComplex "selector" parseSelector) <*> XSD.Helpers.seqOptionalListComplex "field" parseField)
renderKey :: Key -> Data.XML.Types.Element
renderKey v = XSD.Helpers.wrapElementAttrs "key" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (keyId v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (keyName v),
                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (keyRef v)]) (concat [maybe [] (\x -> [renderSelector x]) (keySelector v),
                                                                                                                              map renderField (keyFields v)])
instance XSD.Helpers.XSDParseable Key
    where {parseXML = parseKey; renderXML = renderKey}
data Keyref
    = Keyref {keyrefId :: (Maybe T.Text),
              keyrefName :: (Maybe T.Text),
              keyrefRef :: (Maybe T.Text),
              keyrefRefer :: (Maybe T.Text),
              keyrefSelector :: (Maybe Selector),
              keyrefFields :: [Field]}
    deriving (Show, Eq)
parseKeyref :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Keyref
parseKeyref el = XSD.Helpers.parseSequenceChildren "keyref" el ((((((Keyref <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "refer" el)) <*> XSD.Helpers.seqOptionalComplex "selector" parseSelector) <*> XSD.Helpers.seqOptionalListComplex "field" parseField)
renderKeyref :: Keyref -> Data.XML.Types.Element
renderKeyref v = XSD.Helpers.wrapElementAttrs "keyref" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (keyrefId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (keyrefName v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (keyrefRef v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "refer" x]) (keyrefRefer v)]) (concat [maybe [] (\x -> [renderSelector x]) (keyrefSelector v),
                                                                                                                                           map renderField (keyrefFields v)])
instance XSD.Helpers.XSDParseable Keyref
    where {parseXML = parseKeyref; renderXML = renderKeyref}
data Notation
    = Notation {notationId :: (Maybe T.Text),
                notationName :: T.Text,
                notationPublic :: (Maybe T.Text),
                notationSystem :: (Maybe T.Text),
                notationAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseNotation :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Notation
parseNotation el = XSD.Helpers.parseSequenceChildren "notation" el (((((Notation <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "public" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "system" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderNotation :: Notation -> Data.XML.Types.Element
renderNotation v = XSD.Helpers.wrapElementAttrs "notation" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (notationId v),
                                                                    [XSD.Helpers.mkAttr "name" (notationName v)],
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "public" x]) (notationPublic v),
                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "system" x]) (notationSystem v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (notationAnnotation v)])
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
                     documentationLang :: (Maybe T.Text)}
    deriving (Show, Eq)
parseDocumentation :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation Documentation
parseDocumentation el = XSD.Helpers.parseSequenceChildren "documentation" el ((Documentation <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "source" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "lang" el))
renderDocumentation :: Documentation -> Data.XML.Types.Element
renderDocumentation v = XSD.Helpers.wrapElementAttrs "documentation" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "source" x]) (documentationSource v),
                                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "lang" x]) (documentationLang v)]) []
instance XSD.Helpers.XSDParseable Documentation
    where {parseXML = parseDocumentation;
           renderXML = renderDocumentation}
data Annotation
    = Annotation {annotationId :: (Maybe T.Text),
                  annotationAppinfos :: [Appinfo],
                  annotationDocumentations :: [Documentation]}
    deriving (Show, Eq)
parseAnnotation :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation Annotation
parseAnnotation el = XSD.Helpers.parseSequenceChildren "annotation" el (((Annotation <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqOptionalListComplex "appinfo" parseAppinfo) <*> XSD.Helpers.seqOptionalListComplex "documentation" parseDocumentation)
renderAnnotation :: Annotation -> Data.XML.Types.Element
renderAnnotation v = XSD.Helpers.wrapElementAttrs "annotation" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (annotationId v)]) (concat [map renderAppinfo (annotationAppinfos v),
                                                                                                                                                 map renderDocumentation (annotationDocumentations v)])
instance XSD.Helpers.XSDParseable Annotation
    where {parseXML = parseAnnotation; renderXML = renderAnnotation}
data SimpleType
    = SimpleType {simpleTypeId :: (Maybe T.Text),
                  simpleTypeFinal :: (Maybe T.Text),
                  simpleTypeName :: (Maybe T.Text),
                  simpleTypeAnnotation :: (Maybe Annotation),
                  simpleTypeRestriction :: (Maybe Restriction),
                  simpleTypeList :: (Maybe List),
                  simpleTypeUnion :: (Maybe Union)}
    deriving (Show, Eq)
parseSimpleType :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation SimpleType
parseSimpleType el = XSD.Helpers.parseSequenceChildren "simpleType" el (((((((SimpleType <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "final" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation) <*> XSD.Helpers.seqOptionalComplex "restriction" parseRestriction) <*> XSD.Helpers.seqOptionalComplex "list" parseList) <*> XSD.Helpers.seqOptionalComplex "union" parseUnion)
renderSimpleType :: SimpleType -> Data.XML.Types.Element
renderSimpleType v = XSD.Helpers.wrapElementAttrs "simpleType" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (simpleTypeId v),
                                                                        maybe [] (\x -> [XSD.Helpers.mkAttr "final" x]) (simpleTypeFinal v),
                                                                        maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (simpleTypeName v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (simpleTypeAnnotation v),
                                                                                                                                                     maybe [] (\x -> [renderRestriction x]) (simpleTypeRestriction v),
                                                                                                                                                     maybe [] (\x -> [renderList x]) (simpleTypeList v),
                                                                                                                                                     maybe [] (\x -> [renderUnion x]) (simpleTypeUnion v)])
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
    = Restriction {restrictionId :: (Maybe T.Text),
                   restrictionBase :: (Maybe T.Text),
                   restrictionSimpleType :: (Maybe SimpleType),
                   restrictionFacets :: [T.Text]}
    deriving (Show, Eq)
parseRestriction :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Restriction
parseRestriction el = XSD.Helpers.parseSequenceChildren "restriction" el ((((Restriction <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "base" el)) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType) <*> XSD.Helpers.seqOptionalList "facet" Just)
renderRestriction :: Restriction -> Data.XML.Types.Element
renderRestriction v = XSD.Helpers.wrapElementAttrs "restriction" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (restrictionId v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "base" x]) (restrictionBase v)]) (concat [maybe [] (\x -> [renderSimpleType x]) (restrictionSimpleType v),
                                                                                                                                                        map (\x -> XSD.Helpers.textElement "facet" x) (restrictionFacets v)])
instance XSD.Helpers.XSDParseable Restriction
    where {parseXML = parseRestriction; renderXML = renderRestriction}
data List
    = List {listId :: (Maybe T.Text),
            listItemType :: (Maybe T.Text),
            listSimpleType :: (Maybe SimpleType)}
    deriving (Show, Eq)
parseList :: Data.XML.Types.Element -> XSD.Helpers.Validation List
parseList el = XSD.Helpers.parseSequenceChildren "list" el (((List <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "itemType" el)) <*> XSD.Helpers.seqOptionalComplex "simpleType" parseSimpleType)
renderList :: List -> Data.XML.Types.Element
renderList v = XSD.Helpers.wrapElementAttrs "list" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (listId v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "itemType" x]) (listItemType v)]) (concat [maybe [] (\x -> [renderSimpleType x]) (listSimpleType v)])
instance XSD.Helpers.XSDParseable List
    where {parseXML = parseList; renderXML = renderList}
data Union
    = Union {unionId :: (Maybe T.Text),
             unionMemberTypes :: (Maybe T.Text),
             unionSimpleTypes :: [SimpleType]}
    deriving (Show, Eq)
parseUnion :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Union
parseUnion el = XSD.Helpers.parseSequenceChildren "union" el (((Union <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "memberTypes" el)) <*> XSD.Helpers.seqOptionalListComplex "simpleType" parseSimpleType)
renderUnion :: Union -> Data.XML.Types.Element
renderUnion v = XSD.Helpers.wrapElementAttrs "union" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (unionId v),
                                                              maybe [] (\x -> [XSD.Helpers.mkAttr "memberTypes" x]) (unionMemberTypes v)]) (concat [map renderSimpleType (unionSimpleTypes v)])
instance XSD.Helpers.XSDParseable Union
    where {parseXML = parseUnion; renderXML = renderUnion}
data MinExclusive
    = MinExclusive {minExclusiveId :: (Maybe T.Text),
                    minExclusiveValue :: T.Text,
                    minExclusiveFixed :: (Maybe Bool),
                    minExclusiveAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseMinExclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MinExclusive
parseMinExclusive el = XSD.Helpers.parseSequenceChildren "minExclusive" el ((((MinExclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderMinExclusive :: MinExclusive -> Data.XML.Types.Element
renderMinExclusive v = XSD.Helpers.wrapElementAttrs "minExclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (minExclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (minExclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (minExclusiveFixed v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (minExclusiveAnnotation v)])
instance XSD.Helpers.XSDParseable MinExclusive
    where {parseXML = parseMinExclusive;
           renderXML = renderMinExclusive}
data MinInclusive
    = MinInclusive {minInclusiveId :: (Maybe T.Text),
                    minInclusiveValue :: T.Text,
                    minInclusiveFixed :: (Maybe Bool),
                    minInclusiveAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseMinInclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MinInclusive
parseMinInclusive el = XSD.Helpers.parseSequenceChildren "minInclusive" el ((((MinInclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderMinInclusive :: MinInclusive -> Data.XML.Types.Element
renderMinInclusive v = XSD.Helpers.wrapElementAttrs "minInclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (minInclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (minInclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (minInclusiveFixed v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (minInclusiveAnnotation v)])
instance XSD.Helpers.XSDParseable MinInclusive
    where {parseXML = parseMinInclusive;
           renderXML = renderMinInclusive}
data MaxExclusive
    = MaxExclusive {maxExclusiveId :: (Maybe T.Text),
                    maxExclusiveValue :: T.Text,
                    maxExclusiveFixed :: (Maybe Bool),
                    maxExclusiveAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseMaxExclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MaxExclusive
parseMaxExclusive el = XSD.Helpers.parseSequenceChildren "maxExclusive" el ((((MaxExclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderMaxExclusive :: MaxExclusive -> Data.XML.Types.Element
renderMaxExclusive v = XSD.Helpers.wrapElementAttrs "maxExclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (maxExclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (maxExclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (maxExclusiveFixed v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (maxExclusiveAnnotation v)])
instance XSD.Helpers.XSDParseable MaxExclusive
    where {parseXML = parseMaxExclusive;
           renderXML = renderMaxExclusive}
data MaxInclusive
    = MaxInclusive {maxInclusiveId :: (Maybe T.Text),
                    maxInclusiveValue :: T.Text,
                    maxInclusiveFixed :: (Maybe Bool),
                    maxInclusiveAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseMaxInclusive :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation MaxInclusive
parseMaxInclusive el = XSD.Helpers.parseSequenceChildren "maxInclusive" el ((((MaxInclusive <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderMaxInclusive :: MaxInclusive -> Data.XML.Types.Element
renderMaxInclusive v = XSD.Helpers.wrapElementAttrs "maxInclusive" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (maxInclusiveId v),
                                                                            [XSD.Helpers.mkAttr "value" (maxInclusiveValue v)],
                                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (maxInclusiveFixed v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (maxInclusiveAnnotation v)])
instance XSD.Helpers.XSDParseable MaxInclusive
    where {parseXML = parseMaxInclusive;
           renderXML = renderMaxInclusive}
data TotalDigits
    = TotalDigits {totalDigitsId :: (Maybe T.Text),
                   totalDigitsFixed :: (Maybe Bool),
                   totalDigitsValue :: T.Text,
                   totalDigitsAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseTotalDigits :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation TotalDigits
parseTotalDigits el = XSD.Helpers.parseSequenceChildren "totalDigits" el ((((TotalDigits <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderTotalDigits :: TotalDigits -> Data.XML.Types.Element
renderTotalDigits v = XSD.Helpers.wrapElementAttrs "totalDigits" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (totalDigitsId v),
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (totalDigitsFixed v),
                                                                          [XSD.Helpers.mkAttr "value" (totalDigitsValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (totalDigitsAnnotation v)])
instance XSD.Helpers.XSDParseable TotalDigits
    where {parseXML = parseTotalDigits; renderXML = renderTotalDigits}
data FractionDigits
    = FractionDigits {fractionDigitsId :: (Maybe T.Text),
                      fractionDigitsFixed :: (Maybe Bool),
                      fractionDigitsValue :: T.Text,
                      fractionDigitsAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseFractionDigits :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation FractionDigits
parseFractionDigits el = XSD.Helpers.parseSequenceChildren "fractionDigits" el ((((FractionDigits <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderFractionDigits :: FractionDigits -> Data.XML.Types.Element
renderFractionDigits v = XSD.Helpers.wrapElementAttrs "fractionDigits" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (fractionDigitsId v),
                                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (fractionDigitsFixed v),
                                                                                [XSD.Helpers.mkAttr "value" (fractionDigitsValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (fractionDigitsAnnotation v)])
instance XSD.Helpers.XSDParseable FractionDigits
    where {parseXML = parseFractionDigits;
           renderXML = renderFractionDigits}
data Length
    = Length {lengthId :: (Maybe T.Text),
              lengthFixed :: (Maybe Bool),
              lengthValue :: T.Text,
              lengthAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseLength :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Length
parseLength el = XSD.Helpers.parseSequenceChildren "length" el ((((Length <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderLength :: Length -> Data.XML.Types.Element
renderLength v = XSD.Helpers.wrapElementAttrs "length" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (lengthId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (lengthFixed v),
                                                                [XSD.Helpers.mkAttr "value" (lengthValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (lengthAnnotation v)])
instance XSD.Helpers.XSDParseable Length
    where {parseXML = parseLength; renderXML = renderLength}
data MinLength
    = MinLength {minLengthId :: (Maybe T.Text),
                 minLengthFixed :: (Maybe Bool),
                 minLengthValue :: T.Text,
                 minLengthAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseMinLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MinLength
parseMinLength el = XSD.Helpers.parseSequenceChildren "minLength" el ((((MinLength <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderMinLength :: MinLength -> Data.XML.Types.Element
renderMinLength v = XSD.Helpers.wrapElementAttrs "minLength" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (minLengthId v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (minLengthFixed v),
                                                                      [XSD.Helpers.mkAttr "value" (minLengthValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (minLengthAnnotation v)])
instance XSD.Helpers.XSDParseable MinLength
    where {parseXML = parseMinLength; renderXML = renderMinLength}
data MaxLength
    = MaxLength {maxLengthId :: (Maybe T.Text),
                 maxLengthFixed :: (Maybe Bool),
                 maxLengthValue :: T.Text,
                 maxLengthAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseMaxLength :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation MaxLength
parseMaxLength el = XSD.Helpers.parseSequenceChildren "maxLength" el ((((MaxLength <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderMaxLength :: MaxLength -> Data.XML.Types.Element
renderMaxLength v = XSD.Helpers.wrapElementAttrs "maxLength" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (maxLengthId v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (maxLengthFixed v),
                                                                      [XSD.Helpers.mkAttr "value" (maxLengthValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (maxLengthAnnotation v)])
instance XSD.Helpers.XSDParseable MaxLength
    where {parseXML = parseMaxLength; renderXML = renderMaxLength}
data Enumeration
    = Enumeration {enumerationId :: (Maybe T.Text),
                   enumerationValue :: T.Text,
                   enumerationFixed :: (Maybe Bool),
                   enumerationAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseEnumeration :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Enumeration
parseEnumeration el = XSD.Helpers.parseSequenceChildren "enumeration" el ((((Enumeration <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderEnumeration :: Enumeration -> Data.XML.Types.Element
renderEnumeration v = XSD.Helpers.wrapElementAttrs "enumeration" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (enumerationId v),
                                                                          [XSD.Helpers.mkAttr "value" (enumerationValue v)],
                                                                          maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (enumerationFixed v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (enumerationAnnotation v)])
instance XSD.Helpers.XSDParseable Enumeration
    where {parseXML = parseEnumeration; renderXML = renderEnumeration}
data WhiteSpace
    = WhiteSpace {whiteSpaceId :: (Maybe T.Text),
                  whiteSpaceFixed :: (Maybe Bool),
                  whiteSpaceValue :: T.Text,
                  whiteSpaceAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseWhiteSpace :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation WhiteSpace
parseWhiteSpace el = XSD.Helpers.parseSequenceChildren "whiteSpace" el ((((WhiteSpace <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderWhiteSpace :: WhiteSpace -> Data.XML.Types.Element
renderWhiteSpace v = XSD.Helpers.wrapElementAttrs "whiteSpace" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (whiteSpaceId v),
                                                                        maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (whiteSpaceFixed v),
                                                                        [XSD.Helpers.mkAttr "value" (whiteSpaceValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (whiteSpaceAnnotation v)])
instance XSD.Helpers.XSDParseable WhiteSpace
    where {parseXML = parseWhiteSpace; renderXML = renderWhiteSpace}
data Pattern
    = Pattern {patternId :: (Maybe T.Text),
               patternFixed :: (Maybe Bool),
               patternValue :: T.Text,
               patternAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parsePattern :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Pattern
parsePattern el = XSD.Helpers.parseSequenceChildren "pattern" el ((((Pattern <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderPattern :: Pattern -> Data.XML.Types.Element
renderPattern v = XSD.Helpers.wrapElementAttrs "pattern" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (patternId v),
                                                                  maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (patternFixed v),
                                                                  [XSD.Helpers.mkAttr "value" (patternValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (patternAnnotation v)])
instance XSD.Helpers.XSDParseable Pattern
    where {parseXML = parsePattern; renderXML = renderPattern}
data Assertion
    = Assertion {assertionId :: (Maybe T.Text),
                 assertionTest :: (Maybe T.Text),
                 assertionXpathDefaultNamespace :: (Maybe T.Text),
                 assertionAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseAssertion :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Assertion
parseAssertion el = XSD.Helpers.parseSequenceChildren "assertion" el ((((Assertion <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "test" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "xpathDefaultNamespace" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderAssertion :: Assertion -> Data.XML.Types.Element
renderAssertion v = XSD.Helpers.wrapElementAttrs "assertion" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (assertionId v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "test" x]) (assertionTest v),
                                                                      maybe [] (\x -> [XSD.Helpers.mkAttr "xpathDefaultNamespace" x]) (assertionXpathDefaultNamespace v)]) (concat [maybe [] (\x -> [renderAnnotation x]) (assertionAnnotation v)])
instance XSD.Helpers.XSDParseable Assertion
    where {parseXML = parseAssertion; renderXML = renderAssertion}
data ExplicitTimezone
    = ExplicitTimezone {explicitTimezoneId :: (Maybe T.Text),
                        explicitTimezoneFixed :: (Maybe Bool),
                        explicitTimezoneValue :: T.Text,
                        explicitTimezoneAnnotation :: (Maybe Annotation)}
    deriving (Show, Eq)
parseExplicitTimezone :: Data.XML.Types.Element ->
                         XSD.Helpers.Validation ExplicitTimezone
parseExplicitTimezone el = XSD.Helpers.parseSequenceChildren "explicitTimezone" el ((((ExplicitTimezone <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttrAs "fixed" XSD.Helpers.parseXsBool el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "value" el)) <*> XSD.Helpers.seqOptionalComplex "annotation" parseAnnotation)
renderExplicitTimezone :: ExplicitTimezone ->
                          Data.XML.Types.Element
renderExplicitTimezone v = XSD.Helpers.wrapElementAttrs "explicitTimezone" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (explicitTimezoneId v),
                                                                                    maybe [] (\x -> [XSD.Helpers.mkAttr "fixed" (XSD.Helpers.renderXsBool x)]) (explicitTimezoneFixed v),
                                                                                    [XSD.Helpers.mkAttr "value" (explicitTimezoneValue v)]]) (concat [maybe [] (\x -> [renderAnnotation x]) (explicitTimezoneAnnotation v)])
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
