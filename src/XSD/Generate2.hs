{-# LANGUAGE OverloadedStrings #-}

-- | Code generator that takes 'GeneratedXSDSchema2.Schema' and produces
-- Haskell source code.  Internally converts to 'BootstrapSchema' types
-- and delegates to "XSD.Generate".
module XSD.Generate2
  ( genFromSchema
  , generateHaskellCode
  , flattenSchema
  , XSD.Generate.FlatElement(..)
  , XSD.Generate.FlatChild(..)
  , XSD.Generate.FlatAttr(..)
  ) where

import qualified XSD.GeneratedXSDSchema2 as G
import qualified XSD.BootstrapSchema as B
import qualified XSD.Generate
import Data.Text (Text)
import Language.Haskell.TH (Q, Dec)

-- =========================================================
--  Public API (mirrors XSD.Generate but takes G.Schema)
-- =========================================================

genFromSchema :: G.Schema -> Q [Dec]
genFromSchema = XSD.Generate.genFromSchema . convertSchema

generateHaskellCode :: String -> G.Schema -> Q Text
generateHaskellCode modName = XSD.Generate.generateHaskellCode modName . convertSchema

flattenSchema :: G.Schema -> [XSD.Generate.FlatElement]
flattenSchema = XSD.Generate.flattenSchema . convertSchema

-- =========================================================
--  Schema conversion: GeneratedXSDSchema2 -> BootstrapSchema
-- =========================================================

convertSchema :: G.Schema -> B.Schema
convertSchema s = B.Schema
  { B.schemaTargetNamespace = G.schemaTargetNamespace s
  , B.schemaVersion = G.schemaVersion s
  , B.schemaFinalDefault = G.schemaFinalDefault s
  , B.schemaBlockDefault = G.schemaBlockDefault s
  , B.schemaAttributeFormDefault = G.schemaAttributeFormDefault s
  , B.schemaElementFormDefault = G.schemaElementFormDefault s
  , B.schemaDefaultAttributes = G.schemaDefaultAttributes s
  , B.schemaXpathDefaultNamespace = G.schemaXpathDefaultNamespace s
  , B.schemaId = G.schemaId (s :: G.Schema)
  , B.schemaLang = G.schema s  -- the empty-string attr maps to xml:lang
  , B.schemaChildren = concat
      [ maybe [] (\x -> [B.SCInclude (convertInclude x)]) (G.schemaInclude s)
      , maybe [] (\x -> [B.SCImport (convertImport x)]) (G.schemaImport s)
      , maybe [] (\x -> [B.SCRedefine (convertRedefine x)]) (G.schemaRedefine s)
      , maybe [] (\x -> [B.SCOverride (convertOverride x)]) (G.schemaOverride s)
      , maybe [] (\x -> [B.SCAnnotation (convertAnnotation x)]) (G.schemaAnnotation s)
      , [B.SCDefaultOpenContent (convertDefaultOpenContent (G.schemaDefaultOpenContent s))]
      , maybe [] (\x -> [B.SCSimpleType (convertSimpleType x)]) (G.schemaSimpleType s)
      , maybe [] (\x -> [B.SCComplexType (convertComplexType x)]) (G.schemaComplexType s)
      , maybe [] (\x -> [B.SCGroup (convertGroup x)]) (G.schemaGroup s)
      , maybe [] (\x -> [B.SCAttributeGroup (convertAttributeGroup x)]) (G.schemaAttributeGroup s)
      , maybe [] (\x -> [B.SCElement (convertElement x)]) (G.schemaElement s)
      , maybe [] (\x -> [B.SCAttribute (convertAttribute x)]) (G.schemaAttribute s)
      , maybe [] (\x -> [B.SCNotation (convertNotation x)]) (G.schemaNotation s)
      ]
  }

-- =========================================================
--  Element
-- =========================================================

convertElement :: G.Element -> B.Element
convertElement e = B.Element
  { B.elementName = Nothing       -- G2 Element has no name field
  , B.elementRef = Nothing        -- G2 Element has no ref field
  , B.elementType = Nothing       -- G2 Element has no type field
  , B.elementSubstitutionGroup = G.elementSubstitutionGroup (e :: G.Element)
  , B.elementMinOccurs = Nothing  -- G2 Element has no minOccurs
  , B.elementMaxOccurs = Nothing  -- G2 Element has no maxOccurs
  , B.elementDefault = Nothing    -- G2 Element has no default
  , B.elementFixed = Nothing      -- G2 Element has no fixed
  , B.elementNillable = Nothing   -- G2 Element has no nillable
  , B.elementAbstract = G.elementAbstract (e :: G.Element)  -- Text not Bool in G2
  , B.elementFinal = G.elementFinal (e :: G.Element)
  , B.elementBlock = Nothing      -- G2 Element has no block
  , B.elementForm = Nothing
  , B.elementTargetNamespace = Nothing
  , B.elementId = Nothing         -- G2 Element has no id
  , B.elementAnnotation = Just (convertAnnotation (G.elementAnnotation (e :: G.Element)))
  , B.elementSimpleType = fmap convertSimpleType (G.elementSimpleType (e :: G.Element))
  , B.elementComplexType = Nothing  -- G2 has complexType :: Maybe Text, not ComplexType
  , B.elementAlternatives = map convertAltType (G.elementAlternatives e)
  , B.elementKeys = maybe [] (\k -> [convertKey k]) (G.elementKey e)
  , B.elementKeyrefs = maybe [] (\k -> [convertKeyRef k]) (G.elementKeyref e)
  , B.elementUniques = maybe [] (\u -> [convertUnique u]) (G.elementUnique e)
  }

-- =========================================================
--  Complex Type
-- =========================================================

convertComplexType :: G.ComplexType -> B.ComplexType
convertComplexType ct = B.ComplexType
  { B.complexTypeName = Just (G.complexTypeName (ct :: G.ComplexType))
  , B.complexTypeMixed = Nothing  -- G2 has no mixed
  , B.complexTypeAbstract = Nothing
  , B.complexTypeFinal = Nothing
  , B.complexTypeBlock = Nothing
  , B.complexTypeDefaultAttributesApply = Nothing
  , B.complexTypeId = Nothing
  , B.complexTypeAnnotation = Just (convertAnnotation (G.complexTypeAnnotation (ct :: G.ComplexType)))
  , B.complexTypeContent =
      case (G.complexTypeSimpleContent ct, G.complexTypeComplexContent ct) of
        (Just sc, _) -> Just (B.CTSimpleContent (convertSimpleContent sc))
        (_, Just cc) -> Just (B.CTComplexContent (convertComplexContent cc))
        _ -> convertDirectContent ct
  , B.complexTypeAttrDecls = concat
      [ maybe [] (\a -> [B.AOAttribute (convertAttribute a)]) (G.complexTypeAttribute ct)
      , maybe [] (\ag -> [B.AOAttributeGroupRef (G.attributeGroupRef ag)]) (G.complexTypeAttributeGroup ct)
      ]
  , B.complexTypeAnyAttribute = fmap convertAnyAttribute (G.complexTypeAnyAttribute ct)
  }

-- | Try to build a CTDirect content model from inline sequence/choice/all/group.
convertDirectContent :: G.ComplexType -> Maybe B.ComplexTypeContent
convertDirectContent ct =
  case ( G.complexTypeSequence ct
       , G.complexTypeChoice ct
       , G.complexTypeAll ct
       , G.complexTypeGroup ct
       ) of
    (Just sq, _, _, _) -> Just (B.CTDirect (B.CMSequence (convertSequence sq)))
    (_, Just ch, _, _) -> Just (B.CTDirect (B.CMChoice (convertChoice ch)))
    (_, _, Just al, _) -> Just (B.CTDirect (B.CMAll (convertAll al)))
    (_, _, _, Just g)  -> Just (B.CTDirect (B.CMGroupRef (G.groupRef g) Nothing Nothing))
    _                  -> Nothing

-- =========================================================
--  Simple Content / Complex Content
-- =========================================================

convertSimpleContent :: G.SimpleContent -> B.SimpleContent
convertSimpleContent sc = B.SimpleContent
  { B.simpleContentId = G.simpleContentId (sc :: G.SimpleContent)
  , B.simpleContentAnnotation = Nothing
  , B.simpleContentChild = case (G.simpleContentRestriction sc, G.simpleContentExtension sc) of
      (Just r, _) -> B.SCCRestriction (convertRestriction r)
      (_, Just e) -> B.SCCExtension (convertExtension e)
      _ -> B.SCCRestriction (convertRestriction defaultRestriction)
  }

defaultRestriction :: G.Restriction
defaultRestriction = G.Restriction
  { G.restrictionId = Nothing
  , G.restrictionBase = Nothing
  , G.restrictionSimpleType = Nothing
  , G.restrictionFacet = Nothing
  }

convertComplexContent :: G.ComplexContent -> B.ComplexContent
convertComplexContent cc = B.ComplexContent
  { B.complexContentMixed = fmap boolToText (G.complexContentMixed cc)
  , B.complexContentId = G.complexContentId (cc :: G.ComplexContent)
  , B.complexContentAnnotation = Nothing
  , B.complexContentChild = case (G.complexContentRestriction cc, G.complexContentExtension cc) of
      (Just r, _) -> B.CCCRestriction (convertRestriction r)
      (_, Just e) -> B.CCCExtension (convertExtension e)
      _ -> B.CCCRestriction (convertRestriction defaultRestriction)
  }

-- =========================================================
--  Extension / Restriction
-- =========================================================

convertExtension :: G.Extension -> B.Extension
convertExtension e = B.Extension
  { B.extensionBase = ""          -- G2 Extension has no base field
  , B.extensionId = Nothing       -- G2 Extension has no id
  , B.extensionAnnotation = Just (convertAnnotation (G.extensionAnnotation (e :: G.Extension)))
  , B.extensionOpenContent = Nothing  -- G2 Extension has no openContent
  , B.extensionContentModel = Nothing -- G2 Extension has no content model
  , B.extensionAttrDecls = concat
      [ maybe [] (\a -> [B.AOAttribute (convertAttribute a)]) (G.extensionAttribute e)
      , maybe [] (\ag -> [B.AOAttributeGroupRef (G.attributeGroupRef ag)]) (G.extensionAttributeGroup e)
      ]
  , B.extensionAnyAttribute = Just (convertAnyAttribute (G.extensionAnyAttribute e))
  , B.extensionAssertions = []
  }

convertRestriction :: G.Restriction -> B.Restriction
convertRestriction r = B.Restriction
  { B.restrictionBase = G.restrictionBase (r :: G.Restriction)
  , B.restrictionId = G.restrictionId (r :: G.Restriction)
  , B.restrictionAnnotation = Nothing
  , B.restrictionOpenContent = Nothing
  , B.restrictionContentModel = Nothing
  , B.restrictionSimpleType = Nothing
  , B.restrictionFacets = []
  , B.restrictionAttrDecls = []
  , B.restrictionAnyAttribute = Nothing
  , B.restrictionAssertions = []
  }

-- =========================================================
--  Simple Type
-- =========================================================

convertSimpleType :: G.SimpleType -> B.SimpleType
convertSimpleType st = B.SimpleType
  { B.simpleTypeName = Just (G.simpleTypeName (st :: G.SimpleType))
  , B.simpleTypeFinal = Nothing   -- G2 SimpleType has no final
  , B.simpleTypeId = Nothing      -- G2 SimpleType has no id
  , B.simpleTypeAnnotation = Just (convertAnnotation (G.simpleTypeAnnotation (st :: G.SimpleType)))
  , B.simpleTypeContent = case (G.simpleTypeRestriction st, G.simpleTypeList st, G.simpleTypeUnion st) of
      (Just r, _, _) -> B.STRestriction (convertSimpleRestriction r)
      (_, Just l, _) -> B.STList (convertList l)
      (_, _, Just u)  -> B.STUnion (convertUnion u)
      _ -> B.STRestriction (B.SimpleRestriction Nothing Nothing Nothing Nothing [])
  }

convertSimpleRestriction :: G.Restriction -> B.SimpleRestriction
convertSimpleRestriction r = B.SimpleRestriction
  { B.simpleRestrictionBase = G.restrictionBase (r :: G.Restriction)
  , B.simpleRestrictionId = G.restrictionId (r :: G.Restriction)
  , B.simpleRestrictionAnnotation = Nothing
  , B.simpleRestrictionSimpleType = Nothing
  , B.simpleRestrictionFacets = []
  }

convertList :: G.List -> B.List
convertList l = B.List
  { B.listItemType = G.listItemType (l :: G.List)
  , B.listId = G.listId (l :: G.List)
  , B.listAnnotation = Nothing
  , B.listSimpleType = Nothing
  }

convertUnion :: G.Union -> B.Union
convertUnion u = B.Union
  { B.unionMemberTypes = G.unionMemberTypes u
  , B.unionId = G.unionId (u :: G.Union)
  , B.unionAnnotation = Nothing
  , B.unionSimpleTypes = []
  }

-- =========================================================
--  Attribute / AttributeGroup
-- =========================================================

convertAttribute :: G.Attribute -> B.Attribute
convertAttribute a = B.Attribute
  { B.attributeName = G.attributeName (a :: G.Attribute)
  , B.attributeRef = G.attributeRef (a :: G.Attribute)
  , B.attributeType = G.attributeType (a :: G.Attribute)
  , B.attributeUse = G.attributeUse a
  , B.attributeDefault = G.attributeDefault (a :: G.Attribute)
  , B.attributeFixed = G.attributeFixed (a :: G.Attribute)
  , B.attributeForm = G.attributeForm a
  , B.attributeTargetNamespace = G.attributeTargetNamespace (a :: G.Attribute)
  , B.attributeInheritable = fmap boolToText (G.attributeInheritable a)
  , B.attributeId = G.attributeId (a :: G.Attribute)
  , B.attributeAnnotation = Nothing
  , B.attributeSimpleType = fmap convertSimpleType (G.attributeSimpleType a)
  }

convertAttributeGroup :: G.AttributeGroup -> B.AttributeGroup
convertAttributeGroup ag = B.AttributeGroup
  { B.attributeGroupName = G.attributeGroupName (ag :: G.AttributeGroup)
  , B.attributeGroupRef = Just (G.attributeGroupRef ag)
  , B.attributeGroupId = Nothing
  , B.attributeGroupAnnotation = Just (convertAnnotation (G.attributeGroupAnnotation (ag :: G.AttributeGroup)))
  , B.attributeGroupContent = B.AttributeGroupContent [] Nothing
  }

-- =========================================================
--  Content model elements
-- =========================================================

convertSequence :: G.Sequence -> B.Sequence
convertSequence sq = B.Sequence
  { B.sequenceMinOccurs = Nothing
  , B.sequenceMaxOccurs = Nothing
  , B.sequenceId = Nothing
  , B.sequenceAnnotation = Just (convertAnnotation (G.sequenceAnnotation (sq :: G.Sequence)))
  , B.sequenceChildren = concat
      [ maybe [] (\e -> [B.SElement (convertElement e)]) (G.sequenceElement sq)
      , maybe [] (\g -> [B.SGroupRef (G.groupRef g) Nothing Nothing]) (G.sequenceGroup sq)
      , maybe [] (\a -> [B.SAny (convertAny a)]) (G.sequenceAny sq)
      ]
  }

convertChoice :: G.Choice -> B.Choice
convertChoice ch = B.Choice
  { B.choiceMinOccurs = Nothing
  , B.choiceMaxOccurs = Nothing
  , B.choiceId = Nothing
  , B.choiceAnnotation = Just (convertAnnotation (G.choiceAnnotation (ch :: G.Choice)))
  , B.choiceChildren = concat
      [ maybe [] (\e -> [B.CElement (convertElement e)]) (G.choiceElement ch)
      , maybe [] (\g -> [B.CGroupRef (G.groupRef g) Nothing Nothing]) (G.choiceGroup ch)
      , maybe [] (\s -> [B.CSequence (convertSequence s)]) (G.choiceSequence ch)
      , maybe [] (\a -> [B.CAny (convertAny a)]) (G.choiceAny ch)
      ]
  }

convertAll :: G.All -> B.All
convertAll al = B.All
  { B.allMinOccurs = G.allMinOccurs (al :: G.All)
  , B.allMaxOccurs = G.allMaxOccurs (al :: G.All)
  , B.allId = Nothing
  , B.allAnnotation = Just (convertAnnotation (G.allAnnotation (al :: G.All)))
  , B.allChildren = concat
      [ maybe [] (\e -> [B.AElement (convertElement e)]) (G.allElement al)
      , maybe [] (\a -> [B.AAny (convertAny a)]) (G.allAny al)
      , maybe [] (\g -> [B.AGroupRef (G.groupRef g) Nothing Nothing]) (G.allGroup al)
      ]
  }

-- =========================================================
--  Any / AnyAttribute
-- =========================================================

convertAny :: G.Any -> B.Any
convertAny a = B.Any
  { B.anyNamespace = G.anyNamespace (a :: G.Any)
  , B.anyNotNamespace = G.anyNotNamespace a
  , B.anyProcessContents = G.anyProcessContents a
  , B.anyNotQName = Nothing    -- G2 Any has no notQName
  , B.anyMinOccurs = Nothing   -- G2 Any has no minOccurs
  , B.anyMaxOccurs = Nothing   -- G2 Any has no maxOccurs
  , B.anyId = G.anyId (a :: G.Any)
  , B.anyAnnotation = Just (convertAnnotation (G.anyAnnotation (a :: G.Any)))
  }

convertAnyAttribute :: G.AnyAttribute -> B.AnyAttribute
convertAnyAttribute aa = B.AnyAttribute
  { B.anyAttributeNamespace = G.anyAttributeNamespace aa
  , B.anyAttributeNotNamespace = G.anyAttributeNotNamespace aa
  , B.anyAttributeProcessContents = G.anyAttributeProcessContents aa
  , B.anyAttributeNotQName = G.anyAttributeNotQName aa
  , B.anyAttributeId = G.anyAttributeId (aa :: G.AnyAttribute)
  , B.anyAttributeAnnotation = Just (convertAnnotation (G.anyAttributeAnnotation (aa :: G.AnyAttribute)))
  }

-- =========================================================
--  Group
-- =========================================================

convertGroup :: G.Group -> B.Group
convertGroup g = B.Group
  { B.groupName = G.groupName (g :: G.Group)
  , B.groupRef = Just (G.groupRef g)
  , B.groupMinOccurs = Nothing
  , B.groupMaxOccurs = Nothing
  , B.groupId = Nothing
  , B.groupAnnotation = Just (convertAnnotation (G.groupAnnotation (g :: G.Group)))
  , B.groupContent = Nothing    -- G2 Group has no all/choice/sequence
  }

-- =========================================================
--  Annotation
-- =========================================================

convertAnnotation :: G.Annotation -> B.Annotation
convertAnnotation _ann = B.Annotation
  { B.annotationId = Nothing
  , B.annotationChildren = []
  }

-- =========================================================
--  Identity constraints
-- =========================================================

convertKey :: G.Key -> B.Key
convertKey k = B.Key
  { B.keyName = G.keyName (k :: G.Key)
  , B.keyRef = G.keyRef (k :: G.Key)
  , B.keyId = G.keyId (k :: G.Key)
  , B.keyAnnotation = Nothing
  , B.keySelector = Just (convertSelector (G.keySelector k))
  , B.keyFields = [convertField (G.keyField k)]
  }

convertKeyRef :: G.Keyref -> B.KeyRef
convertKeyRef kr = B.KeyRef
  { B.keyRefName = G.keyrefName kr
  , B.keyRefRefer = G.keyrefRefer kr
  , B.keyRefRef = G.keyrefRef kr
  , B.keyRefId = G.keyrefId (kr :: G.Keyref)
  , B.keyRefAnnotation = Nothing
  , B.keyRefSelector = Just (convertSelector (G.keyrefSelector kr))
  , B.keyRefFields = [convertField (G.keyrefField kr)]
  }

convertUnique :: G.Unique -> B.Unique
convertUnique u = B.Unique
  { B.uniqueName = G.uniqueName (u :: G.Unique)
  , B.uniqueRef = G.uniqueRef (u :: G.Unique)
  , B.uniqueId = G.uniqueId (u :: G.Unique)
  , B.uniqueAnnotation = Nothing
  , B.uniqueSelector = Just (convertSelector (G.uniqueSelector u))
  , B.uniqueFields = [convertField (G.uniqueField u)]
  }

convertSelector :: G.Selector -> B.Selector
convertSelector s = B.Selector
  { B.selectorXpath = G.selectorXpath s
  , B.selectorXpathDefaultNamespace = G.selectorXpathDefaultNamespace s
  , B.selectorId = G.selectorId (s :: G.Selector)
  , B.selectorAnnotation = Nothing
  }

convertField :: G.Field -> B.Field
convertField f = B.Field
  { B.fieldXpath = G.fieldXpath f
  , B.fieldXpathDefaultNamespace = G.fieldXpathDefaultNamespace f
  , B.fieldId = G.fieldId (f :: G.Field)
  , B.fieldAnnotation = Nothing
  }

-- =========================================================
--  Import / Include / Redefine / Override / Notation
-- =========================================================

convertImport :: G.Import -> B.Import
convertImport i = B.Import
  { B.importNamespace = G.importNamespace i
  , B.importSchemaLocation = G.importSchemaLocation i
  , B.importId = G.importId (i :: G.Import)
  , B.importAnnotation = Nothing
  }

convertInclude :: G.Include -> B.Include
convertInclude i = B.Include
  { B.includeSchemaLocation = G.includeSchemaLocation i
  , B.includeId = G.includeId (i :: G.Include)
  , B.includeAnnotation = Nothing
  }

convertRedefine :: G.Redefine -> B.Redefine
convertRedefine r = B.Redefine
  { B.redefineSchemaLocation = G.redefineSchemaLocation r
  , B.redefineId = G.redefineId (r :: G.Redefine)
  , B.redefineChildren = concat
      [ maybe [] (\x -> [B.SCAnnotation (convertAnnotation x)]) (G.redefineAnnotation r)
      , maybe [] (\x -> [B.SCSimpleType (convertSimpleType x)]) (G.redefineSimpleType r)
      , maybe [] (\x -> [B.SCComplexType (convertComplexType x)]) (G.redefineComplexType r)
      , maybe [] (\x -> [B.SCGroup (convertGroup x)]) (G.redefineGroup r)
      , maybe [] (\x -> [B.SCAttributeGroup (convertAttributeGroup x)]) (G.redefineAttributeGroup r)
      ]
  }

convertOverride :: G.Override -> B.Override
convertOverride o = B.Override
  { B.overrideSchemaLocation = G.overrideSchemaLocation o
  , B.overrideId = G.overrideId (o :: G.Override)
  , B.overrideAnnotation = Just (convertAnnotation (G.overrideAnnotation (o :: G.Override)))
  , B.overrideChildren = concat
      [ maybe [] (\x -> [B.SCSimpleType (convertSimpleType x)]) (G.overrideSimpleType o)
      , maybe [] (\x -> [B.SCComplexType (convertComplexType x)]) (G.overrideComplexType o)
      , maybe [] (\x -> [B.SCGroup (convertGroup x)]) (G.overrideGroup o)
      , maybe [] (\x -> [B.SCAttributeGroup (convertAttributeGroup x)]) (G.overrideAttributeGroup o)
      , maybe [] (\x -> [B.SCElement (convertElement x)]) (G.overrideElement o)
      , maybe [] (\x -> [B.SCAttribute (convertAttribute x)]) (G.overrideAttribute o)
      , maybe [] (\x -> [B.SCNotation (convertNotation x)]) (G.overrideNotation o)
      ]
  }

convertNotation :: G.Notation -> B.Notation
convertNotation n = B.Notation
  { B.notationName = G.notationName (n :: G.Notation)
  , B.notationPublic = G.notationPublic (n :: G.Notation)
  , B.notationSystem = G.notationSystem (n :: G.Notation)
  , B.notationId = G.notationId (n :: G.Notation)
  , B.notationAnnotation = Just (convertAnnotation (G.notationAnnotation (n :: G.Notation)))
  }

convertDefaultOpenContent :: G.DefaultOpenContent -> B.DefaultOpenContent
convertDefaultOpenContent d = B.DefaultOpenContent
  { B.defaultOpenContentAppliesToEmpty = fmap boolToText (G.defaultOpenContentAppliesToEmpty d)
  , B.defaultOpenContentMode = G.defaultOpenContentMode d
  , B.defaultOpenContentId = G.defaultOpenContentId (d :: G.DefaultOpenContent)
  , B.defaultOpenContentAnnotation = Nothing
  , B.defaultOpenContentAny = Just (convertAny (G.defaultOpenContentAny d))
  }

-- =========================================================
--  AltType
-- =========================================================

convertAltType :: G.Alternative -> B.AltType
convertAltType alt = B.AltType
  { B.altTypeTest = G.alternativeTest alt
  , B.altTypeType = G.alternativeType (alt :: G.Alternative)
  , B.altTypeXpathDefaultNamespace = G.alternativeXpathDefaultNamespace alt
  , B.altTypeId = G.alternativeId (alt :: G.Alternative)
  , B.altTypeAnnotation = Nothing
  , B.altTypeSimpleType = fmap convertSimpleType (G.alternativeSimpleType alt)
  , B.altTypeComplexType = Nothing  -- G2 has complexType :: Maybe Text, not ComplexType
  }

-- =========================================================
--  Helpers
-- =========================================================

boolToText :: Bool -> Text
boolToText True = "true"
boolToText False = "false"
