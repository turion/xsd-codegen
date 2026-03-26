{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DisambiguateRecordFields #-}

-- | Code generator that takes 'GeneratedXSDSchema.Schema' and produces
-- Haskell source code.  Internally converts to 'BootstrapSchema' types
-- and delegates to "XSD.Generate".
module XSD.Generate1
  ( genFromSchema
  , generateHaskellCode
  , flattenSchema
  , XSD.Generate.FlatElement(..)
  , XSD.Generate.FlatChild(..)
  , XSD.Generate.FlatAttr(..)
  ) where

import qualified XSD.GeneratedXSDSchema as G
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
--  Schema conversion: GeneratedXSDSchema -> BootstrapSchema
-- =========================================================

convertSchema :: G.Schema -> B.Schema
convertSchema s = B.Schema
  { B.schemaTargetNamespace = G.schemaTargetNamespace (s :: G.Schema)
  , B.schemaVersion = G.schemaVersion (s :: G.Schema)
  , B.schemaFinalDefault = G.schemaFinalDefault (s :: G.Schema)
  , B.schemaBlockDefault = G.schemaBlockDefault (s :: G.Schema)
  , B.schemaAttributeFormDefault = G.schemaAttributeFormDefault (s :: G.Schema)
  , B.schemaElementFormDefault = G.schemaElementFormDefault (s :: G.Schema)
  , B.schemaDefaultAttributes = G.schemaDefaultAttributes (s :: G.Schema)
  , B.schemaXpathDefaultNamespace = G.schemaXpathDefaultNamespace (s :: G.Schema)
  , B.schemaId = G.schemaId (s :: G.Schema)
  , B.schemaLang = G.schema (s :: G.Schema)  -- BUG: empty-string attr name maps to "lang"
  , B.schemaChildren = concat
      [ map (B.SCInclude . convertInclude)         (G.schemaIncludes s)
      , map (B.SCImport . convertImport)           (G.schemaImports s)
      , map (B.SCRedefine . convertRedefine)       (G.schemaRedefines s)
      , map (B.SCOverride . convertOverride)       (G.schemaOverrides s)
      , map (B.SCAnnotation . convertAnnotation)   (G.schemaAnnotations s)
      , map (B.SCSimpleType . convertSimpleType)   (G.schemaSimpleTypes s)
      , map (B.SCComplexType . convertComplexType) (G.schemaComplexTypes s)
      , map (B.SCGroup . convertGroup)             (G.schemaGroups s)
      , map (B.SCAttributeGroup . convertAttributeGroup) (G.schemaAttributeGroups s)
      , map (B.SCElement . convertElement)         (G.schemaElements s)
      , map (B.SCAttribute . convertAttribute)     (G.schemaAttributes s)
      , map (B.SCNotation . convertNotation)       (G.schemaNotations s)
      ]
  }

-- =========================================================
--  Element
-- =========================================================

convertElement :: G.Element -> B.Element
convertElement e = B.Element
  { B.elementName = Just (G.elementName (e :: G.Element))
  , B.elementRef = Nothing       -- topLevelElement has no ref
  , B.elementType = G.elementType (e :: G.Element)
  , B.elementSubstitutionGroup = G.elementSubstitutionGroup e
  , B.elementMinOccurs = Nothing -- topLevelElement has no minOccurs
  , B.elementMaxOccurs = Nothing -- topLevelElement has no maxOccurs
  , B.elementDefault = G.elementDefault (e :: G.Element)
  , B.elementFixed = G.elementFixed (e :: G.Element)
  , B.elementNillable = fmap boolToText (G.elementNillable e)
  , B.elementAbstract = fmap boolToText (G.elementAbstract e)
  , B.elementFinal = G.elementFinal (e :: G.Element)
  , B.elementBlock = G.elementBlock (e :: G.Element)
  , B.elementForm = Nothing      -- topLevelElement has no form
  , B.elementTargetNamespace = Nothing  -- topLevelElement has no targetNamespace
  , B.elementId = G.elementId (e :: G.Element)
  , B.elementAnnotation = Just (convertAnnotation (G.elementAnnotation (e :: G.Element)))
  , B.elementSimpleType = fmap convertSimpleType (G.elementSimpleType e)
  , B.elementComplexType = fmap convertComplexType (G.elementComplexType e)
  , B.elementAlternatives = map convertAltType (G.elementAlternatives e)
  , B.elementKeys = map convertKey (G.elementKeys e)
  , B.elementKeyrefs = map convertKeyRef (G.elementKeyrefs e)
  , B.elementUniques = map convertUnique (G.elementUniques e)
  }

-- =========================================================
--  Complex Type
-- =========================================================

convertComplexType :: G.ComplexType -> B.ComplexType
convertComplexType ct = B.ComplexType
  { B.complexTypeName = Just (G.complexTypeName (ct :: G.ComplexType))
  , B.complexTypeMixed = fmap boolToText (G.complexTypeMixed ct)
  , B.complexTypeAbstract = fmap boolToText (G.complexTypeAbstract ct)
  , B.complexTypeFinal = G.complexTypeFinal (ct :: G.ComplexType)
  , B.complexTypeBlock = G.complexTypeBlock (ct :: G.ComplexType)
  , B.complexTypeDefaultAttributesApply = fmap boolToText (G.complexTypeDefaultAttributesApply ct)
  , B.complexTypeId = G.complexTypeId (ct :: G.ComplexType)
  , B.complexTypeAnnotation = Just (convertAnnotation (G.complexTypeAnnotation (ct :: G.ComplexType)))
  , B.complexTypeContent =
      case (G.complexTypeSimpleContent ct, G.complexTypeComplexContent ct) of
        (Just sc, _) -> Just (B.CTSimpleContent (convertSimpleContent sc))
        (_, Just cc) -> Just (B.CTComplexContent (convertComplexContent cc))
        _ -> convertDirectContent ct
  , B.complexTypeAttrDecls = concat
      [ map (B.AOAttribute . convertAttribute) (G.complexTypeAttributes ct)
      , map (\ag -> B.AOAttributeGroupRef (G.attributeGroupName (ag :: G.AttributeGroup))) (G.complexTypeAttributeGroups ct)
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
    (_, _, _, Just g)  -> Just (B.CTDirect (B.CMGroupRef (G.groupName (g :: G.Group)) Nothing Nothing))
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
  , G.restrictionFacets = []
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
  { B.extensionBase = G.extensionBase e
  , B.extensionId = G.extensionId (e :: G.Extension)
  , B.extensionAnnotation = Nothing
  , B.extensionOpenContent = Just (convertOpenContent (G.extensionOpenContent e))
  , B.extensionContentModel =
      case ( G.extensionSequence e
           , G.extensionChoice e
           , G.extensionAll e
           , G.extensionGroup e
           ) of
        (Just sq, _, _, _) -> Just (B.CMSequence (convertSequence sq))
        (_, Just ch, _, _) -> Just (B.CMChoice (convertChoice ch))
        (_, _, Just al, _) -> Just (B.CMAll (convertAll al))
        (_, _, _, Just g)  -> Just (B.CMGroupRef (G.groupName (g :: G.Group)) Nothing Nothing)
        _                  -> Nothing
  , B.extensionAttrDecls = concat
      [ map (B.AOAttribute . convertAttribute) (G.extensionAttributes e)
      , map (\ag -> B.AOAttributeGroupRef (G.attributeGroupName (ag :: G.AttributeGroup))) (G.extensionAttributeGroups e)
      ]
  , B.extensionAnyAttribute = Nothing  -- BUG: anyAttribute is required in G, but we'd need to check if it's meaningful
  , B.extensionAssertions = []  -- BUG: asserts missing
  }

convertRestriction :: G.Restriction -> B.Restriction
convertRestriction r = B.Restriction
  { B.restrictionBase = G.restrictionBase (r :: G.Restriction)
  , B.restrictionId = G.restrictionId (r :: G.Restriction)
  , B.restrictionAnnotation = Nothing
  , B.restrictionOpenContent = Nothing  -- BUG: missing
  , B.restrictionContentModel = Nothing -- BUG: missing
  , B.restrictionSimpleType = Nothing   -- BUG: simpleType is Text not SimpleType
  , B.restrictionFacets = []            -- BUG: facet is Text not [Facet]
  , B.restrictionAttrDecls = []         -- BUG: missing
  , B.restrictionAnyAttribute = Nothing -- BUG: missing
  , B.restrictionAssertions = []        -- BUG: missing
  }

-- =========================================================
--  Simple Type
-- =========================================================

convertSimpleType :: G.SimpleType -> B.SimpleType
convertSimpleType st = B.SimpleType
  { B.simpleTypeName = Just (G.simpleTypeName (st :: G.SimpleType))
  , B.simpleTypeFinal = G.simpleTypeFinal (st :: G.SimpleType)
  , B.simpleTypeId = G.simpleTypeId (st :: G.SimpleType)
  , B.simpleTypeAnnotation = Nothing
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
  , B.simpleRestrictionSimpleType = Nothing -- BUG: simpleType is Text
  , B.simpleRestrictionFacets = []          -- BUG: facet is Text
  }

convertList :: G.List -> B.List
convertList l = B.List
  { B.listItemType = G.listItemType (l :: G.List)
  , B.listId = G.listId (l :: G.List)
  , B.listAnnotation = Nothing
  , B.listSimpleType = Nothing  -- BUG: simpleType is Text
  }

convertUnion :: G.Union -> B.Union
convertUnion u = B.Union
  { B.unionMemberTypes = G.unionMemberTypes u
  , B.unionId = G.unionId (u :: G.Union)
  , B.unionAnnotation = Nothing
  , B.unionSimpleTypes = []  -- BUG: simpleTypes are [Text] not [SimpleType]
  }

-- =========================================================
--  Attribute / AttributeGroup
-- =========================================================

convertAttribute :: G.Attribute -> B.Attribute
convertAttribute a = B.Attribute
  { B.attributeName = Just (G.attributeName (a :: G.Attribute))
  , B.attributeRef = Nothing     -- topLevelAttribute has no ref
  , B.attributeType = G.attributeType (a :: G.Attribute)
  , B.attributeUse = Nothing     -- topLevelAttribute has no use
  , B.attributeDefault = G.attributeDefault (a :: G.Attribute)
  , B.attributeFixed = G.attributeFixed (a :: G.Attribute)
  , B.attributeForm = Nothing    -- topLevelAttribute has no form
  , B.attributeTargetNamespace = Nothing  -- topLevelAttribute has no targetNamespace
  , B.attributeInheritable = fmap boolToText (G.attributeInheritable a)
  , B.attributeId = G.attributeId (a :: G.Attribute)
  , B.attributeAnnotation = Nothing
  , B.attributeSimpleType = fmap convertSimpleType (G.attributeSimpleType a)
  }

convertAttributeGroup :: G.AttributeGroup -> B.AttributeGroup
convertAttributeGroup ag = B.AttributeGroup
  { B.attributeGroupName = Just (G.attributeGroupName (ag :: G.AttributeGroup))
  , B.attributeGroupRef = Nothing
  , B.attributeGroupId = G.attributeGroupId (ag :: G.AttributeGroup)
  , B.attributeGroupAnnotation = Nothing
  , B.attributeGroupContent = B.AttributeGroupContent
      (map (B.AOAttribute . convertAttribute) (G.attributeGroupAttributes ag))
      Nothing  -- BUG: anyAttribute is required in G
  }

-- =========================================================
--  Content model elements
-- =========================================================

convertSequence :: G.Sequence -> B.Sequence
convertSequence sq = B.Sequence
  { B.sequenceMinOccurs = Nothing -- BUG: missing
  , B.sequenceMaxOccurs = Nothing -- BUG: missing
  , B.sequenceId = Nothing        -- BUG: missing
  , B.sequenceAnnotation = Nothing
  , B.sequenceChildren = concat
      [ map (B.SElement . convertElement) (G.sequenceElements sq)
      , map (\g -> B.SGroupRef (G.groupName (g :: G.Group)) Nothing Nothing) (G.sequenceGroups sq)
      , map (B.SAny . convertAny) (G.sequenceAnys sq)
      , map (B.SChoice . convertChoice) (G.sequenceChoices sq)
      , map (B.SSequence . convertSequence) (G.sequenceSequences sq)
      ]
  }

convertChoice :: G.Choice -> B.Choice
convertChoice ch = B.Choice
  { B.choiceMinOccurs = Nothing -- BUG: missing
  , B.choiceMaxOccurs = Nothing -- BUG: missing
  , B.choiceId = Nothing        -- BUG: missing
  , B.choiceAnnotation = Nothing
  , B.choiceChildren = concat
      [ map (B.CElement . convertElement) (G.choiceElements ch)
      , map (\g -> B.CGroupRef (G.groupName (g :: G.Group)) Nothing Nothing) (G.choiceGroups ch)
      , map (B.CSequence . convertSequence) (G.choiceSequences ch)
      , map (B.CChoice . convertChoice) (G.choiceChoices ch)
      , map (B.CAny . convertAny) (G.choiceAnys ch)
      ]
  }

convertAll :: G.All -> B.All
convertAll al = B.All
  { B.allMinOccurs = G.allMinOccurs (al :: G.All)
  , B.allMaxOccurs = G.allMaxOccurs (al :: G.All)
  , B.allId = Nothing            -- BUG: missing
  , B.allAnnotation = Nothing
  , B.allChildren = concat
      [ map (B.AElement . convertElement) (G.allElements al)
      , map (B.AAny . convertAny) (G.allAnys al)
      , map (\g -> B.AGroupRef (G.groupName (g :: G.Group)) Nothing Nothing) (G.allGroups al)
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
  , B.anyNotQName = G.anyNotQName a
  , B.anyMinOccurs = G.anyMinOccurs a
  , B.anyMaxOccurs = G.anyMaxOccurs a
  , B.anyId = G.anyId (a :: G.Any)
  , B.anyAnnotation = Nothing
  }

convertAnyAttribute :: G.AnyAttribute -> B.AnyAttribute
convertAnyAttribute aa = B.AnyAttribute
  { B.anyAttributeNamespace = G.anyAttributeNamespace aa
  , B.anyAttributeNotNamespace = G.anyAttributeNotNamespace aa
  , B.anyAttributeProcessContents = G.anyAttributeProcessContents aa
  , B.anyAttributeNotQName = G.anyAttributeNotQName aa
  , B.anyAttributeId = G.anyAttributeId (aa :: G.AnyAttribute)
  , B.anyAttributeAnnotation = Nothing
  }

-- =========================================================
--  Group
-- =========================================================

convertGroup :: G.Group -> B.Group
convertGroup g = B.Group
  { B.groupName = Just (G.groupName (g :: G.Group))
  , B.groupRef = Nothing
  , B.groupMinOccurs = Nothing
  , B.groupMaxOccurs = Nothing
  , B.groupId = G.groupId (g :: G.Group)
  , B.groupAnnotation = Nothing
  , B.groupContent =
      case (G.groupAll g, G.groupChoice g, G.groupSequence g) of
        (Just al, _, _) -> Just (B.GAll (convertAll al))
        (_, Just ch, _) -> Just (B.GChoice (convertChoice ch))
        (_, _, Just sq) -> Just (B.GSequence (convertSequence sq))
        _               -> Nothing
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
      [ map (B.SCAnnotation . convertAnnotation) (G.redefineAnnotations r)
      , map (B.SCSimpleType . convertSimpleType) (G.redefineSimpleTypes r)
      , map (B.SCComplexType . convertComplexType) (G.redefineComplexTypes r)
      , map (B.SCGroup . convertGroup) (G.redefineGroups r)
      , map (B.SCAttributeGroup . convertAttributeGroup) (G.redefineAttributeGroups r)
      ]
  }

convertOverride :: G.Override -> B.Override
convertOverride o = B.Override
  { B.overrideSchemaLocation = G.overrideSchemaLocation o
  , B.overrideId = G.overrideId (o :: G.Override)
  , B.overrideAnnotation = Nothing
  , B.overrideChildren = concat
      [ map (B.SCSimpleType . convertSimpleType) (G.overrideSimpleTypes o)
      , map (B.SCComplexType . convertComplexType) (G.overrideComplexTypes o)
      , map (B.SCGroup . convertGroup) (G.overrideGroups o)
      , map (B.SCAttributeGroup . convertAttributeGroup) (G.overrideAttributeGroups o)
      , map (B.SCElement . convertElement) (G.overrideElements o)
      , map (B.SCAttribute . convertAttribute) (G.overrideAttributes o)
      , map (B.SCNotation . convertNotation) (G.overrideNotations o)
      ]
  }

convertNotation :: G.Notation -> B.Notation
convertNotation n = B.Notation
  { B.notationName = G.notationName (n :: G.Notation)
  , B.notationPublic = G.notationPublic (n :: G.Notation)
  , B.notationSystem = G.notationSystem (n :: G.Notation)
  , B.notationId = G.notationId (n :: G.Notation)
  , B.notationAnnotation = Nothing
  }

-- =========================================================
--  OpenContent
-- =========================================================

convertOpenContent :: G.OpenContent -> B.OpenContent
convertOpenContent oc = B.OpenContent
  { B.openContentMode = G.openContentMode oc
  , B.openContentId = G.openContentId (oc :: G.OpenContent)
  , B.openContentAnnotation = Nothing
  , B.openContentAny = fmap convertAny (G.openContentAny oc)
  }

-- =========================================================
--  AltType
-- =========================================================

convertAltType :: G.Alternative -> B.AltType
convertAltType alt = B.AltType
  { B.altTypeTest = G.alternativeTest alt
  , B.altTypeType = G.alternativeType alt
  , B.altTypeXpathDefaultNamespace = G.alternativeXpathDefaultNamespace alt
  , B.altTypeId = G.alternativeId alt
  , B.altTypeAnnotation = Nothing
  , B.altTypeSimpleType = fmap convertSimpleType (G.alternativeSimpleType alt)
  , B.altTypeComplexType = fmap convertComplexType (G.alternativeComplexType alt)
  }

-- =========================================================
--  Helpers
-- =========================================================

boolToText :: Bool -> Text
boolToText True = "true"
boolToText False = "false"
