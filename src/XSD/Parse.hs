{-# LANGUAGE OverloadedStrings #-}

-- | Comprehensive XSD parser using xml-conduit cursors.
-- Parses the full set of XSD constructs used in XMLSchema.xsd.
module XSD.Parse
  ( parseSchema
  ) where

import qualified XSD.BootstrapSchema as XSD
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Maybe (listToMaybe, mapMaybe)

import Data.XML.Types (Name(..))
import Text.XML as XML (parseText, def, Node(..), nameLocalName, elementName)
import Text.XML.Cursor

-- =========================================================
--  Public API
-- =========================================================

-- | Parse a schema document from 'Text'.
parseSchema :: Text -> Either String XSD.Schema
parseSchema txt = case XML.parseText XML.def (TL.fromStrict txt) of
  Left e -> Left (show e)
  Right doc -> Right (cursorToSchema (fromDocument doc))

-- =========================================================
--  Utility
-- =========================================================

-- | Convert a local name to a Name (no namespace, no prefix).
toName :: Text -> Name
toName t = Name t Nothing Nothing

-- | Match any namespace for a given local name.
elementAny :: Text -> Axis
elementAny = laxElement

-- | Get an optional attribute.
optAttr :: Text -> Cursor -> Maybe Text
optAttr name c = listToMaybe (attribute (toName name) c)

-- | Get an optional attribute, stripping namespace prefix from its value.
optAttrStrip :: Text -> Cursor -> Maybe Text
optAttrStrip name c = listToMaybe (attribute (toName name) c) >>= stripPrefix

-- | Strip namespace prefix: "xs:foo" -> "foo", "foo" -> "foo"
stripPrefix :: Text -> Maybe Text
stripPrefix txt =
  let parts = T.splitOn ":" txt
  in case parts of
       [l]    -> Just l
       [_, l] -> Just l
       _      -> Nothing

-- | Get child cursors matching a local name.
childrenOf :: Text -> Cursor -> [Cursor]
childrenOf name c = c $/ elementAny name

-- | Get all child element cursors.
allChildElements :: Cursor -> [Cursor]
allChildElements c = c $/ anyElement

-- | Get the local name of a cursor node.
localNameOf :: Cursor -> Text
localNameOf c = case node c of
  XML.NodeElement e -> XML.nameLocalName (XML.elementName e)
  _                 -> ""

-- | Get the text content of a mixed-content element.
mixedContent :: Cursor -> Text
mixedContent c = T.concat $ c $// content

-- =========================================================
--  Schema
-- =========================================================

cursorToSchema :: Cursor -> XSD.Schema
cursorToSchema cur = XSD.Schema
  { XSD.schemaTargetNamespace = optAttr "targetNamespace" cur
  , XSD.schemaVersion = optAttr "version" cur
  , XSD.schemaFinalDefault = optAttr "finalDefault" cur
  , XSD.schemaBlockDefault = optAttr "blockDefault" cur
  , XSD.schemaAttributeFormDefault = optAttr "attributeFormDefault" cur
  , XSD.schemaElementFormDefault = optAttr "elementFormDefault" cur
  , XSD.schemaDefaultAttributes = optAttr "defaultAttributes" cur
  , XSD.schemaXpathDefaultNamespace = optAttr "xpathDefaultNamespace" cur
  , XSD.schemaId = optAttr "id" cur
  , XSD.schemaLang = listToMaybe (attribute "{http://www.w3.org/XML/1998/namespace}lang" cur)
  , XSD.schemaChildren = mapMaybe parseSchemaChild (allChildElements cur)
  }

parseSchemaChild :: Cursor -> Maybe XSD.SchemaChild
parseSchemaChild c = case localNameOf c of
  "element"            -> Just $ XSD.SCElement (parseElement c)
  "complexType"        -> Just $ XSD.SCComplexType (parseComplexType c)
  "simpleType"         -> Just $ XSD.SCSimpleType (parseSimpleType c)
  "group"              -> Just $ XSD.SCGroup (parseGroup c)
  "attributeGroup"     -> Just $ XSD.SCAttributeGroup (parseAttributeGroup c)
  "attribute"          -> Just $ XSD.SCAttribute (parseAttribute c)
  "notation"           -> Just $ XSD.SCNotation (parseNotation c)
  "annotation"         -> Just $ XSD.SCAnnotation (parseAnnotation c)
  "import"             -> Just $ XSD.SCImport (parseImport c)
  "include"            -> Just $ XSD.SCInclude (parseInclude c)
  "redefine"           -> Just $ XSD.SCRedefine (parseRedefine c)
  "override"           -> Just $ XSD.SCOverride (parseOverride c)
  "defaultOpenContent" -> Just $ XSD.SCDefaultOpenContent (parseDefaultOpenContent c)
  _                    -> Nothing  -- skip <script/> etc.

-- =========================================================
--  Element
-- =========================================================

parseElement :: Cursor -> XSD.Element
parseElement c = XSD.Element
  { XSD.elementName = optAttr "name" c
  , XSD.elementRef = optAttrStrip "ref" c
  , XSD.elementType = optAttrStrip "type" c
  , XSD.elementSubstitutionGroup = optAttr "substitutionGroup" c
  , XSD.elementMinOccurs = optAttr "minOccurs" c
  , XSD.elementMaxOccurs = optAttr "maxOccurs" c
  , XSD.elementDefault = optAttr "default" c
  , XSD.elementFixed = optAttr "fixed" c
  , XSD.elementNillable = optAttr "nillable" c
  , XSD.elementAbstract = optAttr "abstract" c
  , XSD.elementFinal = optAttr "final" c
  , XSD.elementBlock = optAttr "block" c
  , XSD.elementForm = optAttr "form" c
  , XSD.elementTargetNamespace = optAttr "targetNamespace" c
  , XSD.elementId = optAttr "id" c
  , XSD.elementAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.elementSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , XSD.elementComplexType = listToMaybe $ map parseComplexType (childrenOf "complexType" c)
  , XSD.elementAlternatives = map parseAltType (childrenOf "alternative" c)
  , XSD.elementKeys = map parseKey (childrenOf "key" c)
  , XSD.elementKeyrefs = map parseKeyRef (childrenOf "keyref" c)
  , XSD.elementUniques = map parseUnique (childrenOf "unique" c)
  }

-- =========================================================
--  Complex Type
-- =========================================================

parseComplexType :: Cursor -> XSD.ComplexType
parseComplexType c = XSD.ComplexType
  { XSD.complexTypeName = optAttr "name" c
  , XSD.complexTypeMixed = optAttr "mixed" c
  , XSD.complexTypeAbstract = optAttr "abstract" c
  , XSD.complexTypeFinal = optAttr "final" c
  , XSD.complexTypeBlock = optAttr "block" c
  , XSD.complexTypeDefaultAttributesApply = optAttr "defaultAttributesApply" c
  , XSD.complexTypeId = optAttr "id" c
  , XSD.complexTypeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.complexTypeContent = parseComplexTypeContent c
  }

parseComplexTypeContent :: Cursor -> Maybe XSD.ComplexTypeContent
parseComplexTypeContent c
  | not (null (childrenOf "simpleContent" c)) =
      Just $ XSD.CTSimpleContent (parseSimpleContent (head (childrenOf "simpleContent" c)))
  | not (null (childrenOf "complexContent" c)) =
      Just $ XSD.CTComplexContent (parseComplexContent (head (childrenOf "complexContent" c)))
  | otherwise =
      -- Direct content model (shorthand for complexContent restriction of anyType)
      let cm = parseContentModelFromChildren c
          attrs = parseAttrDecls c
          anyAttr = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
          asserts = map parseFacetGeneric (childrenOf "assert" c)
      in if cm == Nothing && null attrs && anyAttr == Nothing && null asserts
         then Nothing
         else Just $ XSD.CTDirect $ buildContentModelDirect cm attrs anyAttr asserts

-- When a complexType has direct children (not via complexContent/simpleContent),
-- this is shorthand. We store it as-is since Generate.hs will interpret it.
buildContentModelDirect :: Maybe XSD.ContentModel -> [XSD.AttrOrAttrGroup] -> Maybe XSD.AnyAttribute -> [XSD.Facet] -> XSD.ContentModel
buildContentModelDirect mcm _attrs _anyAttr _asserts = case mcm of
  Just cm -> cm
  Nothing -> XSD.CMSequence (XSD.Sequence Nothing Nothing Nothing Nothing [])

-- =========================================================
--  Simple Content
-- =========================================================

parseSimpleContent :: Cursor -> XSD.SimpleContent
parseSimpleContent c = XSD.SimpleContent
  { XSD.simpleContentId = optAttr "id" c
  , XSD.simpleContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.simpleContentChild = parseSimpleContentChild c
  }

parseSimpleContentChild :: Cursor -> XSD.SimpleContentChild
parseSimpleContentChild c
  | not (null (childrenOf "restriction" c)) =
      XSD.SCCRestriction (parseRestriction (head (childrenOf "restriction" c)))
  | not (null (childrenOf "extension" c)) =
      XSD.SCCExtension (parseExtension (head (childrenOf "extension" c)))
  | otherwise = error "simpleContent must have restriction or extension child"

-- =========================================================
--  Complex Content
-- =========================================================

parseComplexContent :: Cursor -> XSD.ComplexContent
parseComplexContent c = XSD.ComplexContent
  { XSD.complexContentMixed = optAttr "mixed" c
  , XSD.complexContentId = optAttr "id" c
  , XSD.complexContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.complexContentChild = parseComplexContentChild c
  }

parseComplexContentChild :: Cursor -> XSD.ComplexContentChild
parseComplexContentChild c
  | not (null (childrenOf "restriction" c)) =
      XSD.CCCRestriction (parseRestriction (head (childrenOf "restriction" c)))
  | not (null (childrenOf "extension" c)) =
      XSD.CCCExtension (parseExtension (head (childrenOf "extension" c)))
  | otherwise = error "complexContent must have restriction or extension child"

-- =========================================================
--  Extension
-- =========================================================

parseExtension :: Cursor -> XSD.Extension
parseExtension c = XSD.Extension
  { XSD.extensionBase = maybe "" id (optAttrStrip "base" c)
  , XSD.extensionId = optAttr "id" c
  , XSD.extensionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.extensionOpenContent = listToMaybe $ map parseOpenContent (childrenOf "openContent" c)
  , XSD.extensionContentModel = parseContentModelFromChildren c
  , XSD.extensionAttrDecls = parseAttrDecls c
  , XSD.extensionAnyAttribute = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
  , XSD.extensionAssertions = map parseFacetGeneric (childrenOf "assert" c)
  }

-- =========================================================
--  Restriction (complex)
-- =========================================================

parseRestriction :: Cursor -> XSD.Restriction
parseRestriction c = XSD.Restriction
  { XSD.restrictionBase = optAttrStrip "base" c
  , XSD.restrictionId = optAttr "id" c
  , XSD.restrictionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.restrictionOpenContent = listToMaybe $ map parseOpenContent (childrenOf "openContent" c)
  , XSD.restrictionContentModel = parseContentModelFromChildren c
  , XSD.restrictionSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , XSD.restrictionFacets = parseFacets c
  , XSD.restrictionAttrDecls = parseAttrDecls c
  , XSD.restrictionAnyAttribute = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
  , XSD.restrictionAssertions = map parseFacetGeneric (childrenOf "assert" c)
  }

-- =========================================================
--  Content Model (sequence/choice/all/group-ref)
-- =========================================================

parseContentModelFromChildren :: Cursor -> Maybe XSD.ContentModel
parseContentModelFromChildren c
  | not (null (childrenOf "sequence" c)) =
      Just $ XSD.CMSequence (parseSequence (head (childrenOf "sequence" c)))
  | not (null (childrenOf "choice" c)) =
      Just $ XSD.CMChoice (parseChoice (head (childrenOf "choice" c)))
  | not (null (childrenOf "all" c)) =
      Just $ XSD.CMAll (parseAll (head (childrenOf "all" c)))
  | not (null groupRefs) =
      let g = head groupRefs
      in Just $ XSD.CMGroupRef (maybe "" id (optAttrStrip "ref" g)) (optAttr "minOccurs" g) (optAttr "maxOccurs" g)
  | otherwise = Nothing
  where
    -- Only pick up group children that have a ref attribute (group references),
    -- not named group definitions
    groupRefs = filter (\g -> optAttrStrip "ref" g /= Nothing) (childrenOf "group" c)

-- =========================================================
--  Sequence
-- =========================================================

parseSequence :: Cursor -> XSD.Sequence
parseSequence c = XSD.Sequence
  { XSD.sequenceMinOccurs = optAttr "minOccurs" c
  , XSD.sequenceMaxOccurs = optAttr "maxOccurs" c
  , XSD.sequenceId = optAttr "id" c
  , XSD.sequenceAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.sequenceChildren = mapMaybe parseSequenceChild (allChildElements c)
  }

parseSequenceChild :: Cursor -> Maybe XSD.SequenceChild
parseSequenceChild c = case localNameOf c of
  "element"    -> Just $ XSD.SElement (parseElement c)
  "choice"     -> Just $ XSD.SChoice (parseChoice c)
  "sequence"   -> Just $ XSD.SSequence (parseSequence c)
  "group"      -> case optAttrStrip "ref" c of
                    Just ref -> Just $ XSD.SGroupRef ref (optAttr "minOccurs" c) (optAttr "maxOccurs" c)
                    Nothing  -> Nothing
  "any"        -> Just $ XSD.SAny (parseAny c)
  "annotation" -> Nothing
  _            -> Nothing

-- =========================================================
--  Choice
-- =========================================================

parseChoice :: Cursor -> XSD.Choice
parseChoice c = XSD.Choice
  { XSD.choiceMinOccurs = optAttr "minOccurs" c
  , XSD.choiceMaxOccurs = optAttr "maxOccurs" c
  , XSD.choiceId = optAttr "id" c
  , XSD.choiceAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.choiceChildren = mapMaybe parseChoiceChild (allChildElements c)
  }

parseChoiceChild :: Cursor -> Maybe XSD.ChoiceChild
parseChoiceChild c = case localNameOf c of
  "element"    -> Just $ XSD.CElement (parseElement c)
  "choice"     -> Just $ XSD.CChoice (parseChoice c)
  "sequence"   -> Just $ XSD.CSequence (parseSequence c)
  "group"      -> case optAttrStrip "ref" c of
                    Just ref -> Just $ XSD.CGroupRef ref (optAttr "minOccurs" c) (optAttr "maxOccurs" c)
                    Nothing  -> Nothing
  "any"        -> Just $ XSD.CAny (parseAny c)
  "annotation" -> Nothing
  _            -> Nothing

-- =========================================================
--  All
-- =========================================================

parseAll :: Cursor -> XSD.All
parseAll c = XSD.All
  { XSD.allMinOccurs = optAttr "minOccurs" c
  , XSD.allMaxOccurs = optAttr "maxOccurs" c
  , XSD.allId = optAttr "id" c
  , XSD.allAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.allChildren = mapMaybe parseAllChild (allChildElements c)
  }

parseAllChild :: Cursor -> Maybe XSD.AllChild
parseAllChild c = case localNameOf c of
  "element"    -> Just $ XSD.AElement (parseElement c)
  "any"        -> Just $ XSD.AAny (parseAny c)
  "group"      -> case optAttrStrip "ref" c of
                    Just ref -> Just $ XSD.AGroupRef ref (optAttr "minOccurs" c) (optAttr "maxOccurs" c)
                    Nothing  -> Nothing
  "annotation" -> Nothing
  _            -> Nothing

-- =========================================================
--  Group
-- =========================================================

parseGroup :: Cursor -> XSD.Group
parseGroup c = XSD.Group
  { XSD.groupName = optAttr "name" c
  , XSD.groupRef = optAttrStrip "ref" c
  , XSD.groupMinOccurs = optAttr "minOccurs" c
  , XSD.groupMaxOccurs = optAttr "maxOccurs" c
  , XSD.groupId = optAttr "id" c
  , XSD.groupAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.groupContent = parseGroupContent c
  }

parseGroupContent :: Cursor -> Maybe XSD.GroupContent
parseGroupContent c
  | not (null (childrenOf "all" c))      = Just $ XSD.GAll (parseAll (head (childrenOf "all" c)))
  | not (null (childrenOf "choice" c))   = Just $ XSD.GChoice (parseChoice (head (childrenOf "choice" c)))
  | not (null (childrenOf "sequence" c)) = Just $ XSD.GSequence (parseSequence (head (childrenOf "sequence" c)))
  | otherwise = Nothing

-- =========================================================
--  Attribute Group
-- =========================================================

parseAttributeGroup :: Cursor -> XSD.AttributeGroup
parseAttributeGroup c = XSD.AttributeGroup
  { XSD.attributeGroupName = optAttr "name" c
  , XSD.attributeGroupRef = optAttrStrip "ref" c
  , XSD.attributeGroupId = optAttr "id" c
  , XSD.attributeGroupAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.attributeGroupContent = parseAttributeGroupContent c
  }

parseAttributeGroupContent :: Cursor -> XSD.AttributeGroupContent
parseAttributeGroupContent c = XSD.AttributeGroupContent
  { XSD.agcAttributes = parseAttrDecls c
  , XSD.agcAnyAttribute = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
  }

-- | Parse attribute and attributeGroup children (the attrDecls group).
parseAttrDecls :: Cursor -> [XSD.AttrOrAttrGroup]
parseAttrDecls c =
  let attrs = map (XSD.AOAttribute . parseAttribute) (childrenOf "attribute" c)
      agRefs = mapMaybe (\ag -> XSD.AOAttributeGroupRef <$> optAttrStrip "ref" ag)
                        (childrenOf "attributeGroup" c)
  in attrs ++ agRefs

-- =========================================================
--  Attribute
-- =========================================================

parseAttribute :: Cursor -> XSD.Attribute
parseAttribute c = XSD.Attribute
  { XSD.attributeName = optAttr "name" c
  , XSD.attributeRef = optAttrStrip "ref" c
  , XSD.attributeType = optAttrStrip "type" c
  , XSD.attributeUse = optAttr "use" c
  , XSD.attributeDefault = optAttr "default" c
  , XSD.attributeFixed = optAttr "fixed" c
  , XSD.attributeForm = optAttr "form" c
  , XSD.attributeTargetNamespace = optAttr "targetNamespace" c
  , XSD.attributeInheritable = optAttr "inheritable" c
  , XSD.attributeId = optAttr "id" c
  , XSD.attributeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.attributeSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  }

-- =========================================================
--  Simple Type
-- =========================================================

parseSimpleType :: Cursor -> XSD.SimpleType
parseSimpleType c = XSD.SimpleType
  { XSD.simpleTypeName = optAttr "name" c
  , XSD.simpleTypeFinal = optAttr "final" c
  , XSD.simpleTypeId = optAttr "id" c
  , XSD.simpleTypeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.simpleTypeContent = parseSimpleTypeContent c
  }

parseSimpleTypeContent :: Cursor -> XSD.SimpleTypeContent
parseSimpleTypeContent c
  | not (null (childrenOf "restriction" c)) =
      XSD.STRestriction (parseSimpleRestriction (head (childrenOf "restriction" c)))
  | not (null (childrenOf "union" c)) =
      XSD.STUnion (parseUnion (head (childrenOf "union" c)))
  | not (null (childrenOf "list" c)) =
      XSD.STList (parseList (head (childrenOf "list" c)))
  | otherwise =
      -- Default: empty restriction
      XSD.STRestriction (XSD.SimpleRestriction Nothing Nothing Nothing Nothing [])

parseSimpleRestriction :: Cursor -> XSD.SimpleRestriction
parseSimpleRestriction c = XSD.SimpleRestriction
  { XSD.simpleRestrictionBase = optAttrStrip "base" c
  , XSD.simpleRestrictionId = optAttr "id" c
  , XSD.simpleRestrictionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.simpleRestrictionSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , XSD.simpleRestrictionFacets = parseFacets c
  }

parseUnion :: Cursor -> XSD.Union
parseUnion c = XSD.Union
  { XSD.unionMemberTypes = optAttr "memberTypes" c
  , XSD.unionId = optAttr "id" c
  , XSD.unionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.unionSimpleTypes = map parseSimpleType (childrenOf "simpleType" c)
  }

parseList :: Cursor -> XSD.List
parseList c = XSD.List
  { XSD.listItemType = optAttrStrip "itemType" c
  , XSD.listId = optAttr "id" c
  , XSD.listAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.listSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  }

-- =========================================================
--  Facets
-- =========================================================

-- | Parse all facet children from a restriction.
parseFacets :: Cursor -> [XSD.Facet]
parseFacets c = mapMaybe parseFacetChild (allChildElements c)

parseFacetChild :: Cursor -> Maybe XSD.Facet
parseFacetChild c = case localNameOf c of
  name | name `elem` facetNames -> Just (parseFacetGeneric c)
  _ -> Nothing

facetNames :: [Text]
facetNames =
  [ "enumeration", "minLength", "maxLength", "length"
  , "minInclusive", "maxInclusive", "minExclusive", "maxExclusive"
  , "totalDigits", "fractionDigits"
  , "pattern", "whiteSpace"
  , "explicitTimezone", "assertion"
  ]

parseFacetGeneric :: Cursor -> XSD.Facet
parseFacetGeneric c = XSD.Facet
  { XSD.facetKind = localNameOf c
  , XSD.facetValue = optAttr "value" c
  , XSD.facetFixed = optAttr "fixed" c
  , XSD.facetId = optAttr "id" c
  , XSD.facetAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  Any / AnyAttribute
-- =========================================================

parseAny :: Cursor -> XSD.Any
parseAny c = XSD.Any
  { XSD.anyNamespace = optAttr "namespace" c
  , XSD.anyNotNamespace = optAttr "notNamespace" c
  , XSD.anyProcessContents = optAttr "processContents" c
  , XSD.anyNotQName = optAttr "notQName" c
  , XSD.anyMinOccurs = optAttr "minOccurs" c
  , XSD.anyMaxOccurs = optAttr "maxOccurs" c
  , XSD.anyId = optAttr "id" c
  , XSD.anyAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseAnyAttribute :: Cursor -> XSD.AnyAttribute
parseAnyAttribute c = XSD.AnyAttribute
  { XSD.anyAttributeNamespace = optAttr "namespace" c
  , XSD.anyAttributeNotNamespace = optAttr "notNamespace" c
  , XSD.anyAttributeProcessContents = optAttr "processContents" c
  , XSD.anyAttributeNotQName = optAttr "notQName" c
  , XSD.anyAttributeId = optAttr "id" c
  , XSD.anyAttributeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  Annotation / Documentation / AppInfo
-- =========================================================

parseAnnotation :: Cursor -> XSD.Annotation
parseAnnotation c = XSD.Annotation
  { XSD.annotationId = optAttr "id" c
  , XSD.annotationChildren = mapMaybe parseAnnotationChild (allChildElements c)
  }

parseAnnotationChild :: Cursor -> Maybe XSD.AnnotationChild
parseAnnotationChild c = case localNameOf c of
  "documentation" -> Just $ XSD.AnnDocumentation (parseDocumentation c)
  "appinfo"       -> Just $ XSD.AnnAppInfo (parseAppInfo c)
  _               -> Nothing

parseDocumentation :: Cursor -> XSD.Documentation
parseDocumentation c = XSD.Documentation
  { XSD.documentationSource = optAttr "source" c
  , XSD.documentationLang = listToMaybe (attribute "{http://www.w3.org/XML/1998/namespace}lang" c)
  , XSD.documentationContent = mixedContent c
  }

parseAppInfo :: Cursor -> XSD.AppInfo
parseAppInfo c = XSD.AppInfo
  { XSD.appInfoSource = optAttr "source" c
  , XSD.appInfoContent = mixedContent c
  }

-- =========================================================
--  Import / Include / Redefine / Override
-- =========================================================

parseImport :: Cursor -> XSD.Import
parseImport c = XSD.Import
  { XSD.importNamespace = optAttr "namespace" c
  , XSD.importSchemaLocation = optAttr "schemaLocation" c
  , XSD.importId = optAttr "id" c
  , XSD.importAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseInclude :: Cursor -> XSD.Include
parseInclude c = XSD.Include
  { XSD.includeSchemaLocation = maybe "" id (optAttr "schemaLocation" c)
  , XSD.includeId = optAttr "id" c
  , XSD.includeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseRedefine :: Cursor -> XSD.Redefine
parseRedefine c = XSD.Redefine
  { XSD.redefineSchemaLocation = maybe "" id (optAttr "schemaLocation" c)
  , XSD.redefineId = optAttr "id" c
  , XSD.redefineChildren = mapMaybe parseSchemaChild (allChildElements c)
  }

parseOverride :: Cursor -> XSD.Override
parseOverride c = XSD.Override
  { XSD.overrideSchemaLocation = maybe "" id (optAttr "schemaLocation" c)
  , XSD.overrideId = optAttr "id" c
  , XSD.overrideAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.overrideChildren = mapMaybe parseSchemaChild (allChildElements c)
  }

-- =========================================================
--  Notation
-- =========================================================

parseNotation :: Cursor -> XSD.Notation
parseNotation c = XSD.Notation
  { XSD.notationName = maybe "" id (optAttr "name" c)
  , XSD.notationPublic = optAttr "public" c
  , XSD.notationSystem = optAttr "system" c
  , XSD.notationId = optAttr "id" c
  , XSD.notationAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  Identity Constraints
-- =========================================================

parseKey :: Cursor -> XSD.Key
parseKey c = XSD.Key
  { XSD.keyName = optAttr "name" c
  , XSD.keyRef = optAttrStrip "ref" c
  , XSD.keyId = optAttr "id" c
  , XSD.keyAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.keySelector = listToMaybe $ map parseSelector (childrenOf "selector" c)
  , XSD.keyFields = map parseField (childrenOf "field" c)
  }

parseKeyRef :: Cursor -> XSD.KeyRef
parseKeyRef c = XSD.KeyRef
  { XSD.keyRefName = optAttr "name" c
  , XSD.keyRefRefer = optAttrStrip "refer" c
  , XSD.keyRefRef = optAttrStrip "ref" c
  , XSD.keyRefId = optAttr "id" c
  , XSD.keyRefAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.keyRefSelector = listToMaybe $ map parseSelector (childrenOf "selector" c)
  , XSD.keyRefFields = map parseField (childrenOf "field" c)
  }

parseUnique :: Cursor -> XSD.Unique
parseUnique c = XSD.Unique
  { XSD.uniqueName = optAttr "name" c
  , XSD.uniqueRef = optAttrStrip "ref" c
  , XSD.uniqueId = optAttr "id" c
  , XSD.uniqueAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.uniqueSelector = listToMaybe $ map parseSelector (childrenOf "selector" c)
  , XSD.uniqueFields = map parseField (childrenOf "field" c)
  }

parseSelector :: Cursor -> XSD.Selector
parseSelector c = XSD.Selector
  { XSD.selectorXpath = maybe "" id (optAttr "xpath" c)
  , XSD.selectorXpathDefaultNamespace = optAttr "xpathDefaultNamespace" c
  , XSD.selectorId = optAttr "id" c
  , XSD.selectorAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseField :: Cursor -> XSD.Field
parseField c = XSD.Field
  { XSD.fieldXpath = maybe "" id (optAttr "xpath" c)
  , XSD.fieldXpathDefaultNamespace = optAttr "xpathDefaultNamespace" c
  , XSD.fieldId = optAttr "id" c
  , XSD.fieldAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  OpenContent / DefaultOpenContent
-- =========================================================

parseOpenContent :: Cursor -> XSD.OpenContent
parseOpenContent c = XSD.OpenContent
  { XSD.openContentMode = optAttr "mode" c
  , XSD.openContentId = optAttr "id" c
  , XSD.openContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.openContentAny = listToMaybe $ map parseAny (childrenOf "any" c)
  }

parseDefaultOpenContent :: Cursor -> XSD.DefaultOpenContent
parseDefaultOpenContent c = XSD.DefaultOpenContent
  { XSD.defaultOpenContentAppliesToEmpty = optAttr "appliesToEmpty" c
  , XSD.defaultOpenContentMode = optAttr "mode" c
  , XSD.defaultOpenContentId = optAttr "id" c
  , XSD.defaultOpenContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.defaultOpenContentAny = listToMaybe $ map parseAny (childrenOf "any" c)
  }

-- =========================================================
--  AltType
-- =========================================================

parseAltType :: Cursor -> XSD.AltType
parseAltType c = XSD.AltType
  { XSD.altTypeTest = optAttr "test" c
  , XSD.altTypeType = optAttrStrip "type" c
  , XSD.altTypeXpathDefaultNamespace = optAttr "xpathDefaultNamespace" c
  , XSD.altTypeId = optAttr "id" c
  , XSD.altTypeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , XSD.altTypeSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , XSD.altTypeComplexType = listToMaybe $ map parseComplexType (childrenOf "complexType" c)
  }
