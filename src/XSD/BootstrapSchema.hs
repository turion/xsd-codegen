{-# LANGUAGE OverloadedStrings #-}

-- | Comprehensive Haskell types representing the full XSD meta-schema,
-- together with a parser that produces them from XML text.
--
-- This is the bootstrap schema that covers all constructs used in
-- XMLSchema.xsd, including complexContent/extension/restriction,
-- groups, attributeGroups, simpleContent, union, list, etc.
module XSD.BootstrapSchema
  ( -- * Types
    Schema(..)
  , SchemaChild(..)
  , Element(..)
  , ComplexType(..)
  , ComplexTypeContent(..)
  , SimpleContent(..)
  , SimpleContentChild(..)
  , ComplexContent(..)
  , ComplexContentChild(..)
  , Extension(..)
  , Restriction(..)
  , ContentModel(..)
  , Sequence(..)
  , SequenceChild(..)
  , Choice(..)
  , ChoiceChild(..)
  , All(..)
  , AllChild(..)
  , Group(..)
  , GroupContent(..)
  , AttributeGroup(..)
  , AttributeGroupContent(..)
  , AttrOrAttrGroup(..)
  , Attribute(..)
  , SimpleType(..)
  , SimpleTypeContent(..)
  , Union(..)
  , List(..)
  , SimpleRestriction(..)
  , Facet(..)
  , Any(..)
  , AnyAttribute(..)
  , Annotation(..)
  , AnnotationChild(..)
  , Documentation(..)
  , AppInfo(..)
  , Import(..)
  , Include(..)
  , Redefine(..)
  , Override(..)
  , Notation(..)
  , Key(..)
  , KeyRef(..)
  , Unique(..)
  , Selector(..)
  , Field(..)
  , OpenContent(..)
  , DefaultOpenContent(..)
  , AltType(..)
    -- * Parser
  , parseSchema
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Maybe (listToMaybe, mapMaybe)

import Data.XML.Types (Name(..))
import qualified Text.XML as XML
import Text.XML.Cursor

-- | Top-level schema container.
data Schema = Schema
  { schemaTargetNamespace :: Maybe Text
  , schemaVersion :: Maybe Text
  , schemaFinalDefault :: Maybe Text
  , schemaBlockDefault :: Maybe Text
  , schemaAttributeFormDefault :: Maybe Text
  , schemaElementFormDefault :: Maybe Text
  , schemaDefaultAttributes :: Maybe Text
  , schemaXpathDefaultNamespace :: Maybe Text
  , schemaId :: Maybe Text
  , schemaLang :: Maybe Text
  , schemaChildren :: [SchemaChild]
  }
  deriving (Eq, Show)

-- | Children that can appear at the top level of a schema.
data SchemaChild
  = SCElement Element
  | SCComplexType ComplexType
  | SCSimpleType SimpleType
  | SCGroup Group
  | SCAttributeGroup AttributeGroup
  | SCAttribute Attribute
  | SCNotation Notation
  | SCAnnotation Annotation
  | SCImport Import
  | SCInclude Include
  | SCRedefine Redefine
  | SCOverride Override
  | SCDefaultOpenContent DefaultOpenContent
  deriving (Eq, Show)

-- | Element declaration — covers both top-level and local elements.
data Element = Element
  { elementName :: Maybe Text
  , elementRef :: Maybe Text
  , elementType :: Maybe Text
  , elementSubstitutionGroup :: Maybe Text
  , elementMinOccurs :: Maybe Text
  , elementMaxOccurs :: Maybe Text
  , elementDefault :: Maybe Text
  , elementFixed :: Maybe Text
  , elementNillable :: Maybe Text
  , elementAbstract :: Maybe Text
  , elementFinal :: Maybe Text
  , elementBlock :: Maybe Text
  , elementForm :: Maybe Text
  , elementTargetNamespace :: Maybe Text
  , elementId :: Maybe Text
  , elementAnnotation :: Maybe Annotation
  , elementSimpleType :: Maybe SimpleType
  , elementComplexType :: Maybe ComplexType
  , elementAlternatives :: [AltType]
  , elementKeys :: [Key]
  , elementKeyrefs :: [KeyRef]
  , elementUniques :: [Unique]
  }
  deriving (Eq, Show)

-- | Alternative type conditional type assignment.
data AltType = AltType
  { altTypeTest :: Maybe Text
  , altTypeType :: Maybe Text
  , altTypeXpathDefaultNamespace :: Maybe Text
  , altTypeId :: Maybe Text
  , altTypeAnnotation :: Maybe Annotation
  , altTypeSimpleType :: Maybe SimpleType
  , altTypeComplexType :: Maybe ComplexType
  }
  deriving (Eq, Show)

-- | Complex type declaration.
data ComplexType = ComplexType
  { complexTypeName :: Maybe Text
  , complexTypeMixed :: Maybe Text
  , complexTypeAbstract :: Maybe Text
  , complexTypeFinal :: Maybe Text
  , complexTypeBlock :: Maybe Text
  , complexTypeDefaultAttributesApply :: Maybe Text
  , complexTypeId :: Maybe Text
  , complexTypeAnnotation :: Maybe Annotation
  , complexTypeContent :: Maybe ComplexTypeContent
  , complexTypeAttrDecls :: [AttrOrAttrGroup]
  , complexTypeAnyAttribute :: Maybe AnyAttribute
  }
  deriving (Eq, Show)

-- | The content model of a complex type.
data ComplexTypeContent
  = CTSimpleContent SimpleContent
  | CTComplexContent ComplexContent
  | CTDirect ContentModel  -- shorthand for complexContent restriction of anyType
  deriving (Eq, Show)

-- | xs:simpleContent
data SimpleContent = SimpleContent
  { simpleContentId :: Maybe Text
  , simpleContentAnnotation :: Maybe Annotation
  , simpleContentChild :: SimpleContentChild
  }
  deriving (Eq, Show)

data SimpleContentChild
  = SCCRestriction Restriction
  | SCCExtension Extension
  deriving (Eq, Show)

-- | xs:complexContent
data ComplexContent = ComplexContent
  { complexContentMixed :: Maybe Text
  , complexContentId :: Maybe Text
  , complexContentAnnotation :: Maybe Annotation
  , complexContentChild :: ComplexContentChild
  }
  deriving (Eq, Show)

data ComplexContentChild
  = CCCRestriction Restriction
  | CCCExtension Extension
  deriving (Eq, Show)

-- | xs:extension — used in both complexContent and simpleContent
data Extension = Extension
  { extensionBase :: Text
  , extensionId :: Maybe Text
  , extensionAnnotation :: Maybe Annotation
  , extensionOpenContent :: Maybe OpenContent
  , extensionContentModel :: Maybe ContentModel
  , extensionAttrDecls :: [AttrOrAttrGroup]
  , extensionAnyAttribute :: Maybe AnyAttribute
  , extensionAssertions :: [Facet]  -- assert elements
  }
  deriving (Eq, Show)

-- | xs:restriction — used in complexContent, simpleContent, and simpleType
data Restriction = Restriction
  { restrictionBase :: Maybe Text
  , restrictionId :: Maybe Text
  , restrictionAnnotation :: Maybe Annotation
  , restrictionOpenContent :: Maybe OpenContent
  , restrictionContentModel :: Maybe ContentModel
  , restrictionSimpleType :: Maybe SimpleType
  , restrictionFacets :: [Facet]
  , restrictionAttrDecls :: [AttrOrAttrGroup]
  , restrictionAnyAttribute :: Maybe AnyAttribute
  , restrictionAssertions :: [Facet]  -- assert elements
  }
  deriving (Eq, Show)

-- | Inline content model: a type-def particle (group ref, all, choice, sequence).
data ContentModel
  = CMSequence Sequence
  | CMChoice Choice
  | CMAll All
  | CMGroupRef Text (Maybe Text) (Maybe Text)  -- ref, minOccurs, maxOccurs
  deriving (Eq, Show)

-- | xs:sequence
data Sequence = Sequence
  { sequenceMinOccurs :: Maybe Text
  , sequenceMaxOccurs :: Maybe Text
  , sequenceId :: Maybe Text
  , sequenceAnnotation :: Maybe Annotation
  , sequenceChildren :: [SequenceChild]
  }
  deriving (Eq, Show)

data SequenceChild
  = SElement Element
  | SChoice Choice
  | SSequence Sequence
  | SGroupRef Text (Maybe Text) (Maybe Text)  -- ref, minOccurs, maxOccurs
  | SAny Any
  deriving (Eq, Show)

-- | xs:choice
data Choice = Choice
  { choiceMinOccurs :: Maybe Text
  , choiceMaxOccurs :: Maybe Text
  , choiceId :: Maybe Text
  , choiceAnnotation :: Maybe Annotation
  , choiceChildren :: [ChoiceChild]
  }
  deriving (Eq, Show)

data ChoiceChild
  = CElement Element
  | CChoice Choice
  | CSequence Sequence
  | CGroupRef Text (Maybe Text) (Maybe Text)  -- ref, minOccurs, maxOccurs
  | CAny Any
  deriving (Eq, Show)

-- | xs:all
data All = All
  { allMinOccurs :: Maybe Text
  , allMaxOccurs :: Maybe Text
  , allId :: Maybe Text
  , allAnnotation :: Maybe Annotation
  , allChildren :: [AllChild]
  }
  deriving (Eq, Show)

data AllChild
  = AElement Element
  | AAny Any
  | AGroupRef Text (Maybe Text) (Maybe Text)  -- ref, minOccurs, maxOccurs
  deriving (Eq, Show)

-- | Named group (top-level) or group reference (inline).
data Group = Group
  { groupName :: Maybe Text
  , groupRef :: Maybe Text
  , groupMinOccurs :: Maybe Text
  , groupMaxOccurs :: Maybe Text
  , groupId :: Maybe Text
  , groupAnnotation :: Maybe Annotation
  , groupContent :: Maybe GroupContent
  }
  deriving (Eq, Show)

data GroupContent
  = GAll All
  | GChoice Choice
  | GSequence Sequence
  deriving (Eq, Show)

-- | Named attribute group (top-level) or reference (inline).
data AttributeGroup = AttributeGroup
  { attributeGroupName :: Maybe Text
  , attributeGroupRef :: Maybe Text
  , attributeGroupId :: Maybe Text
  , attributeGroupAnnotation :: Maybe Annotation
  , attributeGroupContent :: AttributeGroupContent
  }
  deriving (Eq, Show)

data AttributeGroupContent = AttributeGroupContent
  { agcAttributes :: [AttrOrAttrGroup]
  , agcAnyAttribute :: Maybe AnyAttribute
  }
  deriving (Eq, Show)

-- | A child that can appear in attribute declarations.
data AttrOrAttrGroup
  = AOAttribute Attribute
  | AOAttributeGroupRef Text  -- ref
  deriving (Eq, Show)

-- | Attribute declaration.
data Attribute = Attribute
  { attributeName :: Maybe Text
  , attributeRef :: Maybe Text
  , attributeType :: Maybe Text
  , attributeUse :: Maybe Text
  , attributeDefault :: Maybe Text
  , attributeFixed :: Maybe Text
  , attributeForm :: Maybe Text
  , attributeTargetNamespace :: Maybe Text
  , attributeInheritable :: Maybe Text
  , attributeId :: Maybe Text
  , attributeAnnotation :: Maybe Annotation
  , attributeSimpleType :: Maybe SimpleType
  }
  deriving (Eq, Show)

-- | Simple type declaration.
data SimpleType = SimpleType
  { simpleTypeName :: Maybe Text
  , simpleTypeFinal :: Maybe Text
  , simpleTypeId :: Maybe Text
  , simpleTypeAnnotation :: Maybe Annotation
  , simpleTypeContent :: SimpleTypeContent
  }
  deriving (Eq, Show)

data SimpleTypeContent
  = STRestriction SimpleRestriction
  | STUnion Union
  | STList List
  deriving (Eq, Show)

-- | xs:restriction inside a simpleType
data SimpleRestriction = SimpleRestriction
  { simpleRestrictionBase :: Maybe Text
  , simpleRestrictionId :: Maybe Text
  , simpleRestrictionAnnotation :: Maybe Annotation
  , simpleRestrictionSimpleType :: Maybe SimpleType
  , simpleRestrictionFacets :: [Facet]
  }
  deriving (Eq, Show)

-- | xs:union inside a simpleType
data Union = Union
  { unionMemberTypes :: Maybe Text
  , unionId :: Maybe Text
  , unionAnnotation :: Maybe Annotation
  , unionSimpleTypes :: [SimpleType]
  }
  deriving (Eq, Show)

-- | xs:list inside a simpleType
data List = List
  { listItemType :: Maybe Text
  , listId :: Maybe Text
  , listAnnotation :: Maybe Annotation
  , listSimpleType :: Maybe SimpleType
  }
  deriving (Eq, Show)

-- | A facet or any child of a restriction.
-- We store all facets generically with name + value + fixed.
data Facet = Facet
  { facetKind :: Text     -- ^ e.g. "enumeration", "minLength", "pattern", "minInclusive", etc.
  , facetValue :: Maybe Text
  , facetFixed :: Maybe Text
  , facetId :: Maybe Text
  , facetAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:any wildcard
data Any = Any
  { anyNamespace :: Maybe Text
  , anyNotNamespace :: Maybe Text
  , anyProcessContents :: Maybe Text
  , anyNotQName :: Maybe Text
  , anyMinOccurs :: Maybe Text
  , anyMaxOccurs :: Maybe Text
  , anyId :: Maybe Text
  , anyAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:anyAttribute wildcard
data AnyAttribute = AnyAttribute
  { anyAttributeNamespace :: Maybe Text
  , anyAttributeNotNamespace :: Maybe Text
  , anyAttributeProcessContents :: Maybe Text
  , anyAttributeNotQName :: Maybe Text
  , anyAttributeId :: Maybe Text
  , anyAttributeAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:annotation
data Annotation = Annotation
  { annotationId :: Maybe Text
  , annotationChildren :: [AnnotationChild]
  }
  deriving (Eq, Show)

data AnnotationChild
  = AnnDocumentation Documentation
  | AnnAppInfo AppInfo
  deriving (Eq, Show)

-- | xs:documentation
data Documentation = Documentation
  { documentationSource :: Maybe Text
  , documentationLang :: Maybe Text
  , documentationContent :: Text
  }
  deriving (Eq, Show)

-- | xs:appinfo
data AppInfo = AppInfo
  { appInfoSource :: Maybe Text
  , appInfoContent :: Text
  }
  deriving (Eq, Show)

-- | xs:import
data Import = Import
  { importNamespace :: Maybe Text
  , importSchemaLocation :: Maybe Text
  , importId :: Maybe Text
  , importAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:include
data Include = Include
  { includeSchemaLocation :: Text
  , includeId :: Maybe Text
  , includeAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:redefine
data Redefine = Redefine
  { redefineSchemaLocation :: Text
  , redefineId :: Maybe Text
  , redefineChildren :: [SchemaChild]
  }
  deriving (Eq, Show)

-- | xs:override
data Override = Override
  { overrideSchemaLocation :: Text
  , overrideId :: Maybe Text
  , overrideAnnotation :: Maybe Annotation
  , overrideChildren :: [SchemaChild]
  }
  deriving (Eq, Show)

-- | xs:notation
data Notation = Notation
  { notationName :: Text
  , notationPublic :: Maybe Text
  , notationSystem :: Maybe Text
  , notationId :: Maybe Text
  , notationAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:key
data Key = Key
  { keyName :: Maybe Text
  , keyRef :: Maybe Text
  , keyId :: Maybe Text
  , keyAnnotation :: Maybe Annotation
  , keySelector :: Maybe Selector
  , keyFields :: [Field]
  }
  deriving (Eq, Show)

-- | xs:keyref
data KeyRef = KeyRef
  { keyRefName :: Maybe Text
  , keyRefRefer :: Maybe Text
  , keyRefRef :: Maybe Text
  , keyRefId :: Maybe Text
  , keyRefAnnotation :: Maybe Annotation
  , keyRefSelector :: Maybe Selector
  , keyRefFields :: [Field]
  }
  deriving (Eq, Show)

-- | xs:unique
data Unique = Unique
  { uniqueName :: Maybe Text
  , uniqueRef :: Maybe Text
  , uniqueId :: Maybe Text
  , uniqueAnnotation :: Maybe Annotation
  , uniqueSelector :: Maybe Selector
  , uniqueFields :: [Field]
  }
  deriving (Eq, Show)

-- | xs:selector
data Selector = Selector
  { selectorXpath :: Text
  , selectorXpathDefaultNamespace :: Maybe Text
  , selectorId :: Maybe Text
  , selectorAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:field
data Field = Field
  { fieldXpath :: Text
  , fieldXpathDefaultNamespace :: Maybe Text
  , fieldId :: Maybe Text
  , fieldAnnotation :: Maybe Annotation
  }
  deriving (Eq, Show)

-- | xs:openContent
data OpenContent = OpenContent
  { openContentMode :: Maybe Text
  , openContentId :: Maybe Text
  , openContentAnnotation :: Maybe Annotation
  , openContentAny :: Maybe Any
  }
  deriving (Eq, Show)

-- | xs:defaultOpenContent
data DefaultOpenContent = DefaultOpenContent
  { defaultOpenContentAppliesToEmpty :: Maybe Text
  , defaultOpenContentMode :: Maybe Text
  , defaultOpenContentId :: Maybe Text
  , defaultOpenContentAnnotation :: Maybe Annotation
  , defaultOpenContentAny :: Maybe Any
  }
  deriving (Eq, Show)

-- =========================================================
--  Parser: Public API
-- =========================================================

-- | Parse a schema document from 'Text'.
parseSchema :: Text -> Either String Schema
parseSchema txt = case XML.parseText XML.def (TL.fromStrict txt) of
  Left e -> Left (show e)
  Right doc -> Right (cursorToSchema (fromDocument doc))

-- =========================================================
--  Parser: Utility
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
--  Parser: Schema
-- =========================================================

cursorToSchema :: Cursor -> Schema
cursorToSchema cur = Schema
  { schemaTargetNamespace = optAttr "targetNamespace" cur
  , schemaVersion = optAttr "version" cur
  , schemaFinalDefault = optAttr "finalDefault" cur
  , schemaBlockDefault = optAttr "blockDefault" cur
  , schemaAttributeFormDefault = optAttr "attributeFormDefault" cur
  , schemaElementFormDefault = optAttr "elementFormDefault" cur
  , schemaDefaultAttributes = optAttr "defaultAttributes" cur
  , schemaXpathDefaultNamespace = optAttr "xpathDefaultNamespace" cur
  , schemaId = optAttr "id" cur
  , schemaLang = listToMaybe (attribute "{http://www.w3.org/XML/1998/namespace}lang" cur)
  , schemaChildren = mapMaybe parseSchemaChild (allChildElements cur)
  }

parseSchemaChild :: Cursor -> Maybe SchemaChild
parseSchemaChild c = case localNameOf c of
  "element"            -> Just $ SCElement (parseElement c)
  "complexType"        -> Just $ SCComplexType (parseComplexType c)
  "simpleType"         -> Just $ SCSimpleType (parseSimpleType c)
  "group"              -> Just $ SCGroup (parseGroup c)
  "attributeGroup"     -> Just $ SCAttributeGroup (parseAttributeGroup c)
  "attribute"          -> Just $ SCAttribute (parseAttribute c)
  "notation"           -> Just $ SCNotation (parseNotation c)
  "annotation"         -> Just $ SCAnnotation (parseAnnotation c)
  "import"             -> Just $ SCImport (parseImport c)
  "include"            -> Just $ SCInclude (parseInclude c)
  "redefine"           -> Just $ SCRedefine (parseRedefine c)
  "override"           -> Just $ SCOverride (parseOverride c)
  "defaultOpenContent" -> Just $ SCDefaultOpenContent (parseDefaultOpenContent c)
  _                    -> Nothing  -- skip <script/> etc.

-- =========================================================
--  Parser: Element
-- =========================================================

parseElement :: Cursor -> Element
parseElement c = Element
  { elementName = optAttr "name" c
  , elementRef = optAttrStrip "ref" c
  , elementType = optAttrStrip "type" c
  , elementSubstitutionGroup = optAttr "substitutionGroup" c
  , elementMinOccurs = optAttr "minOccurs" c
  , elementMaxOccurs = optAttr "maxOccurs" c
  , elementDefault = optAttr "default" c
  , elementFixed = optAttr "fixed" c
  , elementNillable = optAttr "nillable" c
  , elementAbstract = optAttr "abstract" c
  , elementFinal = optAttr "final" c
  , elementBlock = optAttr "block" c
  , elementForm = optAttr "form" c
  , elementTargetNamespace = optAttr "targetNamespace" c
  , elementId = optAttr "id" c
  , elementAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , elementSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , elementComplexType = listToMaybe $ map parseComplexType (childrenOf "complexType" c)
  , elementAlternatives = map parseAltType (childrenOf "alternative" c)
  , elementKeys = map parseKey (childrenOf "key" c)
  , elementKeyrefs = map parseKeyRef (childrenOf "keyref" c)
  , elementUniques = map parseUnique (childrenOf "unique" c)
  }

-- =========================================================
--  Parser: Complex Type
-- =========================================================

parseComplexType :: Cursor -> ComplexType
parseComplexType c = ComplexType
  { complexTypeName = optAttr "name" c
  , complexTypeMixed = optAttr "mixed" c
  , complexTypeAbstract = optAttr "abstract" c
  , complexTypeFinal = optAttr "final" c
  , complexTypeBlock = optAttr "block" c
  , complexTypeDefaultAttributesApply = optAttr "defaultAttributesApply" c
  , complexTypeId = optAttr "id" c
  , complexTypeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , complexTypeContent = parseComplexTypeContent c
  , complexTypeAttrDecls = parseAttrDecls c
  , complexTypeAnyAttribute = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
  }

parseComplexTypeContent :: Cursor -> Maybe ComplexTypeContent
parseComplexTypeContent c
  | not (null (childrenOf "simpleContent" c)) =
      Just $ CTSimpleContent (parseSimpleContent (head (childrenOf "simpleContent" c)))
  | not (null (childrenOf "complexContent" c)) =
      Just $ CTComplexContent (parseComplexContent (head (childrenOf "complexContent" c)))
  | otherwise =
      case parseContentModelFromChildren c of
        Just cm -> Just $ CTDirect cm
        Nothing -> Nothing

-- =========================================================
--  Parser: Simple Content
-- =========================================================

parseSimpleContent :: Cursor -> SimpleContent
parseSimpleContent c = SimpleContent
  { simpleContentId = optAttr "id" c
  , simpleContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , simpleContentChild = parseSimpleContentChild c
  }

parseSimpleContentChild :: Cursor -> SimpleContentChild
parseSimpleContentChild c
  | not (null (childrenOf "restriction" c)) =
      SCCRestriction (parseRestriction (head (childrenOf "restriction" c)))
  | not (null (childrenOf "extension" c)) =
      SCCExtension (parseExtension (head (childrenOf "extension" c)))
  | otherwise = error "simpleContent must have restriction or extension child"

-- =========================================================
--  Parser: Complex Content
-- =========================================================

parseComplexContent :: Cursor -> ComplexContent
parseComplexContent c = ComplexContent
  { complexContentMixed = optAttr "mixed" c
  , complexContentId = optAttr "id" c
  , complexContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , complexContentChild = parseComplexContentChild c
  }

parseComplexContentChild :: Cursor -> ComplexContentChild
parseComplexContentChild c
  | not (null (childrenOf "restriction" c)) =
      CCCRestriction (parseRestriction (head (childrenOf "restriction" c)))
  | not (null (childrenOf "extension" c)) =
      CCCExtension (parseExtension (head (childrenOf "extension" c)))
  | otherwise = error "complexContent must have restriction or extension child"

-- =========================================================
--  Parser: Extension
-- =========================================================

parseExtension :: Cursor -> Extension
parseExtension c = Extension
  { extensionBase = maybe "" id (optAttrStrip "base" c)
  , extensionId = optAttr "id" c
  , extensionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , extensionOpenContent = listToMaybe $ map parseOpenContent (childrenOf "openContent" c)
  , extensionContentModel = parseContentModelFromChildren c
  , extensionAttrDecls = parseAttrDecls c
  , extensionAnyAttribute = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
  , extensionAssertions = map parseFacetGeneric (childrenOf "assert" c)
  }

-- =========================================================
--  Parser: Restriction (complex)
-- =========================================================

parseRestriction :: Cursor -> Restriction
parseRestriction c = Restriction
  { restrictionBase = optAttrStrip "base" c
  , restrictionId = optAttr "id" c
  , restrictionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , restrictionOpenContent = listToMaybe $ map parseOpenContent (childrenOf "openContent" c)
  , restrictionContentModel = parseContentModelFromChildren c
  , restrictionSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , restrictionFacets = parseFacets c
  , restrictionAttrDecls = parseAttrDecls c
  , restrictionAnyAttribute = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
  , restrictionAssertions = map parseFacetGeneric (childrenOf "assert" c)
  }

-- =========================================================
--  Parser: Content Model (sequence/choice/all/group-ref)
-- =========================================================

parseContentModelFromChildren :: Cursor -> Maybe ContentModel
parseContentModelFromChildren c
  | not (null (childrenOf "sequence" c)) =
      Just $ CMSequence (parseSequence (head (childrenOf "sequence" c)))
  | not (null (childrenOf "choice" c)) =
      Just $ CMChoice (parseChoice (head (childrenOf "choice" c)))
  | not (null (childrenOf "all" c)) =
      Just $ CMAll (parseAll (head (childrenOf "all" c)))
  | not (null groupRefs) =
      let g = head groupRefs
      in Just $ CMGroupRef (maybe "" id (optAttrStrip "ref" g)) (optAttr "minOccurs" g) (optAttr "maxOccurs" g)
  | otherwise = Nothing
  where
    groupRefs = filter (\g -> optAttrStrip "ref" g /= Nothing) (childrenOf "group" c)

-- =========================================================
--  Parser: Sequence
-- =========================================================

parseSequence :: Cursor -> Sequence
parseSequence c = Sequence
  { sequenceMinOccurs = optAttr "minOccurs" c
  , sequenceMaxOccurs = optAttr "maxOccurs" c
  , sequenceId = optAttr "id" c
  , sequenceAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , sequenceChildren = mapMaybe parseSequenceChild (allChildElements c)
  }

parseSequenceChild :: Cursor -> Maybe SequenceChild
parseSequenceChild c = case localNameOf c of
  "element"    -> Just $ SElement (parseElement c)
  "choice"     -> Just $ SChoice (parseChoice c)
  "sequence"   -> Just $ SSequence (parseSequence c)
  "group"      -> case optAttrStrip "ref" c of
                    Just ref -> Just $ SGroupRef ref (optAttr "minOccurs" c) (optAttr "maxOccurs" c)
                    Nothing  -> Nothing
  "any"        -> Just $ SAny (parseAny c)
  "annotation" -> Nothing
  _            -> Nothing

-- =========================================================
--  Parser: Choice
-- =========================================================

parseChoice :: Cursor -> Choice
parseChoice c = Choice
  { choiceMinOccurs = optAttr "minOccurs" c
  , choiceMaxOccurs = optAttr "maxOccurs" c
  , choiceId = optAttr "id" c
  , choiceAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , choiceChildren = mapMaybe parseChoiceChild (allChildElements c)
  }

parseChoiceChild :: Cursor -> Maybe ChoiceChild
parseChoiceChild c = case localNameOf c of
  "element"    -> Just $ CElement (parseElement c)
  "choice"     -> Just $ CChoice (parseChoice c)
  "sequence"   -> Just $ CSequence (parseSequence c)
  "group"      -> case optAttrStrip "ref" c of
                    Just ref -> Just $ CGroupRef ref (optAttr "minOccurs" c) (optAttr "maxOccurs" c)
                    Nothing  -> Nothing
  "any"        -> Just $ CAny (parseAny c)
  "annotation" -> Nothing
  _            -> Nothing

-- =========================================================
--  Parser: All
-- =========================================================

parseAll :: Cursor -> All
parseAll c = All
  { allMinOccurs = optAttr "minOccurs" c
  , allMaxOccurs = optAttr "maxOccurs" c
  , allId = optAttr "id" c
  , allAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , allChildren = mapMaybe parseAllChild (allChildElements c)
  }

parseAllChild :: Cursor -> Maybe AllChild
parseAllChild c = case localNameOf c of
  "element"    -> Just $ AElement (parseElement c)
  "any"        -> Just $ AAny (parseAny c)
  "group"      -> case optAttrStrip "ref" c of
                    Just ref -> Just $ AGroupRef ref (optAttr "minOccurs" c) (optAttr "maxOccurs" c)
                    Nothing  -> Nothing
  "annotation" -> Nothing
  _            -> Nothing

-- =========================================================
--  Parser: Group
-- =========================================================

parseGroup :: Cursor -> Group
parseGroup c = Group
  { groupName = optAttr "name" c
  , groupRef = optAttrStrip "ref" c
  , groupMinOccurs = optAttr "minOccurs" c
  , groupMaxOccurs = optAttr "maxOccurs" c
  , groupId = optAttr "id" c
  , groupAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , groupContent = parseGroupContent c
  }

parseGroupContent :: Cursor -> Maybe GroupContent
parseGroupContent c
  | not (null (childrenOf "all" c))      = Just $ GAll (parseAll (head (childrenOf "all" c)))
  | not (null (childrenOf "choice" c))   = Just $ GChoice (parseChoice (head (childrenOf "choice" c)))
  | not (null (childrenOf "sequence" c)) = Just $ GSequence (parseSequence (head (childrenOf "sequence" c)))
  | otherwise = Nothing

-- =========================================================
--  Parser: Attribute Group
-- =========================================================

parseAttributeGroup :: Cursor -> AttributeGroup
parseAttributeGroup c = AttributeGroup
  { attributeGroupName = optAttr "name" c
  , attributeGroupRef = optAttrStrip "ref" c
  , attributeGroupId = optAttr "id" c
  , attributeGroupAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , attributeGroupContent = parseAttributeGroupContent c
  }

parseAttributeGroupContent :: Cursor -> AttributeGroupContent
parseAttributeGroupContent c = AttributeGroupContent
  { agcAttributes = parseAttrDecls c
  , agcAnyAttribute = listToMaybe $ map parseAnyAttribute (childrenOf "anyAttribute" c)
  }

-- | Parse attribute and attributeGroup children (the attrDecls group).
parseAttrDecls :: Cursor -> [AttrOrAttrGroup]
parseAttrDecls c =
  let attrs = map (AOAttribute . parseAttribute) (childrenOf "attribute" c)
      agRefs = mapMaybe (\ag -> AOAttributeGroupRef <$> optAttrStrip "ref" ag)
                        (childrenOf "attributeGroup" c)
  in attrs ++ agRefs

-- =========================================================
--  Parser: Attribute
-- =========================================================

parseAttribute :: Cursor -> Attribute
parseAttribute c = Attribute
  { attributeName = optAttr "name" c
  , attributeRef = optAttrStrip "ref" c
  , attributeType = optAttrStrip "type" c
  , attributeUse = optAttr "use" c
  , attributeDefault = optAttr "default" c
  , attributeFixed = optAttr "fixed" c
  , attributeForm = optAttr "form" c
  , attributeTargetNamespace = optAttr "targetNamespace" c
  , attributeInheritable = optAttr "inheritable" c
  , attributeId = optAttr "id" c
  , attributeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , attributeSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  }

-- =========================================================
--  Parser: Simple Type
-- =========================================================

parseSimpleType :: Cursor -> SimpleType
parseSimpleType c = SimpleType
  { simpleTypeName = optAttr "name" c
  , simpleTypeFinal = optAttr "final" c
  , simpleTypeId = optAttr "id" c
  , simpleTypeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , simpleTypeContent = parseSimpleTypeContent c
  }

parseSimpleTypeContent :: Cursor -> SimpleTypeContent
parseSimpleTypeContent c
  | not (null (childrenOf "restriction" c)) =
      STRestriction (parseSimpleRestriction (head (childrenOf "restriction" c)))
  | not (null (childrenOf "union" c)) =
      STUnion (parseUnion (head (childrenOf "union" c)))
  | not (null (childrenOf "list" c)) =
      STList (parseList (head (childrenOf "list" c)))
  | otherwise =
      STRestriction (SimpleRestriction Nothing Nothing Nothing Nothing [])

parseSimpleRestriction :: Cursor -> SimpleRestriction
parseSimpleRestriction c = SimpleRestriction
  { simpleRestrictionBase = optAttrStrip "base" c
  , simpleRestrictionId = optAttr "id" c
  , simpleRestrictionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , simpleRestrictionSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , simpleRestrictionFacets = parseFacets c
  }

parseUnion :: Cursor -> Union
parseUnion c = Union
  { unionMemberTypes = optAttr "memberTypes" c
  , unionId = optAttr "id" c
  , unionAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , unionSimpleTypes = map parseSimpleType (childrenOf "simpleType" c)
  }

parseList :: Cursor -> List
parseList c = List
  { listItemType = optAttrStrip "itemType" c
  , listId = optAttr "id" c
  , listAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , listSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  }

-- =========================================================
--  Parser: Facets
-- =========================================================

-- | Parse all facet children from a restriction.
parseFacets :: Cursor -> [Facet]
parseFacets c = mapMaybe parseFacetChild (allChildElements c)

parseFacetChild :: Cursor -> Maybe Facet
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

parseFacetGeneric :: Cursor -> Facet
parseFacetGeneric c = Facet
  { facetKind = localNameOf c
  , facetValue = optAttr "value" c
  , facetFixed = optAttr "fixed" c
  , facetId = optAttr "id" c
  , facetAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  Parser: Any / AnyAttribute
-- =========================================================

parseAny :: Cursor -> Any
parseAny c = Any
  { anyNamespace = optAttr "namespace" c
  , anyNotNamespace = optAttr "notNamespace" c
  , anyProcessContents = optAttr "processContents" c
  , anyNotQName = optAttr "notQName" c
  , anyMinOccurs = optAttr "minOccurs" c
  , anyMaxOccurs = optAttr "maxOccurs" c
  , anyId = optAttr "id" c
  , anyAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseAnyAttribute :: Cursor -> AnyAttribute
parseAnyAttribute c = AnyAttribute
  { anyAttributeNamespace = optAttr "namespace" c
  , anyAttributeNotNamespace = optAttr "notNamespace" c
  , anyAttributeProcessContents = optAttr "processContents" c
  , anyAttributeNotQName = optAttr "notQName" c
  , anyAttributeId = optAttr "id" c
  , anyAttributeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  Parser: Annotation / Documentation / AppInfo
-- =========================================================

parseAnnotation :: Cursor -> Annotation
parseAnnotation c = Annotation
  { annotationId = optAttr "id" c
  , annotationChildren = mapMaybe parseAnnotationChild (allChildElements c)
  }

parseAnnotationChild :: Cursor -> Maybe AnnotationChild
parseAnnotationChild c = case localNameOf c of
  "documentation" -> Just $ AnnDocumentation (parseDocumentation c)
  "appinfo"       -> Just $ AnnAppInfo (parseAppInfo c)
  _               -> Nothing

parseDocumentation :: Cursor -> Documentation
parseDocumentation c = Documentation
  { documentationSource = optAttr "source" c
  , documentationLang = listToMaybe (attribute "{http://www.w3.org/XML/1998/namespace}lang" c)
  , documentationContent = mixedContent c
  }

parseAppInfo :: Cursor -> AppInfo
parseAppInfo c = AppInfo
  { appInfoSource = optAttr "source" c
  , appInfoContent = mixedContent c
  }

-- =========================================================
--  Parser: Import / Include / Redefine / Override
-- =========================================================

parseImport :: Cursor -> Import
parseImport c = Import
  { importNamespace = optAttr "namespace" c
  , importSchemaLocation = optAttr "schemaLocation" c
  , importId = optAttr "id" c
  , importAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseInclude :: Cursor -> Include
parseInclude c = Include
  { includeSchemaLocation = maybe "" id (optAttr "schemaLocation" c)
  , includeId = optAttr "id" c
  , includeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseRedefine :: Cursor -> Redefine
parseRedefine c = Redefine
  { redefineSchemaLocation = maybe "" id (optAttr "schemaLocation" c)
  , redefineId = optAttr "id" c
  , redefineChildren = mapMaybe parseSchemaChild (allChildElements c)
  }

parseOverride :: Cursor -> Override
parseOverride c = Override
  { overrideSchemaLocation = maybe "" id (optAttr "schemaLocation" c)
  , overrideId = optAttr "id" c
  , overrideAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , overrideChildren = mapMaybe parseSchemaChild (allChildElements c)
  }

-- =========================================================
--  Parser: Notation
-- =========================================================

parseNotation :: Cursor -> Notation
parseNotation c = Notation
  { notationName = maybe "" id (optAttr "name" c)
  , notationPublic = optAttr "public" c
  , notationSystem = optAttr "system" c
  , notationId = optAttr "id" c
  , notationAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  Parser: Identity Constraints
-- =========================================================

parseKey :: Cursor -> Key
parseKey c = Key
  { keyName = optAttr "name" c
  , keyRef = optAttrStrip "ref" c
  , keyId = optAttr "id" c
  , keyAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , keySelector = listToMaybe $ map parseSelector (childrenOf "selector" c)
  , keyFields = map parseField (childrenOf "field" c)
  }

parseKeyRef :: Cursor -> KeyRef
parseKeyRef c = KeyRef
  { keyRefName = optAttr "name" c
  , keyRefRefer = optAttrStrip "refer" c
  , keyRefRef = optAttrStrip "ref" c
  , keyRefId = optAttr "id" c
  , keyRefAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , keyRefSelector = listToMaybe $ map parseSelector (childrenOf "selector" c)
  , keyRefFields = map parseField (childrenOf "field" c)
  }

parseUnique :: Cursor -> Unique
parseUnique c = Unique
  { uniqueName = optAttr "name" c
  , uniqueRef = optAttrStrip "ref" c
  , uniqueId = optAttr "id" c
  , uniqueAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , uniqueSelector = listToMaybe $ map parseSelector (childrenOf "selector" c)
  , uniqueFields = map parseField (childrenOf "field" c)
  }

parseSelector :: Cursor -> Selector
parseSelector c = Selector
  { selectorXpath = maybe "" id (optAttr "xpath" c)
  , selectorXpathDefaultNamespace = optAttr "xpathDefaultNamespace" c
  , selectorId = optAttr "id" c
  , selectorAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

parseField :: Cursor -> Field
parseField c = Field
  { fieldXpath = maybe "" id (optAttr "xpath" c)
  , fieldXpathDefaultNamespace = optAttr "xpathDefaultNamespace" c
  , fieldId = optAttr "id" c
  , fieldAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  }

-- =========================================================
--  Parser: OpenContent / DefaultOpenContent
-- =========================================================

parseOpenContent :: Cursor -> OpenContent
parseOpenContent c = OpenContent
  { openContentMode = optAttr "mode" c
  , openContentId = optAttr "id" c
  , openContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , openContentAny = listToMaybe $ map parseAny (childrenOf "any" c)
  }

parseDefaultOpenContent :: Cursor -> DefaultOpenContent
parseDefaultOpenContent c = DefaultOpenContent
  { defaultOpenContentAppliesToEmpty = optAttr "appliesToEmpty" c
  , defaultOpenContentMode = optAttr "mode" c
  , defaultOpenContentId = optAttr "id" c
  , defaultOpenContentAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , defaultOpenContentAny = listToMaybe $ map parseAny (childrenOf "any" c)
  }

-- =========================================================
--  Parser: AltType
-- =========================================================

parseAltType :: Cursor -> AltType
parseAltType c = AltType
  { altTypeTest = optAttr "test" c
  , altTypeType = optAttrStrip "type" c
  , altTypeXpathDefaultNamespace = optAttr "xpathDefaultNamespace" c
  , altTypeId = optAttr "id" c
  , altTypeAnnotation = listToMaybe $ map parseAnnotation (childrenOf "annotation" c)
  , altTypeSimpleType = listToMaybe $ map parseSimpleType (childrenOf "simpleType" c)
  , altTypeComplexType = listToMaybe $ map parseComplexType (childrenOf "complexType" c)
  }
