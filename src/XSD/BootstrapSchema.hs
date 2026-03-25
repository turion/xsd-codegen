-- | Comprehensive Haskell types representing the full XSD meta-schema.
--
-- This is the bootstrap schema that covers all constructs used in
-- XMLSchema.xsd, including complexContent/extension/restriction,
-- groups, attributeGroups, simpleContent, union, list, etc.
--
-- Parse.hs produces these types; Generate.hs consumes them.
module XSD.BootstrapSchema
  ( Schema(..)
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
  ) where

import Data.Text (Text)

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
