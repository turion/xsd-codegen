-- | Basic types representing XML Schema (XSD) constructs.
module XSD.Types
  ( Schema(..)
  , Element(..)
  , ComplexType(..)
  , SimpleType(..)
  , Attribute(..)
  , Sequence(..)
  , ElementRef(..)
  , TypeName
  , QName
  , XsdString
  , XsdInt
  , XsdBool
  , XsdDate
  , XsdDateTime
  , Restriction(..)
  , Facet(..)
  , AnyAttribute(..)
  , ComplexContent(..)
  , OpenContent(..)
  , DefaultOpenContent(..)
  , SimpleContent(..)
  , All(..)
  , Choice(..)
  , Group(..)
  , Any(..)
  , AttributeGroup(..)
  , Include(..)
  , Redefine(..)
  , Override(..)
  , Import(..)
  , Selector(..)
  , Field(..)
  , Unique(..)
  , Key(..)
  , Keyref(..)
  , Notation(..)
  , Appinfo(..)
  , Documentation(..)
  , Annotation(..)
  , List(..)
  , Union(..)
  , MinExclusive(..)
  , MinInclusive(..)
  , MaxExclusive(..)
  , MaxInclusive(..)
  , TotalDigits(..)
  , FractionDigits(..)
  , Length(..)
  , WhiteSpace(..)
  , Assertion(..)
  , ExplicitTimezone(..)
  ) where

import Data.Text (Text)
import Data.Time (Day, UTCTime)

-- | Qualified name (namespace URI, local name)
type QName = (Maybe Text, Text)

-- | A name referring to a type, possibly qualified.
type TypeName = QName

-- | Basic XML Schema built-in datatypes as Haskell synonyms.
-- For a full implementation one would map each builtin to a
-- proper Haskell type and provide parsing/validation.
type XsdString = Text
type XsdInt = Integer
type XsdBool = Bool
type XsdDate = Day
type XsdDateTime = UTCTime

-- | Facets on simple type restrictions.
data Facet
  = MinLength Int
  | MaxLength Int
  | Pattern Text
  | Enumeration [Text]
  deriving (Eq, Show)

-- | Restriction base and its facets.
data Restriction = Restriction
  { restrictionBase :: TypeName
  , restrictionFacets :: [Facet]
  }
  deriving (Eq, Show)

-- | Attribute declaration.
data Attribute = Attribute
  { attributeName :: Text
  , attributeType :: Maybe TypeName
  }
  deriving (Eq, Show)

-- | Element reference in sequences.
data ElementRef = ElementRef
  { elementRefName :: Text
  , elementRefMinOccurs :: Maybe Int
  , elementRefMaxOccurs :: Maybe Int
  }
  deriving (Eq, Show)

-- | Sequence of elements.
newtype Sequence = Sequence
  { sequenceElements :: [Element]
  }
  deriving (Eq, Show)

-- | Simple type definition.
data SimpleType = SimpleType
  { simpleTypeName :: Maybe Text
  , simpleTypeRestriction :: Maybe Restriction
  }
  deriving (Eq, Show)

-- | Complex type content model.
data ComplexType = ComplexType
  { complexTypeName :: Maybe Text
  , complexTypeAttributes :: [Attribute]
  , complexTypeSequence :: Maybe Sequence
  }
  deriving (Eq, Show)

-- | Element declaration.
data Element = Element
  { elementName :: Text
  , elementType :: Maybe TypeName
  , elementComplexType :: Maybe ComplexType
  , elementMinOccurs :: Maybe Int
  , elementMaxOccurs :: Maybe Int
  , elementNillable :: Bool
  , elementAbstract :: Bool
  , elementSubstitutionGroup :: Maybe Text
  , elementDefault :: Maybe Text
  , elementFixed :: Maybe Text
  }
  deriving (Eq, Show)

-- | Top-level schema container.
data Schema = Schema
  { schemaTargetNamespace :: Maybe Text
  , schemaElements :: [Element]
  , schemaSimpleTypes :: [SimpleType]
  , schemaComplexTypes :: [ComplexType]
  }
  deriving (Eq, Show)

-- Additional types for full XSD schema
data AnyAttribute = AnyAttribute deriving (Eq, Show)
data ComplexContent = ComplexContent deriving (Eq, Show)
data OpenContent = OpenContent deriving (Eq, Show)
data DefaultOpenContent = DefaultOpenContent deriving (Eq, Show)
data SimpleContent = SimpleContent deriving (Eq, Show)
data All = All deriving (Eq, Show)
data Choice = Choice deriving (Eq, Show)
data Group = Group deriving (Eq, Show)
data Any = Any deriving (Eq, Show)
data AttributeGroup = AttributeGroup deriving (Eq, Show)
data Include = Include deriving (Eq, Show)
data Redefine = Redefine deriving (Eq, Show)
data Override = Override deriving (Eq, Show)
data Import = Import deriving (Eq, Show)
data Selector = Selector deriving (Eq, Show)
data Field = Field deriving (Eq, Show)
data Unique = Unique deriving (Eq, Show)
data Key = Key deriving (Eq, Show)
data Keyref = Keyref deriving (Eq, Show)
data Notation = Notation deriving (Eq, Show)
data Appinfo = Appinfo deriving (Eq, Show)
data Documentation = Documentation deriving (Eq, Show)
data Annotation = Annotation deriving (Eq, Show)
data List = List deriving (Eq, Show)
data Union = Union deriving (Eq, Show)
data MinExclusive = MinExclusive deriving (Eq, Show)
data MinInclusive = MinInclusive deriving (Eq, Show)
data MaxExclusive = MaxExclusive deriving (Eq, Show)
data MaxInclusive = MaxInclusive deriving (Eq, Show)
data TotalDigits = TotalDigits deriving (Eq, Show)
data FractionDigits = FractionDigits deriving (Eq, Show)
data Length = Length deriving (Eq, Show)
data WhiteSpace = WhiteSpace deriving (Eq, Show)
data Assertion = Assertion deriving (Eq, Show)
data ExplicitTimezone = ExplicitTimezone deriving (Eq, Show)
