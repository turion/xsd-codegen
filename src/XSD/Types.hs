{-# LANGUAGE OverloadedStrings #-}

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
data Sequence = Sequence
  { sequenceElements :: [ElementRef]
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
