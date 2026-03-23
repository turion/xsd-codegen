-- | Haskell types representing the XSD meta-schema.
--
-- These are the types that 'XSD.Parse' produces and 'XSD.Generate'
-- consumes.  They mirror the relevant subset of the W3C XML Schema
-- Definition Language.
--
-- This file is /hand-written/ and serves as the bootstrap for
-- self-hosting.  The code generator uses these types to parse XSD
-- schemas and produce Haskell modules.  Eventually the generator
-- should be able to reproduce this module from XMLSchema.xsd.
module XSD.BootstrapSchema
  ( Schema(..)
  , Element(..)
  , ComplexType(..)
  , SimpleType(..)
  , Attribute(..)
  , Sequence(..)
  , Restriction(..)
  , MinLength(..)
  , MaxLength(..)
  , Pattern(..)
  , Enumeration(..)
  ) where

import Data.Text (Text)

-- =========================================================
--  Core structural types
-- =========================================================

-- | Top-level schema container.
data Schema = Schema
  { schemaTargetNamespace :: Maybe Text
  , schemaElements :: [Element]
  , schemaSimpleTypes :: [SimpleType]
  , schemaComplexTypes :: [ComplexType]
  }
  deriving (Eq, Show)

-- | Element declaration.
data Element = Element
  { elementName :: Text
  , elementType :: Maybe Text
  , elementMinOccurs :: Maybe Int
  , elementMaxOccurs :: Maybe Text
  , elementNillable :: Maybe Bool
  , elementAbstract :: Maybe Bool
  , elementSubstitutionGroup :: Maybe Text
  , elementDefault :: Maybe Text
  , elementFixed :: Maybe Text
  , elementComplexType :: Maybe ComplexType
  }
  deriving (Eq, Show)

-- | Complex type content model.
data ComplexType = ComplexType
  { complexTypeName :: Maybe Text
  , complexTypeAttributes :: [Attribute]
  , complexTypeSequence :: Maybe Sequence
  }
  deriving (Eq, Show)

-- | Sequence of elements.
data Sequence = Sequence
  { sequenceElements :: [Element]
  }
  deriving (Eq, Show)

-- | Simple type definition.
data SimpleType = SimpleType
  { simpleTypeName :: Maybe Text
  , simpleTypeRestriction :: Maybe Restriction
  }
  deriving (Eq, Show)

-- | Restriction with individual facet fields.
data Restriction = Restriction
  { restrictionBase :: Text
  , restrictionMinLength :: Maybe MinLength
  , restrictionMaxLength :: Maybe MaxLength
  , restrictionPattern :: Maybe Pattern
  , restrictionEnumerations :: [Enumeration]
  }
  deriving (Eq, Show)

-- | minLength facet.
data MinLength = MinLength
  { minLengthValue :: Int
  }
  deriving (Eq, Show)

-- | maxLength facet.
data MaxLength = MaxLength
  { maxLengthValue :: Int
  }
  deriving (Eq, Show)

-- | pattern facet.
data Pattern = Pattern
  { patternValue :: Text
  }
  deriving (Eq, Show)

-- | enumeration facet.
data Enumeration = Enumeration
  { enumerationValue :: Text
  }
  deriving (Eq, Show)

-- | Attribute declaration.
data Attribute = Attribute
  { attributeName :: Text
  , attributeType :: Maybe Text
  , attributeUse :: Maybe Text  -- ^ @"required"@, @"optional"@, or @"prohibited"@
  }
  deriving (Eq, Show)
