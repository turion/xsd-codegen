{-# LANGUAGE OverloadedStrings #-}

-- | Shared flat-IR data types for XSD code generators.
--
-- 'FlatElement', 'FlatChild', and 'FlatAttr' form the intermediate
-- representation that all Generate* modules produce and that
-- "XSD.GenerateBootstrap" consumes for Template Haskell emission.
module XSD.Generate.Helpers
  ( FlatElement (..)
  , FlatChild (..)
  , FlatAttr (..)
  , collectAllFlat
  ) where

import Data.Text (Text)

-- =========================================================
--  Flat intermediate representation
-- =========================================================

-- | A flat element with all references resolved.
data FlatElement = FlatElement
  { flatElemName      :: Text
  , flatElemXmlName   :: Text
  , flatElemAttrs     :: [FlatAttr]
  , flatElemChildren  :: [FlatChild]
  , flatElemIsSimple  :: Bool
  , flatElemMinOccurs :: Maybe Text
  , flatElemMaxOccurs :: Maybe Text
  }
  deriving (Show, Eq)

data FlatAttr = FlatAttr
  { flatAttrName     :: Text
  , flatAttrType     :: Maybe Text
  , flatAttrRequired :: Bool
  }
  deriving (Show, Eq)

data FlatChild = FlatChild
  { flatChildName     :: Text
  , flatChildXmlName  :: Text
  , flatChildType     :: Maybe Text
  , flatChildComplex  :: Maybe FlatElement
  , flatChildOptional :: Bool
  , flatChildIsList   :: Bool
  }
  deriving (Show, Eq)

-- =========================================================
--  Utility
-- =========================================================

-- | Collect a 'FlatElement' and all its recursive complex-child
-- descendants, leaves first.
collectAllFlat :: FlatElement -> [FlatElement]
collectAllFlat fe =
  let childFlats = [ cf | child <- flatElemChildren fe, Just cf <- [flatChildComplex child] ]
  in concatMap collectAllFlat childFlats ++ [fe]
