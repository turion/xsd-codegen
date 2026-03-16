{-# LANGUAGE OverloadedStrings #-}

-- | Common helper functions shared by all generated XSD parser modules.
--
-- This module provides:
--
-- * The 'Validation' applicative functor for error-collecting parsing
-- * Primitive XSD type parsers and renderers ('parseXsInt', 'renderXsInt', etc.)
-- * XML element construction and inspection ('textElement', 'wrapElement', 'checkElement', etc.)
-- * The 'XSDParseable' type class for a uniform parse\/render interface
module XSD.Helpers
  ( -- * Validation
    Validation(..)
  , validationToEither
  , eitherToValidation
  , vError
    -- * XSD primitive type parsers
  , parseXsInt
  , parseXsBool
  , parseXsDouble
    -- * XSD primitive type renderers
  , renderXsInt
  , renderXsBool
  , renderXsDouble
    -- * Element inspection
  , nodeContentToText
  , childElements
  , localName
  , checkElement
  , parseChild
    -- * Element construction
  , textElement
  , wrapElement
    -- * Typeclass
  , XSDParseable(..)
  ) where

import qualified Data.Text as T
import qualified Data.Text.Read as TR
import Data.XML.Types (Content(..))
import qualified Data.XML.Types

-- =========================================================
--  Validation applicative
-- =========================================================

-- | An applicative functor that collects errors.  Unlike 'Either',
-- the 'Applicative' instance for 'Validation' combines errors from
-- both sides of @\<*\>@ so all problems are reported at once.
data Validation a
  = Failure [String]
  | Success a
  deriving (Show, Eq)

instance Functor Validation where
  fmap f (Success a) = Success (f a)
  fmap _ (Failure e) = Failure e

instance Applicative Validation where
  pure = Success
  Success f  <*> Success a  = Success (f a)
  Failure e1 <*> Failure e2 = Failure (e1 ++ e2)
  Failure e  <*> _          = Failure e
  _          <*> Failure e  = Failure e

instance Monad Validation where
  Success a >>= f = f a
  Failure e >>= _ = Failure e

-- | Convert a 'Validation' to an 'Either'.
validationToEither :: Validation a -> Either [String] a
validationToEither (Success a) = Right a
validationToEither (Failure e) = Left e

-- | Convert an 'Either' to a 'Validation'.
eitherToValidation :: Either [String] a -> Validation a
eitherToValidation (Right a) = Success a
eitherToValidation (Left e)  = Failure e

-- | Fail with a single error message.
vError :: String -> Validation a
vError msg = Failure [msg]

-- =========================================================
--  Element inspection
-- =========================================================

-- | Extracts concatenated text content from an XML Element.
nodeContentToText :: Data.XML.Types.Element -> T.Text
nodeContentToText el = T.concat [t | Data.XML.Types.NodeContent (ContentText t) <- Data.XML.Types.elementNodes el]

-- | Extract child elements from an XML Element (ignoring text\/whitespace nodes).
childElements :: Data.XML.Types.Element -> [Data.XML.Types.Element]
childElements el = [e | Data.XML.Types.NodeElement e <- Data.XML.Types.elementNodes el]

-- | Get the local name of an element.
localName :: Data.XML.Types.Element -> T.Text
localName = Data.XML.Types.nameLocalName . Data.XML.Types.elementName

-- | Validate that an element has the expected local name and exactly @n@
-- children.  Returns the child list on success, collecting all errors.
checkElement :: T.Text -> Int -> Data.XML.Types.Element -> Validation [Data.XML.Types.Element]
checkElement expectedName expectedLen el =
  let actual = localName el
      cs = childElements el
      actualLen = length cs
      nameCheck
        | actual == expectedName = Success ()
        | otherwise = vError $
            "Expected element <" ++ T.unpack expectedName
            ++ "> but got <" ++ T.unpack actual ++ ">"
      lenCheck
        | actualLen == expectedLen = Success ()
        | otherwise = vError $
            "Element <" ++ T.unpack expectedName
            ++ ">: expected " ++ show expectedLen
            ++ " child element" ++ (if expectedLen == 1 then "" else "s")
            ++ " but got " ++ show actualLen
  in nameCheck *> lenCheck *> Success cs

-- | Parse the @i@-th child element: validate its local name, extract its
-- text content, and apply a typed parser.
--
-- Use @Just@ as the parser for plain @T.Text@ fields.
parseChild :: T.Text -> (T.Text -> Maybe a) -> [Data.XML.Types.Element] -> Int -> Validation a
parseChild expectedName parser cs i =
  let c = cs !! i
      actual = localName c
  in if actual /= expectedName
     then vError $
       "Child element " ++ show i ++ ": expected <"
       ++ T.unpack expectedName ++ "> but got <"
       ++ T.unpack actual ++ ">"
     else case parser (nodeContentToText c) of
       Just v  -> Success v
       Nothing -> vError $
         "Element <" ++ T.unpack expectedName
         ++ ">: failed to parse value \""
         ++ T.unpack (nodeContentToText c) ++ "\""

-- =========================================================
--  Element construction
-- =========================================================

-- | Create a simple XML element containing a single text node.
textElement :: T.Text -> T.Text -> Data.XML.Types.Element
textElement name content =
  Data.XML.Types.Element
    { Data.XML.Types.elementName       = Data.XML.Types.Name name Nothing Nothing
    , Data.XML.Types.elementAttributes = []
    , Data.XML.Types.elementNodes      = [Data.XML.Types.NodeContent (ContentText content)]
    }

-- | Wrap a list of child elements under a parent element with the given name.
wrapElement :: T.Text -> [Data.XML.Types.Element] -> Data.XML.Types.Element
wrapElement name children =
  Data.XML.Types.Element
    { Data.XML.Types.elementName       = Data.XML.Types.Name name Nothing Nothing
    , Data.XML.Types.elementAttributes = []
    , Data.XML.Types.elementNodes      = map Data.XML.Types.NodeElement children
    }

-- =========================================================
--  Primitive type parsers
-- =========================================================

-- | Parse xs:int from text content.
parseXsInt :: T.Text -> Maybe Int
parseXsInt t = case TR.signed TR.decimal (T.strip t) of
  Right (n, rest) | T.null rest -> Just n
  _ -> Nothing

-- | Render an 'Int' to text.
renderXsInt :: Int -> T.Text
renderXsInt = T.pack . show

-- | Parse xs:boolean from text content.
parseXsBool :: T.Text -> Maybe Bool
parseXsBool t = case T.strip t of
  "true"  -> Just True
  "1"     -> Just True
  "false" -> Just False
  "0"     -> Just False
  _       -> Nothing

-- | Render a 'Bool' to text.
renderXsBool :: Bool -> T.Text
renderXsBool True  = "true"
renderXsBool False = "false"

-- | Parse xs:double\/float from text content.
parseXsDouble :: T.Text -> Maybe Double
parseXsDouble t = case TR.double (T.strip t) of
  Right (n, rest) | T.null rest -> Just n
  _ -> Nothing

-- | Render a 'Double' to text.
renderXsDouble :: Double -> T.Text
renderXsDouble = T.pack . show

-- =========================================================
--  Typeclass
-- =========================================================

-- | Type class for types that can be parsed from and rendered to
-- 'Data.XML.Types.Element'.  Generated single-root schemas get an
-- instance automatically; multi-root schemas get one instance per
-- root element type.
class XSDParseable a where
  parseXML  :: Data.XML.Types.Element -> Validation a
  renderXML :: a -> Data.XML.Types.Element
