{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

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
    -- * Sequential child parsing
  , parseSequenceChildren
  , seqLift
  , seqRequired
  , seqRequiredComplex
  , seqOptional
  , seqOptionalComplex
  , seqList
  , seqListComplex
  , seqOptionalList
  , seqOptionalListComplex
    -- * Element construction
  , textElement
  , wrapElement
  , wrapElementAttrs
    -- * Attribute handling
  , getAttr
  , getOptionalAttr
  , getAttrAs
  , getOptionalAttrAs
  , mkAttr
    -- * Typeclass
  , XSDParseable(..)
  ) where

import qualified Data.Text as T
import qualified Data.Text.Read as TR
import Data.List (partition)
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

-- | Extract child elements from an XML Element, filtering out elements
-- that belong to a different namespace than the parent.  Elements from a
-- foreign namespace (e.g. @\<script\/\>@ inside an @xs:schema@) are silently
-- ignored, which is required by the XSD spec and allows parsing XSD files
-- that embed non-schema markup.
childElements :: Data.XML.Types.Element -> [Data.XML.Types.Element]
childElements el =
  let parentNs = Data.XML.Types.nameNamespace (Data.XML.Types.elementName el)
      sameNs e = Data.XML.Types.nameNamespace (Data.XML.Types.elementName e) == parentNs
  in [e | Data.XML.Types.NodeElement e <- Data.XML.Types.elementNodes el, sameNs e]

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

-- | Wrap a list of child elements under a parent element with the given name and attributes.
wrapElementAttrs :: T.Text -> [(Data.XML.Types.Name, [Data.XML.Types.Content])] -> [Data.XML.Types.Element] -> Data.XML.Types.Element
wrapElementAttrs name attrs children =
  Data.XML.Types.Element
    { Data.XML.Types.elementName       = Data.XML.Types.Name name Nothing Nothing
    , Data.XML.Types.elementAttributes = attrs
    , Data.XML.Types.elementNodes      = map Data.XML.Types.NodeElement children
    }

-- =========================================================
--  Attribute handling
-- =========================================================

-- | Get a required text attribute from an element.
getAttr :: T.Text -> Data.XML.Types.Element -> Validation T.Text
getAttr attrName el =
  let attrs = Data.XML.Types.elementAttributes el
      match = [ v | (Data.XML.Types.Name n _ _, v) <- attrs, n == attrName ]
  in case match of
       ([ContentText t]:_) -> Success t
       _ -> vError $
         "Element <" ++ T.unpack (localName el)
         ++ ">: missing required attribute \"" ++ T.unpack attrName ++ "\""

-- | Get an optional text attribute from an element.
getOptionalAttr :: T.Text -> Data.XML.Types.Element -> Validation (Maybe T.Text)
getOptionalAttr attrName el =
  let attrs = Data.XML.Types.elementAttributes el
      match = [ v | (Data.XML.Types.Name n _ _, v) <- attrs, n == attrName ]
  in case match of
       ([ContentText t]:_) -> Success (Just t)
       _                   -> Success Nothing

-- | Get a required typed attribute from an element, applying a parser.
getAttrAs :: T.Text -> (T.Text -> Maybe a) -> Data.XML.Types.Element -> Validation a
getAttrAs attrName parser el =
  getAttr attrName el >>= \t ->
    case parser t of
      Just v  -> Success v
      Nothing -> vError $
        "Element <" ++ T.unpack (localName el)
        ++ ">: failed to parse attribute \"" ++ T.unpack attrName
        ++ "\" value \"" ++ T.unpack t ++ "\""

-- | Get an optional typed attribute from an element, applying a parser.
getOptionalAttrAs :: T.Text -> (T.Text -> Maybe a) -> Data.XML.Types.Element -> Validation (Maybe a)
getOptionalAttrAs attrName parser el =
  getOptionalAttr attrName el >>= \case
    Nothing -> Success Nothing
    Just t  -> case parser t of
      Just v  -> Success (Just v)
      Nothing -> vError $
        "Element <" ++ T.unpack (localName el)
        ++ ">: failed to parse attribute \"" ++ T.unpack attrName
        ++ "\" value \"" ++ T.unpack t ++ "\""

-- | Build a single XML attribute name-value pair.
mkAttr :: T.Text -> T.Text -> (Data.XML.Types.Name, [Data.XML.Types.Content])
mkAttr name val = (Data.XML.Types.Name name Nothing Nothing, [ContentText val])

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
--  Sequential child parsing
-- =========================================================

-- | A sequential parser over a list of child elements.
-- Tracks remaining children and collects errors.
newtype SeqParser a = SeqParser ([Data.XML.Types.Element] -> (Validation a, [Data.XML.Types.Element]))

instance Functor SeqParser where
  fmap f (SeqParser p) = SeqParser $ \cs ->
    let (va, cs') = p cs in (fmap f va, cs')

instance Applicative SeqParser where
  pure a = SeqParser $ \cs -> (Success a, cs)
  SeqParser pf <*> SeqParser pa = SeqParser $ \cs ->
    let (vf, cs')  = pf cs
        (va, cs'') = pa cs'
    in (vf <*> va, cs'')

-- | Run a sequential parser on the children of an element.
-- Validates the element name, then runs the child parsers in order.
-- Any unconsumed children are silently ignored (for robustness when parsing
-- XSD files that may contain non-schema child elements like annotations in
-- unexpected positions, processing instructions, etc.).
parseSequenceChildren :: T.Text -> Data.XML.Types.Element -> SeqParser a -> Validation a
parseSequenceChildren expectedName el (SeqParser p) =
  let actual = localName el
      nameCheck
        | actual == expectedName = Success ()
        | otherwise = vError $
            "Expected element <" ++ T.unpack expectedName
            ++ "> but got <" ++ T.unpack actual ++ ">"
      cs = childElements el
      (result, _remaining) = p cs
  in nameCheck *> result

-- | Lift a 'Validation' into a 'SeqParser' without consuming any children.
-- Useful for parsing XML attributes alongside sequential child parsing.
seqLift :: Validation a -> SeqParser a
seqLift v = SeqParser $ \cs -> (v, cs)

-- | Consume a required simple child element by name with a text parser.
seqRequired :: T.Text -> (T.Text -> Maybe a) -> SeqParser a
seqRequired expectedName parser = SeqParser $ \cs -> case cs of
  (c:rest)
    | localName c == expectedName ->
        case parser (nodeContentToText c) of
          Just v  -> (Success v, rest)
          Nothing -> (vError $
            "Element <" ++ T.unpack expectedName
            ++ ">: failed to parse value \""
            ++ T.unpack (nodeContentToText c) ++ "\"", rest)
    | otherwise -> (vError $
        "Expected child element <" ++ T.unpack expectedName
        ++ "> but got <" ++ T.unpack (localName c) ++ ">", cs)
  [] -> (vError $
    "Expected child element <" ++ T.unpack expectedName
    ++ "> but no more children", cs)

-- | Consume a required complex child element using a sub-parser.
seqRequiredComplex :: T.Text -> (Data.XML.Types.Element -> Validation a) -> SeqParser a
seqRequiredComplex expectedName subParser = SeqParser $ \cs -> case cs of
  (c:rest)
    | localName c == expectedName -> (subParser c, rest)
    | otherwise -> (vError $
        "Expected child element <" ++ T.unpack expectedName
        ++ "> but got <" ++ T.unpack (localName c) ++ ">", cs)
  [] -> (vError $
    "Expected child element <" ++ T.unpack expectedName
    ++ "> but no more children", cs)

-- | Consume an optional simple child element by name with a text parser.
-- Returns 'Nothing' if the next child doesn't match.
seqOptional :: T.Text -> (T.Text -> Maybe a) -> SeqParser (Maybe a)
seqOptional expectedName parser = SeqParser $ \cs -> case cs of
  (c:rest)
    | localName c == expectedName ->
        case parser (nodeContentToText c) of
          Just v  -> (Success (Just v), rest)
          Nothing -> (vError $
            "Element <" ++ T.unpack expectedName
            ++ ">: failed to parse value \""
            ++ T.unpack (nodeContentToText c) ++ "\"", rest)
  _ -> (Success Nothing, cs)

-- | Consume an optional complex child element using a sub-parser.
-- Returns 'Nothing' if the next child doesn't match.
seqOptionalComplex :: T.Text -> (Data.XML.Types.Element -> Validation a) -> SeqParser (Maybe a)
seqOptionalComplex expectedName subParser = SeqParser $ \cs -> case cs of
  (c:rest)
    | localName c == expectedName -> (Just <$> subParser c, rest)
  _ -> (Success Nothing, cs)

-- | Consume one or more consecutive child elements with the given name,
-- parsing each with a text parser. Returns a non-empty list.
seqList :: T.Text -> (T.Text -> Maybe a) -> SeqParser [a]
seqList expectedName parser = SeqParser $ \cs ->
  let (matching, rest) = span (\c -> localName c == expectedName) cs
  in if null matching
     then (vError $
       "Expected at least one child element <" ++ T.unpack expectedName
       ++ "> but " ++ case cs of
         [] -> "no more children"
         (c:_) -> "got <" ++ T.unpack (localName c) ++ ">", cs)
     else let parsed = map (\c -> case parser (nodeContentToText c) of
                              Just v  -> Success v
                              Nothing -> vError $
                                "Element <" ++ T.unpack expectedName
                                ++ ">: failed to parse value \""
                                ++ T.unpack (nodeContentToText c) ++ "\"")
                           matching
              combined = sequenceV parsed
          in (combined, rest)

-- | Consume one or more consecutive complex child elements with the given name.
-- Returns a non-empty list.
seqListComplex :: T.Text -> (Data.XML.Types.Element -> Validation a) -> SeqParser [a]
seqListComplex expectedName subParser = SeqParser $ \cs ->
  let (matching, rest) = span (\c -> localName c == expectedName) cs
  in if null matching
     then (vError $
       "Expected at least one child element <" ++ T.unpack expectedName
       ++ "> but " ++ case cs of
         [] -> "no more children"
         (c:_) -> "got <" ++ T.unpack (localName c) ++ ">", cs)
     else (sequenceV (map subParser matching), rest)

-- | Consume zero or more simple child elements with the given name,
-- collecting all matching elements regardless of their position among siblings
-- (bag parsing).  Returns an empty list if none match.
seqOptionalList :: T.Text -> (T.Text -> Maybe a) -> SeqParser [a]
seqOptionalList expectedName parser = SeqParser $ \cs ->
  let (matching, rest) = partition (\c -> localName c == expectedName) cs
      parsed = map (\c -> case parser (nodeContentToText c) of
                      Just v  -> Success v
                      Nothing -> vError $
                        "Element <" ++ T.unpack expectedName
                        ++ ">: failed to parse value \""
                        ++ T.unpack (nodeContentToText c) ++ "\"")
                   matching
  in (sequenceV parsed, rest)

-- | Consume zero or more complex child elements with the given name,
-- collecting all matching elements regardless of their position among siblings
-- (bag parsing).  Returns an empty list if none match.
seqOptionalListComplex :: T.Text -> (Data.XML.Types.Element -> Validation a) -> SeqParser [a]
seqOptionalListComplex expectedName subParser = SeqParser $ \cs ->
  let (matching, rest) = partition (\c -> localName c == expectedName) cs
  in (sequenceV (map subParser matching), rest)

-- | Sequence a list of Validations into a Validation of a list.
sequenceV :: [Validation a] -> Validation [a]
sequenceV [] = Success []
sequenceV (Success a : rest) = (a :) <$> sequenceV rest
sequenceV (Failure e : rest) = case sequenceV rest of
  Failure e2 -> Failure (e ++ e2)
  Success _  -> Failure e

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
