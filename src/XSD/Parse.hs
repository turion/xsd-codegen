{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

-- | Very small XSD parser using xml-conduit.  This only handles a
-- minimal subset: schema with elements, simple and complex types
-- declared in-line or top-level.  Intended as a starting point; a
-- full implementation would mirror the entire specification.
module XSD.Parse
  ( parseSchema
  ) where

import XSD.Types
import Text.XML.Cursor (Cursor, fromDocument, attribute, element, laxElement, ($/), anyElement, node)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Maybe (listToMaybe)

import Text.XML as XML (parseText, def, Node(..), nameLocalName, elementName)
import Text.XML.Cursor

-- We parse from Text rather than bytes; xml-conduit provides parseText.
-- | Parse a schema document from 'Text'.
-- Returns either an error string or a 'Schema' value.
parseSchema :: Text -> Either String Schema
parseSchema txt = case XML.parseText XML.def (TL.fromStrict txt) of
  Left e -> Left (show e)
  Right doc -> Right (cursorToSchema (fromDocument doc))

-- | Build schema from root cursor.
cursorToSchema :: Cursor -> Schema
cursorToSchema cur =
  let attrs = attribute "targetNamespace" cur
      tns = listToMaybe attrs
      elems = concatMap cursorToElement (cur $/ elementAny "element")
      simples = concatMap cursorToSimpleType (cur $/ elementAny "simpleType")
      complexes = concatMap cursorToComplexType (cur $/ elementAny "complexType")
  in Schema tns elems simples complexes

-- | Utility to match any namespace for a given local name.
elementAny :: Text -> Axis
elementAny n = laxElement n

cursorToElement :: Cursor -> [Element]
cursorToElement c =
  let nameAttr = head (attribute "name" c)
      typeAttr = listToMaybe (attribute "type" c) >>= parseQName
      simpleChild = fmap parseSimpleType (listToMaybe (c $/ elementAny "simpleType"))
      complexChild = fmap parseComplexType (listToMaybe (c $/ elementAny "complexType"))
  in [ Element nameAttr typeAttr complexChild simpleChild ]

cursorToSimpleType :: Cursor -> [SimpleType]
cursorToSimpleType c = [parseSimpleType c]

parseSimpleType :: Cursor -> SimpleType
parseSimpleType c =
  let nameAttr = listToMaybe (attribute "name" c)
      restr = listToMaybe (c $/ elementAny "restriction") >>= parseRestriction
  in SimpleType nameAttr restr

parseRestriction :: Cursor -> Maybe Restriction
parseRestriction c = do
  base <- listToMaybe (attribute "base" c) >>= parseQName
  let facets = concatMap parseFacet (c $/ anyElement)
  return (Restriction base facets)

parseFacet :: Cursor -> [Facet]
parseFacet c = case node c of
  XML.NodeElement e ->
    let val = listToMaybe (attribute "value" c)
    in case XML.nameLocalName (XML.elementName e) of
      "minLength" ->
        maybe [] (\t -> [MinLength (read (T.unpack t))]) val
      "maxLength" ->
        maybe [] (\t -> [MaxLength (read (T.unpack t))]) val
      "pattern" ->
        maybe [] (\t -> [Pattern t]) val
      "enumeration" ->
        maybe [] (\t -> [Enumeration [t]]) val
      _ -> []
  _ -> []

cursorToComplexType :: Cursor -> [ComplexType]
cursorToComplexType c = [parseComplexType c]

parseComplexType :: Cursor -> ComplexType
parseComplexType c =
  let nameAttr = listToMaybe (attribute "name" c)
      elems = concatMap cursorToElement (c $/ elementAny "element")
  in ComplexType nameAttr elems

-- | Parse a qualified name in the form "prefix:local" or "local"
-- We ignore namespace resolution for simplicity.
parseQName :: Text -> Maybe TypeName
parseQName txt =
  let parts = T.splitOn ":" txt
  in case parts of
       [l] -> Just (Nothing, l)
       [p, l] -> Just (Just p, l)
       _ -> Nothing
