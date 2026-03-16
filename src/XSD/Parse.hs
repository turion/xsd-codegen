{-# LANGUAGE OverloadedStrings #-}

-- | Very small XSD parser using xml-conduit.  This only handles a
-- minimal subset: schema with elements, simple and complex types
-- declared in-line or top-level.  Intended as a starting point; a
-- full implementation would mirror the entire specification.
module XSD.Parse
  ( parseSchema
  ) where

import qualified XSD.Types as XSD
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Maybe (listToMaybe)

import Text.XML as XML (parseText, def, Node(..), nameLocalName, elementName)
import Text.XML.Cursor

-- We parse from Text rather than bytes; xml-conduit provides parseText.
-- | Parse a schema document from 'Text'.
-- Returns either an error string or a 'Schema' value.
parseSchema :: Text -> Either String XSD.Schema
parseSchema txt = case XML.parseText XML.def (TL.fromStrict txt) of
  Left e -> Left (show e)
  Right doc -> Right (cursorToSchema (fromDocument doc))

-- | Build schema from root cursor.
cursorToSchema :: Cursor -> XSD.Schema
cursorToSchema cur =
  let attrs = attribute "targetNamespace" cur
      tns = listToMaybe attrs
      elems = concatMap cursorToElement (cur $/ elementAny "element")
      simples = concatMap cursorToSimpleType (cur $/ elementAny "simpleType")
      complexes = concatMap cursorToComplexType (cur $/ elementAny "complexType")
  in XSD.Schema tns elems simples complexes

-- | Utility to match any namespace for a given local name.
elementAny :: Text -> Axis
elementAny = laxElement

cursorToElement :: Cursor -> [XSD.Element]
cursorToElement c =
  let nameAttr = head (attribute "name" c)
      typeAttr = listToMaybe (attribute "type" c) >>= parseQName
      inlineCT = listToMaybe (c $/ elementAny "complexType") >>= Just . parseComplexType
  in [ XSD.Element { XSD.elementName = nameAttr, XSD.elementType = typeAttr, XSD.elementComplexType = inlineCT, XSD.elementMinOccurs = Nothing, XSD.elementMaxOccurs = Nothing, XSD.elementNillable = False, XSD.elementAbstract = False, XSD.elementSubstitutionGroup = Nothing, XSD.elementDefault = Nothing, XSD.elementFixed = Nothing } ]

cursorToSimpleType :: Cursor -> [XSD.SimpleType]
cursorToSimpleType c = [parseSimpleType c]

parseSimpleType :: Cursor -> XSD.SimpleType
parseSimpleType c =
  let nameAttr = listToMaybe (attribute "name" c)
      restr = listToMaybe (c $/ elementAny "restriction") >>= parseRestriction
  in XSD.SimpleType nameAttr restr

parseRestriction :: Cursor -> Maybe XSD.Restriction
parseRestriction c = do
  base <- listToMaybe (attribute "base" c) >>= parseQName
  let facets = concatMap parseFacet (c $/ anyElement)
  return (XSD.Restriction base facets)

parseFacet :: Cursor -> [XSD.Facet]
parseFacet c = case node c of
  XML.NodeElement e ->
    let val = listToMaybe (attribute "value" c)
    in case XML.nameLocalName (XML.elementName e) of
      "minLength" ->
        maybe [] (\t -> [XSD.MinLength (read (T.unpack t))]) val
      "maxLength" ->
        maybe [] (\t -> [XSD.MaxLength (read (T.unpack t))]) val
      "pattern" ->
        maybe [] (\t -> [XSD.Pattern t]) val
      "enumeration" ->
        maybe [] (\t -> [XSD.Enumeration [t]]) val
      _ -> []
  _ -> []

cursorToComplexType :: Cursor -> [XSD.ComplexType]
cursorToComplexType c = [parseComplexType c]

parseComplexType :: Cursor -> XSD.ComplexType
parseComplexType c =
  let nameAttr = listToMaybe (attribute "name" c)
      attrs = []  -- TODO: parse attributes
      seqVal = listToMaybe (c $/ elementAny "sequence") >>= Just . parseSequence
  in XSD.ComplexType nameAttr attrs seqVal

parseSequence :: Cursor -> XSD.Sequence
parseSequence c =
  let children = concatMap cursorToSeqElement (c $/ elementAny "element")
  in XSD.Sequence children

cursorToSeqElement :: Cursor -> [XSD.Element]
cursorToSeqElement c =
  let nameAttr = head (attribute "name" c)
      typeAttr = listToMaybe (attribute "type" c) >>= parseQName
      inlineCT = listToMaybe (c $/ elementAny "complexType") >>= Just . parseComplexType
  in [ XSD.Element { XSD.elementName = nameAttr, XSD.elementType = typeAttr, XSD.elementComplexType = inlineCT, XSD.elementMinOccurs = Nothing, XSD.elementMaxOccurs = Nothing, XSD.elementNillable = False, XSD.elementAbstract = False, XSD.elementSubstitutionGroup = Nothing, XSD.elementDefault = Nothing, XSD.elementFixed = Nothing } ]

-- | Parse a qualified name in the form "prefix:local" or "local"
-- We ignore namespace resolution for simplicity.
parseQName :: Text -> Maybe XSD.TypeName
parseQName txt =
  let parts = T.splitOn ":" txt
  in case parts of
       [l] -> Just (Nothing, l)
       [p, l] -> Just (Just p, l)
       _ -> Nothing
