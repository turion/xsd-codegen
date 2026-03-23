{-# LANGUAGE OverloadedStrings #-}

-- | Very small XSD parser using xml-conduit.  This only handles a
-- minimal subset: schema with elements, simple and complex types
-- declared in-line or top-level.  Intended as a starting point; a
-- full implementation would mirror the entire specification.
module XSD.Parse
  ( parseSchema
  ) where

import qualified XSD.GeneratedXSDSchema as XSD
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Data.Maybe (listToMaybe, mapMaybe)
import Text.Read (readMaybe)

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
      typeAttr = listToMaybe (attribute "type" c) >>= parseTypeName
      inlineCT = listToMaybe (c $/ elementAny "complexType") >>= Just . parseComplexType
      minOcc = listToMaybe (attribute "minOccurs" c) >>= readMaybe . T.unpack
      maxOcc = listToMaybe (attribute "maxOccurs" c)
  in [ XSD.Element
        { XSD.elementName = nameAttr
        , XSD.elementType = typeAttr
        , XSD.elementMinOccurs = minOcc
        , XSD.elementMaxOccurs = maxOcc
        , XSD.elementNillable = Nothing
        , XSD.elementAbstract = Nothing
        , XSD.elementSubstitutionGroup = Nothing
        , XSD.elementDefault = Nothing
        , XSD.elementFixed = Nothing
        , XSD.elementComplexType = inlineCT
        }
     ]

cursorToSimpleType :: Cursor -> [XSD.SimpleType]
cursorToSimpleType c = [parseSimpleType c]

parseSimpleType :: Cursor -> XSD.SimpleType
parseSimpleType c =
  let nameAttr = listToMaybe (attribute "name" c)
      restr = listToMaybe (c $/ elementAny "restriction") >>= parseRestriction
  in XSD.SimpleType nameAttr restr

parseRestriction :: Cursor -> Maybe XSD.Restriction
parseRestriction c = do
  base <- listToMaybe (attribute "base" c) >>= parseTypeName
  let children = c $/ anyElement
      ml   = listToMaybe $ mapMaybe (parseFacetAs "minLength" (\t -> XSD.MinLength (read (T.unpack t)))) children
      mxl  = listToMaybe $ mapMaybe (parseFacetAs "maxLength" (\t -> XSD.MaxLength (read (T.unpack t)))) children
      pat  = listToMaybe $ mapMaybe (parseFacetAs "pattern" XSD.Pattern) children
      enums = mapMaybe (parseFacetAs "enumeration" XSD.Enumeration) children
  return (XSD.Restriction base ml mxl pat enums)

-- | Try to parse a cursor as a specific facet element.
parseFacetAs :: Text -> (Text -> a) -> Cursor -> Maybe a
parseFacetAs facetName mk c = case node c of
  XML.NodeElement e
    | XML.nameLocalName (XML.elementName e) == facetName ->
        mk <$> listToMaybe (attribute "value" c)
  _ -> Nothing

cursorToComplexType :: Cursor -> [XSD.ComplexType]
cursorToComplexType c = [parseComplexType c]

parseComplexType :: Cursor -> XSD.ComplexType
parseComplexType c =
  let nameAttr = listToMaybe (attribute "name" c)
      attrs = concatMap parseAttribute (c $/ elementAny "attribute")
      seqVal = listToMaybe (c $/ elementAny "sequence") >>= Just . parseSequence
  in XSD.ComplexType nameAttr attrs seqVal

parseSequence :: Cursor -> XSD.Sequence
parseSequence c =
  let -- Walk children in order, handling both <xs:element> and <xs:choice>
      children = concatMap parseSeqChild (c $/ anyElement)
  in XSD.Sequence children

-- | Parse a child of a <xs:sequence>, which can be an <xs:element> or <xs:choice>.
parseSeqChild :: Cursor -> [XSD.Element]
parseSeqChild c = case node c of
  XML.NodeElement e -> case XML.nameLocalName (XML.elementName e) of
    "element" -> cursorToSeqElement c
    "choice"  -> parseChoiceAsOptional c
    _         -> []
  _ -> []

-- | Parse a <xs:choice> block within a sequence.
-- All elements from all alternatives are included as optional (minOccurs=0).
parseChoiceAsOptional :: Cursor -> [XSD.Element]
parseChoiceAsOptional c =
  let -- Direct element children of the choice
      directElems = concatMap cursorToSeqElement (c $/ elementAny "element")
      -- Elements inside nested sequences within the choice
      nestedSeqElems = concatMap (\sq -> concatMap cursorToSeqElement (sq $/ elementAny "element"))
                                 (c $/ elementAny "sequence")
      allElems = directElems ++ nestedSeqElems
  in map makeOptional allElems

-- | Force an element to be optional (minOccurs=0).
makeOptional :: XSD.Element -> XSD.Element
makeOptional el = el { XSD.elementMinOccurs = Just 0 }

cursorToSeqElement :: Cursor -> [XSD.Element]
cursorToSeqElement c =
  let nameAttr = head (attribute "name" c)
      typeAttr = listToMaybe (attribute "type" c) >>= parseTypeName
      inlineCT = listToMaybe (c $/ elementAny "complexType") >>= Just . parseComplexType
      minOcc = listToMaybe (attribute "minOccurs" c) >>= readMaybe . T.unpack
      maxOcc = listToMaybe (attribute "maxOccurs" c)
  in [ XSD.Element
        { XSD.elementName = nameAttr
        , XSD.elementType = typeAttr
        , XSD.elementMinOccurs = minOcc
        , XSD.elementMaxOccurs = maxOcc
        , XSD.elementNillable = Nothing
        , XSD.elementAbstract = Nothing
        , XSD.elementSubstitutionGroup = Nothing
        , XSD.elementDefault = Nothing
        , XSD.elementFixed = Nothing
        , XSD.elementComplexType = inlineCT
        }
     ]

-- | Parse a type name, stripping any namespace prefix.
-- "xs:string" -> "string", "tns:Foo" -> "Foo", "Foo" -> "Foo"
parseTypeName :: Text -> Maybe Text
parseTypeName txt =
  let parts = T.splitOn ":" txt
  in case parts of
       [l] -> Just l
       [_, l] -> Just l
       _ -> Nothing

-- | Parse an xs:attribute declaration.
parseAttribute :: Cursor -> [XSD.Attribute]
parseAttribute c =
  let nameAttr = listToMaybe (attribute "name" c)
      typeAttr = listToMaybe (attribute "type" c) >>= parseTypeName
      useAttr  = listToMaybe (attribute "use" c)
  in case nameAttr of
       Just n  -> [XSD.Attribute n typeAttr useAttr]
       Nothing -> []
