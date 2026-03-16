{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Template Haskell generator for creating Haskell types and
-- serialization/parsing functions from a simplified 'Schema'.
module XSD.Generate
  ( genFromSchema
  , generateHaskellCode
  ) where

import XSD.Types as XSD

import Language.Haskell.TH
import Language.Haskell.TH.Syntax as TH

import Data.Text (Text)
import qualified Data.Text as T
import Data.XML.Types as XML
import Data.Char (toUpper, toLower)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)

-- | Generate declarations from a schema.
genFromSchema :: Schema -> Q [Dec]
genFromSchema schema = fmap concat $ mapM genElement (schemaElements schema)

-- | Generate declarations for a single element.
genElement :: XSD.Element -> Q [Dec]
genElement el = do
  let baseName = mkName (toHsName (XSD.elementName el))
      typeName = baseName
      parserName = mkName $ "parse" ++ nameBase baseName
      rendererName = mkName $ "render" ++ nameBase baseName
      fieldName = mkName "_content"
      fieldType = ConT ''Text
      -- data type with single text field
      dataDec = DataD [] typeName [] Nothing
                [RecC typeName [(fieldName, Bang NoSourceUnpackedness NoSourceStrictness, fieldType)]]
                [DerivClause Nothing [ConT ''Show, ConT ''Eq]]
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseBody el typeName)) []]
      renderFun = FunD rendererName [Clause [VarP (mkName "v")] (NormalB (renderBody el)) []]
  pure [dataDec, parseFun, renderFun]

-- | Build parse body expression assuming Text content.
parseBody :: XSD.Element -> TH.Name -> Exp
parseBody el typeName =
  let elNameTxt = XSD.elementName el
      elVar = mkName "el"
      cond = InfixE
               (Just (AppE (VarE 'XML.nameLocalName) (AppE (VarE 'XML.elementName) (VarE elVar))))
               (VarE '(==))
               (Just (LitE (StringL (T.unpack elNameTxt))))
      bodyVal = AppE (ConE typeName) (AppE (VarE 'nodeContentToText) (VarE elVar))
  in CondE cond (AppE (ConE 'Just) bodyVal) (ConE 'Nothing)

-- | Build render body expression.
renderBody :: XSD.Element -> Exp
renderBody el =
  let elNameTxt = XSD.elementName el
      v = VarE (mkName "v")
      fieldAccess = AppE (VarE (mkName "_content")) v
      nameExp = AppE (AppE (AppE (ConE 'XML.Name)
                                (LitE (StringL (T.unpack elNameTxt))))
                       (ConE 'Nothing))
                       (ConE 'Nothing)
  in RecConE 'XML.Element
       [ (mkName "elementName", nameExp)
       , (mkName "elementAttributes", ListE [])
       , (mkName "elementNodes", ListE [AppE (ConE 'NodeContent) fieldAccess])
       ]

-- | Convert a local name into a valid Haskell identifier.
-- Replace hyphens with underscores etc.
toHsName :: Text -> String
toHsName = T.unpack . capitalize . T.map (\b -> if b == '-' then '_' else b)

capitalize :: Text -> Text
capitalize txt = case T.uncons txt of
  Nothing -> ""
  Just (c, rest) -> T.cons (toUpper c) rest

-- | Utilities used in generated code
-- extract text content from element (simplified)
nodeContentToText :: XML.Element -> Text
nodeContentToText e = T.concat [t | XML.NodeContent (XML.ContentText t) <- XML.elementNodes e]

-- | Generate Haskell source code from schema
generateHaskellCode :: XSD.Schema -> Text
generateHaskellCode schema = T.pack $ unlines $ [
  "{-# LANGUAGE OverloadedStrings #-}",
  "",
  "module XSD.GeneratedSchema where",
  "",
  "import qualified Data.Text as T",
  "import qualified Data.XML.Types as XML",
  "import Data.Time (Day, UTCTime)",
  "",
  "-- Generated types"
  ] ++ concatMap generateDataType (XSD.schemaComplexTypes schema) ++ [
  "",
  "-- Utility functions",
  "isElement :: T.Text -> XML.Element -> Bool",
  "isElement name el = XML.nameLocalName (XML.elementName el) == name",
  "",
  "parseElementWith :: T.Text -> (T.Text -> a) -> XML.Element -> Maybe a",
  "parseElementWith name ctor el = if isElement name el then Just (ctor (nodeContentToText el)) else Nothing",
  "",
  "renderElementWith :: T.Text -> T.Text -> XML.Element",
  "renderElementWith name content = XML.Element { XML.elementName = XML.Name name Nothing Nothing, XML.elementAttributes = [], XML.elementNodes = [XML.NodeContent (XML.ContentText content)] }",
  "",
  "nodeContentToText :: XML.Element -> T.Text",
  "nodeContentToText e = T.concat [t | XML.NodeContent (XML.ContentText t) <- XML.elementNodes e]",
  "",
  "-- Element parsers"
  ] ++ concatMap genParser (XSD.schemaElements schema) ++ [
  "",
  "-- Element renderers"
  ] ++ concatMap genRenderer (XSD.schemaElements schema) ++ [
  ""
  ]

genElementType :: XSD.Element -> [String]
genElementType el = [
  "data " ++ name ++ " = " ++ name ++ " { " ++ fieldName ++ " :: T.Text }"
  ]
  where name = T.unpack (capitalize (XSD.elementName el))
        fieldName = let n = name in (toLower (head n) : tail n) ++ "Content"

genParser :: XSD.Element -> [String]
genParser el = [
  "parse" ++ name ++ " :: XML.Element -> Maybe " ++ name,
  "parse" ++ name ++ " = parseElementWith \"" ++ T.unpack (XSD.elementName el) ++ "\" " ++ name
  ]
  where name = T.unpack (capitalize (XSD.elementName el))

genRenderer :: XSD.Element -> [String]
genRenderer el = [
  "render" ++ name ++ " :: T.Text -> XML.Element",
  "render" ++ name ++ " = renderElementWith \"" ++ T.unpack (XSD.elementName el) ++ "\""
  ]
  where name = T.unpack (capitalize (XSD.elementName el))
