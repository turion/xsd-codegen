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
import Data.Char (toUpper)

-- | Generate declarations from a schema.
-- For every element, generates a data type, parser, renderer,
-- and an 'XSDParseable' instance.
-- When the schema has more than one root element, also generates
-- a sum type covering all roots with a monomorphic parser\/renderer.
genFromSchema :: Schema -> Q [Dec]
genFromSchema schema = do
  perElement <- concat <$> mapM genElement (schemaElements schema)
  sumDecs <- if length (schemaElements schema) > 1
             then genSumType schema
             else pure []
  pure (perElement ++ sumDecs)

-- | Generate declarations for a single element.
-- If the element has an inline complexType with a sequence, generate a
-- record with one field per child element.  Otherwise fall back to a
-- simple newtype wrapper around T.Text.
genElement :: XSD.Element -> Q [Dec]
genElement el = case XSD.elementComplexType el of
  Just ct | Just sq <- XSD.complexTypeSequence ct ->
    genComplexElement el (XSD.sequenceElements sq)
  _ -> genSimpleElement el

-- | Generate for an element with simple text content (no complex type).
genSimpleElement :: XSD.Element -> Q [Dec]
genSimpleElement el = do
  let baseName     = mkName (toHsName (XSD.elementName el))
      typeName     = baseName
      parserName   = mkName $ "parse" ++ nameBase baseName
      rendererName = mkName $ "render" ++ nameBase baseName
      fieldName    = mkName "_content"
      fieldType    = ConT (mkName "T.Text")
      xmlElement   = ConT (mkName "Data.XML.Types.Element")
      validTy      = ConT (mkName "XSD.Helpers.Validation")
      dataDec = NewtypeD [] typeName [] Nothing
                (RecC typeName [(fieldName, Bang NoSourceUnpackedness NoSourceStrictness, fieldType)])
                [DerivClause Nothing [ConT (mkName "Show"), ConT (mkName "Eq")]]
      parseSig = SigD parserName (ArrowT `AppT` xmlElement `AppT` (validTy `AppT` ConT typeName))
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseSimpleBody el typeName)) []]
      renderSig = SigD rendererName (ArrowT `AppT` ConT typeName `AppT` xmlElement)
      renderFun = FunD rendererName [Clause [ConP typeName [] [VarP (mkName "c")]] (NormalB (renderSimpleBody el)) []]
      inst = mkXsdParseableInstance typeName parserName rendererName
  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

-- | Generate for an element whose inline complexType has a sequence of children.
genComplexElement :: XSD.Element -> [XSD.Element] -> Q [Dec]
genComplexElement el children = do
  let baseName     = mkName (toHsName (XSD.elementName el))
      typeName     = baseName
      parserName   = mkName $ "parse" ++ nameBase baseName
      rendererName = mkName $ "render" ++ nameBase baseName
      xmlElement   = ConT (mkName "Data.XML.Types.Element")
      validTy      = ConT (mkName "XSD.Helpers.Validation")

      -- Build record fields: one per child
      mkRecField child =
        let fldName = mkName $ toFieldName (XSD.elementName el) (XSD.elementName child)
            fldType = xsdTypeToHaskell (XSD.elementType child)
        in (fldName, Bang NoSourceUnpackedness NoSourceStrictness, fldType)

      recFields = map mkRecField children

      dataDec = DataD [] typeName [] Nothing
                [RecC typeName recFields]
                [DerivClause Nothing [ConT (mkName "Show"), ConT (mkName "Eq")]]

      parseSig = SigD parserName (ArrowT `AppT` xmlElement `AppT` (validTy `AppT` ConT typeName))
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseComplexBody el children typeName)) []]

      renderSig = SigD rendererName (ArrowT `AppT` ConT typeName `AppT` xmlElement)
      renderVarName = if null children then mkName "_v" else mkName "v"
      renderFun = FunD rendererName [Clause [VarP renderVarName] (NormalB (renderComplexBody el children)) []]

      inst = mkXsdParseableInstance typeName parserName rendererName

  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

-- | Generate an @instance XSDParseable T where ...@ declaration.
mkXsdParseableInstance :: TH.Name -> TH.Name -> TH.Name -> Dec
mkXsdParseableInstance typeName parserName rendererName =
  InstanceD Nothing []
    (AppT (ConT (mkName "XSD.Helpers.XSDParseable")) (ConT typeName))
    [ FunD (mkName "parseXML")  [Clause [] (NormalB (VarE parserName)) []]
    , FunD (mkName "renderXML") [Clause [] (NormalB (VarE rendererName)) []]
    ]

-- =========================================================
--  Sum type generation for multi-root schemas
-- =========================================================

-- | Generate a sum type, parser, renderer, and XSDParseable instance
-- for a schema with multiple root elements.
genSumType :: Schema -> Q [Dec]
genSumType schema = do
  let elements  = schemaElements schema
      sumTyName = mkName "Root"
      xmlElement = ConT (mkName "Data.XML.Types.Element")
      validTy    = ConT (mkName "XSD.Helpers.Validation")

      -- One constructor per root element: RootCircle Circle | RootRectangle Rectangle
      mkCon el =
        let hsName = toHsName (XSD.elementName el)
            conName = mkName $ "Root" ++ hsName
        in NormalC conName [(Bang NoSourceUnpackedness NoSourceStrictness, ConT (mkName hsName))]

      dataDec = DataD [] sumTyName [] Nothing
                (map mkCon elements)
                [DerivClause Nothing [ConT (mkName "Show"), ConT (mkName "Eq")]]

      parserName   = mkName "parseRoot"
      rendererName = mkName "renderRoot"

      -- parseRoot :: Element -> Validation Root
      parseSig = SigD parserName (ArrowT `AppT` xmlElement `AppT` (validTy `AppT` ConT sumTyName))
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseSumBody elements)) []]

      -- renderRoot :: Root -> Element
      renderSig = SigD rendererName (ArrowT `AppT` ConT sumTyName `AppT` xmlElement)
      renderFun = FunD rendererName (map mkRenderClause elements)

      inst = mkXsdParseableInstance sumTyName parserName rendererName

  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

-- | Build the parse body for a sum type.
-- Tries each element's parser by name, selecting the first match.
-- @
-- case localName el of
--   "circle"    -> RootCircle    <$> parseCircle el
--   "rectangle" -> RootRectangle <$> parseRectangle el
--   _           -> vError "..."
-- @
parseSumBody :: [XSD.Element] -> Exp
parseSumBody elements =
  let elVar = mkName "el"
      -- case XSD.Helpers.localName el of ...
      scrutinee = AppE (VarE (mkName "XSD.Helpers.localName")) (VarE elVar)
      mkMatch el =
        let xmlName = T.unpack (XSD.elementName el)
            hsName  = toHsName (XSD.elementName el)
            conName = mkName $ "Root" ++ hsName
            parserN = mkName $ "parse" ++ hsName
            -- RootFoo <$> parseFoo el
            body = InfixE
              (Just (ConE conName))
              (VarE (mkName "fmap"))
              (Just (AppE (VarE parserN) (VarE elVar)))
        in Match (LitP (StringL xmlName)) (NormalB body) []
      fallback =
        let allNames = map (T.unpack . XSD.elementName) elements
            -- Build: vError ("Expected one of [...] but got <" ++ T.unpack (localName el) ++ ">")
            errExpr = AppE (VarE (mkName "XSD.Helpers.vError"))
              (InfixE
                (Just (LitE (StringL ("Expected one of " ++ show allNames ++ " but got <"))))
                (VarE (mkName "++"))
                (Just (InfixE
                  (Just (AppE (VarE (mkName "T.unpack"))
                              (AppE (VarE (mkName "XSD.Helpers.localName")) (VarE elVar))))
                  (VarE (mkName "++"))
                  (Just (LitE (StringL ">"))))))
        in Match WildP (NormalB errExpr) []
  in CaseE scrutinee (map mkMatch elements ++ [fallback])

-- | Build a render clause for one constructor of the sum type.
-- @renderRoot (RootCircle x) = renderCircle x@
mkRenderClause :: XSD.Element -> Clause
mkRenderClause el =
  let hsName   = toHsName (XSD.elementName el)
      conName  = mkName $ "Root" ++ hsName
      rendName = mkName $ "render" ++ hsName
      xName    = mkName "x"
  in Clause [ConP conName [] [VarP xName]] (NormalB (AppE (VarE rendName) (VarE xName))) []

-- =========================================================
--  XSD type mapping
-- =========================================================

-- | Map an XSD built-in type to a Haskell type.
xsdTypeToHaskell :: Maybe TypeName -> Type
xsdTypeToHaskell Nothing = ConT (mkName "T.Text")
xsdTypeToHaskell (Just (_, local)) = case local of
  "string"   -> ConT (mkName "T.Text")
  "int"      -> ConT (mkName "Int")
  "integer"  -> ConT (mkName "Int")
  "long"     -> ConT (mkName "Int")
  "short"    -> ConT (mkName "Int")
  "byte"     -> ConT (mkName "Int")
  "boolean"  -> ConT (mkName "Bool")
  "double"   -> ConT (mkName "Double")
  "float"    -> ConT (mkName "Double")
  "decimal"  -> ConT (mkName "Double")
  _          -> ConT (mkName "T.Text")

-- | Map an XSD type name to the parser function name in generated code.
xsdTypeParserName :: Maybe TypeName -> String
xsdTypeParserName Nothing = "Just"
xsdTypeParserName (Just (_, local)) = case local of
  "string"   -> "Just"
  "int"      -> "XSD.Helpers.parseXsInt"
  "integer"  -> "XSD.Helpers.parseXsInt"
  "long"     -> "XSD.Helpers.parseXsInt"
  "short"    -> "XSD.Helpers.parseXsInt"
  "byte"     -> "XSD.Helpers.parseXsInt"
  "boolean"  -> "XSD.Helpers.parseXsBool"
  "double"   -> "XSD.Helpers.parseXsDouble"
  "float"    -> "XSD.Helpers.parseXsDouble"
  "decimal"  -> "XSD.Helpers.parseXsDouble"
  _          -> "Just"

-- =========================================================
--  Parse body generation
-- =========================================================

-- | Build parse body for a simple (text-only) element.
-- Uses Applicative style with Validation:
-- @
-- checkElement "foo" 0 el *> (Success (Foo (nodeContentToText el)))
-- @
parseSimpleBody :: XSD.Element -> TH.Name -> Exp
parseSimpleBody el typeName =
  let elVar   = mkName "el"
      checkE  = AppE (AppE (AppE (VarE (mkName "XSD.Helpers.checkElement"))
                                 (LitE (StringL (T.unpack (XSD.elementName el)))))
                           (LitE (IntegerL 0)))
                     (VarE elVar)
      body    = AppE (ConE (mkName "XSD.Helpers.Success"))
                     (AppE (ConE typeName) (AppE (VarE (mkName "XSD.Helpers.nodeContentToText")) (VarE elVar)))
  in InfixE (Just checkE) (VarE (mkName "*>")) (Just body)

-- | Build parse body for a complex element with a sequence of children.
-- Uses Applicative style with Validation:
-- @
-- checkElement "foo" 2 el >>= \cs ->
--   Foo <$> parseChild "a" Just cs 0
--       <*> parseChild "b" parseXsInt cs 1
-- @
--
-- For zero children:
-- @
-- checkElement "foo" 0 el *> Success (Foo)
-- @
parseComplexBody :: XSD.Element -> [XSD.Element] -> TH.Name -> Exp
parseComplexBody el children typeName =
  let elVar      = mkName "el"
      nChildren  = length children
      csName     = if nChildren == 0 then mkName "_cs" else mkName "cs"

      checkE  = AppE (AppE (AppE (VarE (mkName "XSD.Helpers.checkElement"))
                                 (LitE (StringL (T.unpack (XSD.elementName el)))))
                           (LitE (IntegerL (fromIntegral nChildren))))
                     (VarE elVar)

  in if nChildren == 0
     then -- checkElement "foo" 0 el *> Success (Foo)
       InfixE (Just checkE) (VarE (mkName "*>"))
              (Just (AppE (ConE (mkName "XSD.Helpers.Success")) (ConE typeName)))
     else -- checkElement ... el >>= \cs -> Constructor <$> parseChild ... <*> parseChild ...
       let mkParseExpr (i, child) =
             let parserFn  = xsdTypeParserName (XSD.elementType child)
                 childName = T.unpack (XSD.elementName child)
             in AppE (AppE (AppE (AppE (VarE (mkName "XSD.Helpers.parseChild"))
                                       (LitE (StringL childName)))
                                 (VarE (mkName parserFn)))
                           (VarE csName))
                     (LitE (IntegerL (fromIntegral i)))

           -- Constructor <$> first <*> second <*> ...
           firstParse = mkParseExpr (0 :: Int, head children)
           restParses = map mkParseExpr (zip [1 :: Int ..] (tail children))

           -- fmap Constructor firstParse
           applicativeChain = foldl
             (\acc p -> InfixE (Just acc) (VarE (mkName "<*>")) (Just p))
             (InfixE (Just (ConE typeName)) (VarE (mkName "<$>")) (Just firstParse))
             restParses

           -- \cs -> applicativeChain
           lambdaExpr = LamE [VarP csName] applicativeChain

       in -- checkElement ... >>= \cs -> ...
          InfixE (Just checkE) (VarE (mkName ">>=")) (Just lambdaExpr)

-- =========================================================
--  Render body generation
-- =========================================================

-- | Build render body for a simple (text-only) element.
renderSimpleBody :: XSD.Element -> Exp
renderSimpleBody el =
  AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
             (LitE (StringL (T.unpack (XSD.elementName el)))))
       (VarE (mkName "c"))

-- | Build render body for a complex element with children.
-- Uses 'wrapElement' and 'textElement'.
renderComplexBody :: XSD.Element -> [XSD.Element] -> Exp
renderComplexBody el children =
  let vName = mkName "v"

      mkChildExpr child =
        let fldName     = mkName $ toFieldName (XSD.elementName el) (XSD.elementName child)
            fieldVal    = AppE (VarE fldName) (VarE vName)
            rendered    = xsdTypeRenderer (XSD.elementType child) fieldVal
        in AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
                      (LitE (StringL (T.unpack (XSD.elementName child)))))
                rendered

      childExprs = ListE (map mkChildExpr children)

  in AppE (AppE (VarE (mkName "XSD.Helpers.wrapElement"))
                (LitE (StringL (T.unpack (XSD.elementName el)))))
          childExprs

-- | Convert a field value to text for rendering
xsdTypeRenderer :: Maybe TypeName -> Exp -> Exp
xsdTypeRenderer Nothing val = val
xsdTypeRenderer (Just (_, local)) val = case local of
  "string"  -> val
  "int"     -> AppE (VarE (mkName "XSD.Helpers.renderXsInt")) val
  "integer" -> AppE (VarE (mkName "XSD.Helpers.renderXsInt")) val
  "long"    -> AppE (VarE (mkName "XSD.Helpers.renderXsInt")) val
  "short"   -> AppE (VarE (mkName "XSD.Helpers.renderXsInt")) val
  "byte"    -> AppE (VarE (mkName "XSD.Helpers.renderXsInt")) val
  "boolean" -> AppE (VarE (mkName "XSD.Helpers.renderXsBool")) val
  "double"  -> AppE (VarE (mkName "XSD.Helpers.renderXsDouble")) val
  "float"   -> AppE (VarE (mkName "XSD.Helpers.renderXsDouble")) val
  "decimal" -> AppE (VarE (mkName "XSD.Helpers.renderXsDouble")) val
  _         -> val

-- =========================================================
--  Utilities
-- =========================================================

-- | Convert a local name into a valid Haskell type name (capitalize).
toHsName :: Text -> String
toHsName = T.unpack . capitalize . T.map (\b -> if b == '-' then '_' else b)

-- | Build a record field name like "personName", "personAge"
toFieldName :: Text -> Text -> String
toFieldName parent child =
  let p = T.map (\b -> if b == '-' then '_' else b) parent
      c = capitalize (T.map (\b -> if b == '-' then '_' else b) child)
  in T.unpack (T.append p c)

capitalize :: Text -> Text
capitalize txt = case T.uncons txt of
  Nothing -> ""
  Just (c, rest) -> T.cons (toUpper c) rest

generateHaskellCode :: String -> XSD.Schema -> Q Text
generateHaskellCode moduleName schema = do
  let header = unlines
        [ "{-# LANGUAGE OverloadedStrings #-}"
        , "{-# LANGUAGE DuplicateRecordFields #-}"
        , "{-# LANGUAGE MultiParamTypeClasses #-}"
        , ""
        , "module " ++ moduleName ++ " where"
        , ""
        , "import qualified Data.Text as T"
        , "import qualified Data.XML.Types"
        , "import XSD.Helpers"
        , ""
        ]
  decls <- genFromSchema schema
  let declsStr = pprint decls
  pure $ T.pack $ header ++ declsStr

