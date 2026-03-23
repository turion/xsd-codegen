{-# LANGUAGE OverloadedStrings #-}

-- | Template Haskell generator for creating Haskell types and
-- serialization/parsing functions from a simplified 'Schema'.
module XSD.Generate
  ( genFromSchema
  , generateHaskellCode
  ) where

import XSD.GeneratedXSDSchema as XSD

import Language.Haskell.TH
import Language.Haskell.TH.Syntax as TH

import Data.Text (Text)
import qualified Data.Text as T
import Data.Char (toUpper, toLower)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Text.Read (readMaybe)

-- =========================================================
--  Named type resolution
-- =========================================================

-- | Build a lookup map from local type name to named 'ComplexType'.
complexTypeMap :: Schema -> Map.Map Text ComplexType
complexTypeMap schema = Map.fromList
  [ (name, ct)
  | ct <- schemaComplexTypes schema
  , Just name <- [complexTypeName ct]
  ]

-- | Resolve named type references in a schema.
-- For every element whose 'elementType' refers to a named complex
-- type (and which has no inline complexType), the inline field is
-- filled in.  This process is applied recursively through sequences,
-- tracking visited type names to break cycles in recursive schemas.
resolveSchema :: Schema -> Schema
resolveSchema schema =
  let ctMap = complexTypeMap schema
  in schema { schemaElements = map (resolveElement Set.empty ctMap) (schemaElements schema) }

-- | Resolve a single element against the complex type map.
-- The @visited@ set tracks type names already being resolved to
-- prevent infinite recursion in recursive schemas.
resolveElement :: Set.Set Text -> Map.Map Text ComplexType -> Element -> Element
resolveElement visited ctMap el = case elementComplexType el of
  Just ct ->
    -- Already has an inline complexType — resolve its children recursively.
    el { elementComplexType = Just (resolveComplexType visited ctMap ct) }
  Nothing -> case elementType el >>= lookupCT ctMap of
    Just ct ->
      let typeName = maybe "" id (elementType el)
      in if Set.member typeName visited
         then el { elementComplexType = Just ct }  -- Break cycle: use unresolved
         else el { elementComplexType = Just (resolveComplexType (Set.insert typeName visited) ctMap ct) }
    Nothing -> el  -- Primitive / unknown type — leave as simple element.

-- | Resolve children inside a complex type.
resolveComplexType :: Set.Set Text -> Map.Map Text ComplexType -> ComplexType -> ComplexType
resolveComplexType visited ctMap ct = case complexTypeSequence ct of
  Just sq ->
    ct { complexTypeSequence = Just sq { sequenceElements = map (resolveElement visited ctMap) (sequenceElements sq) } }
  Nothing -> ct

-- | Look up a type name in the complex type map.
lookupCT :: Map.Map Text ComplexType -> Text -> Maybe ComplexType
lookupCT ctMap localName = Map.lookup localName ctMap

-- =========================================================
--  Code generation
-- =========================================================

-- | Generate declarations from a schema.
-- For every element, generates a data type, parser, renderer,
-- and an 'XSDParseable' instance.
-- When the schema has more than one root element, also generates
-- a sum type covering all roots with a monomorphic parser\/renderer.
--
-- Named type references are resolved before generation.
genFromSchema :: Schema -> Q [Dec]
genFromSchema schema0 = do
  let schema = resolveSchema schema0
      -- Collect all unique elements (by Haskell name) in dependency order
      allElements = collectAllElements (schemaElements schema)
  perElement <- concat <$> mapM genElementFlat allElements
  sumDecs <- if length (schemaElements schema) > 1
             then genSumType schema
             else pure []
  pure (perElement ++ sumDecs)

-- | Collect all unique elements from the schema in dependency order
-- (children before parents), deduplicating by Haskell type name.
collectAllElements :: [XSD.Element] -> [XSD.Element]
collectAllElements roots =
  let (_, result) = foldl go (Set.empty, []) roots
  in result
  where
    go (seen, acc) el =
      let hsName = toHsName (XSD.elementName el)
      in if Set.member hsName seen
         then (seen, acc)
         else case XSD.elementComplexType el of
           Just ct | Just sq <- XSD.complexTypeSequence ct ->
             let children = XSD.sequenceElements sq
                 complexChildren = filter isComplexChild children
                 -- Insert current element into seen BEFORE processing children
                 -- to break cycles in recursive schemas.
                 seen0 = Set.insert hsName seen
                 (seen', acc') = foldl go (seen0, acc) complexChildren
             in (seen', acc' ++ [el])
           _ -> (Set.insert hsName seen, acc ++ [el])

-- | Generate declarations for a single element (non-recursive).
-- If the element has an inline complexType with a sequence, generate a
-- record with one field per child element.  Otherwise fall back to a
-- simple newtype wrapper around T.Text.
genElementFlat :: XSD.Element -> Q [Dec]
genElementFlat el = case XSD.elementComplexType el of
  Just ct | Just sq <- XSD.complexTypeSequence ct ->
    genComplexElement el (XSD.complexTypeAttributes ct) (XSD.sequenceElements sq)
  Just ct ->
    -- ComplexType with no sequence — may have attributes only
    genComplexElement el (XSD.complexTypeAttributes ct) []
  _ -> genSimpleElement el

-- | Is this child element a complex element (has a resolved complexType
-- with a sequence or with attributes)?
isComplexChild :: XSD.Element -> Bool
isComplexChild child = case XSD.elementComplexType child of
  Just ct -> case XSD.complexTypeSequence ct of
    Just _ -> True
    Nothing -> not (null (XSD.complexTypeAttributes ct))
  _ -> False

-- | Is this child element optional (minOccurs == 0)?
isOptional :: XSD.Element -> Bool
isOptional child = XSD.elementMinOccurs child == Just 0

-- | Is this child element a list (maxOccurs > 1 or unbounded)?
isList :: XSD.Element -> Bool
isList child = case XSD.elementMaxOccurs child of
  Just "unbounded" -> True
  Just n -> case readMaybe (T.unpack n) :: Maybe Int of
    Just m | m > 1 -> True
    _ -> False
  Nothing -> False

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

-- | Is an attribute required?
isRequiredAttr :: XSD.Attribute -> Bool
isRequiredAttr attr = XSD.attributeUse attr == Just "required"

-- | Generate for an element whose inline complexType has a sequence of children.
--
-- Children that themselves have complex types are recursively generated
-- first, and referenced by their Haskell type name.  Primitive children
-- are handled as before (mapped to 'T.Text', 'Int', etc.).
--
-- Attributes are generated as record fields that are parsed from\/rendered to
-- XML attributes rather than child elements.
genComplexElement :: XSD.Element -> [XSD.Attribute] -> [XSD.Element] -> Q [Dec]
genComplexElement el attrs children = do
  let baseName     = mkName (toHsName (XSD.elementName el))
      typeName     = baseName
      parserName   = mkName $ "parse" ++ nameBase baseName
      rendererName = mkName $ "render" ++ nameBase baseName
      xmlElement   = ConT (mkName "Data.XML.Types.Element")
      validTy      = ConT (mkName "XSD.Helpers.Validation")

      -- Build record fields for attributes
      mkAttrField attr =
        let fldName = mkName $ toFieldName (XSD.elementName el) (XSD.attributeName attr)
            baseType = xsdTypeToHaskell (XSD.attributeType attr)
            fldType
              | isRequiredAttr attr = baseType
              | otherwise           = AppT (ConT (mkName "Maybe")) baseType
        in (fldName, Bang NoSourceUnpackedness NoSourceStrictness, fldType)

      -- Build record fields for child elements
      mkRecField child =
        let fldName = mkName $ toChildFieldName el child
            baseType
              | isComplexChild child = ConT (mkName (toHsName (XSD.elementName child)))
              | otherwise            = xsdTypeToHaskell (XSD.elementType child)
            fldType
              | isList child    = AppT ListT baseType  -- [Type], handles both required and optional lists
              | isOptional child = AppT (ConT (mkName "Maybe")) baseType
              | otherwise        = baseType
        in (fldName, Bang NoSourceUnpackedness NoSourceStrictness, fldType)

      attrFields = map mkAttrField attrs
      childFields = map mkRecField children
      recFields = attrFields ++ childFields

      dataDec = DataD [] typeName [] Nothing
                [RecC typeName recFields]
                [DerivClause Nothing [ConT (mkName "Show"), ConT (mkName "Eq")]]

      parseSig = SigD parserName (ArrowT `AppT` xmlElement `AppT` (validTy `AppT` ConT typeName))
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseComplexBody el attrs children typeName)) []]

      renderSig = SigD rendererName (ArrowT `AppT` ConT typeName `AppT` xmlElement)
      hasAnyField = not (null attrs) || not (null children)
      renderVarName = if hasAnyField then mkName "v" else mkName "_v"
      renderFun = FunD rendererName [Clause [VarP renderVarName] (NormalB (renderComplexBody el attrs children)) []]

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
xsdTypeToHaskell :: Maybe Text -> Type
xsdTypeToHaskell Nothing = ConT (mkName "T.Text")
xsdTypeToHaskell (Just local) = case local of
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
xsdTypeParserName :: Maybe Text -> String
xsdTypeParserName Nothing = "Just"
xsdTypeParserName (Just local) = case local of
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

-- | Build the SeqParser expression for a single child element.
mkSeqExpr :: XSD.Element -> Exp
mkSeqExpr child
  | isList child && isOptional child && isComplexChild child =
      -- seqOptionalListComplex "name" parseChild
      let childParserName = mkName $ "parse" ++ toHsName (XSD.elementName child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqOptionalListComplex"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE childParserName)
  | isList child && isOptional child =
      -- seqOptionalList "name" parser
      let parserFn = xsdTypeParserName (XSD.elementType child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqOptionalList"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE (mkName parserFn))
  | isList child && isComplexChild child =
      -- seqListComplex "name" parseChild
      let childParserName = mkName $ "parse" ++ toHsName (XSD.elementName child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqListComplex"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE childParserName)
  | isList child =
      -- seqList "name" parser
      let parserFn = xsdTypeParserName (XSD.elementType child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqList"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE (mkName parserFn))
  | isOptional child && isComplexChild child =
      -- seqOptionalComplex "name" parseChild
      let childParserName = mkName $ "parse" ++ toHsName (XSD.elementName child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqOptionalComplex"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE childParserName)
  | isOptional child =
      -- seqOptional "name" parser
      let parserFn = xsdTypeParserName (XSD.elementType child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqOptional"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE (mkName parserFn))
  | isComplexChild child =
      -- seqRequiredComplex "name" parseChild
      let childParserName = mkName $ "parse" ++ toHsName (XSD.elementName child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqRequiredComplex"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE childParserName)
  | otherwise =
      -- seqRequired "name" parser
      let parserFn = xsdTypeParserName (XSD.elementType child)
      in AppE (AppE (VarE (mkName "XSD.Helpers.seqRequired"))
                    (LitE (StringL (T.unpack (XSD.elementName child)))))
              (VarE (mkName parserFn))

-- | Build parse body for a complex element with attributes and children.
--
-- All fields (attributes and children) are parsed inside one
-- 'parseSequenceChildren' call.  Attributes are lifted into
-- the 'SeqParser' via 'seqLift':
--
-- @
-- parseSequenceChildren "foo" el $
--   Foo \<$\> seqLift (getAttr "a1" el)
--       \<*\> seqLift (getOptionalAttr "a2" el)
--       \<*\> seqRequired "c1" Just
--       \<*\> seqOptionalComplex "c2" parseC2
-- @
--
-- When there are no attributes:
--
-- @
-- parseSequenceChildren "foo" el $
--   Foo \<$\> seqRequired "a" Just \<*\> seqOptional "b" parseXsInt
-- @
parseComplexBody :: XSD.Element -> [XSD.Attribute] -> [XSD.Element] -> TH.Name -> Exp
parseComplexBody el attrs children typeName =
  let elVar = mkName "el"

      -- parseSequenceChildren "elName" el $ ...
      parseSeqChildren seqExpr =
        AppE (AppE (AppE (VarE (mkName "XSD.Helpers.parseSequenceChildren"))
                         (LitE (StringL (T.unpack (XSD.elementName el)))))
                   (VarE elVar))
             seqExpr

      -- Build seqLift (getAttr "name" el) or seqLift (getAttrAs "name" parser el) etc.
      mkAttrSeqExpr attr =
        let attrNameStr = LitE (StringL (T.unpack (XSD.attributeName attr)))
            isPlainText = xsdTypeParserName (XSD.attributeType attr) == "Just"
        in AppE (VarE (mkName "XSD.Helpers.seqLift")) $
           if isRequiredAttr attr
           then if isPlainText
                then -- getAttr "name" el
                  AppE (AppE (VarE (mkName "XSD.Helpers.getAttr")) attrNameStr) (VarE elVar)
                else -- getAttrAs "name" parser el
                  AppE (AppE (AppE (VarE (mkName "XSD.Helpers.getAttrAs")) attrNameStr)
                             (VarE (mkName (xsdTypeParserName (XSD.attributeType attr)))))
                       (VarE elVar)
           else if isPlainText
                then -- getOptionalAttr "name" el
                  AppE (AppE (VarE (mkName "XSD.Helpers.getOptionalAttr")) attrNameStr) (VarE elVar)
                else -- getOptionalAttrAs "name" parser el
                  AppE (AppE (AppE (VarE (mkName "XSD.Helpers.getOptionalAttrAs")) attrNameStr)
                             (VarE (mkName (xsdTypeParserName (XSD.attributeType attr)))))
                       (VarE elVar)

      -- All field expressions: attributes first (via seqLift), then children
      allExprs = map mkAttrSeqExpr attrs ++ map mkSeqExpr children

  in if null allExprs
     then -- No fields at all: pure Constructor
       parseSeqChildren (AppE (VarE (mkName "pure")) (ConE typeName))
     else
       let firstExpr = head allExprs
           restExprs = tail allExprs
           applicativeChain = foldl
             (\acc p -> InfixE (Just acc) (VarE (mkName "<*>")) (Just p))
             (InfixE (Just (ConE typeName)) (VarE (mkName "<$>")) (Just firstExpr))
             restExprs
       in parseSeqChildren applicativeChain

-- =========================================================
--  Render body generation
-- =========================================================

-- | Build render body for a simple (text-only) element.
renderSimpleBody :: XSD.Element -> Exp
renderSimpleBody el =
  AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
             (LitE (StringL (T.unpack (XSD.elementName el)))))
       (VarE (mkName "c"))

-- | Build render body for a complex element with attributes and children.
-- Uses 'wrapElement'/'wrapElementAttrs' and 'textElement'.
-- Complex children are rendered by calling their generated renderer.
-- Optional children are conditionally included.
-- Attributes are rendered using 'mkAttr'.
renderComplexBody :: XSD.Element -> [XSD.Attribute] -> [XSD.Element] -> Exp
renderComplexBody el attrs children =
  let vName = mkName "v"
      hasOptional = any isOptional children
      hasList    = any isList children
      needsConcat = hasOptional || hasList

      -- For a required child, produce the rendered element directly
      mkRequiredExpr child
        | isComplexChild child =
            let fldName      = mkName $ toChildFieldName el child
                fieldVal     = AppE (VarE fldName) (VarE vName)
                childRendName = mkName $ "render" ++ toHsName (XSD.elementName child)
            in AppE (VarE childRendName) fieldVal
        | otherwise =
            let fldName     = mkName $ toChildFieldName el child
                fieldVal    = AppE (VarE fldName) (VarE vName)
                rendered    = xsdTypeRenderer (XSD.elementType child) fieldVal
            in AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
                          (LitE (StringL (T.unpack (XSD.elementName child)))))
                    rendered

      -- Produce a [Element] expression for a child
      mkChildListExpr child
        | isList child =
            -- map renderChild (field v) or map (\x -> textElement "name" x) (field v)
            let fldName = mkName $ toChildFieldName el child
                fieldVal = AppE (VarE fldName) (VarE vName)
                mapFn
                  | isComplexChild child =
                      let childRendName = mkName $ "render" ++ toHsName (XSD.elementName child)
                      in VarE childRendName
                  | otherwise =
                      let xName = mkName "x"
                          rendered = xsdTypeRenderer (XSD.elementType child) (VarE xName)
                          body = AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
                                            (LitE (StringL (T.unpack (XSD.elementName child)))))
                                      rendered
                      in LamE [VarP xName] body
            in AppE (AppE (VarE (mkName "map")) mapFn) fieldVal
        | isOptional child =
            -- maybe [] (\x -> [render x]) (field v)
            let fldName = mkName $ toChildFieldName el child
                fieldVal = AppE (VarE fldName) (VarE vName)
                xName = mkName "x"
                renderX
                  | isComplexChild child =
                      let childRendName = mkName $ "render" ++ toHsName (XSD.elementName child)
                      in AppE (VarE childRendName) (VarE xName)
                  | otherwise =
                      let rendered = xsdTypeRenderer (XSD.elementType child) (VarE xName)
                      in AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
                                    (LitE (StringL (T.unpack (XSD.elementName child)))))
                              rendered
                singletonLam = LamE [VarP xName] (ListE [renderX])
            in AppE (AppE (AppE (VarE (mkName "maybe"))
                                (ListE []))
                          singletonLam)
                    fieldVal
        | otherwise =
            -- [render child]
            ListE [mkRequiredExpr child]

      childExprs
        | needsConcat =
            -- concat [maybe [] ..., [required], map renderChild (field v), ...]
            AppE (VarE (mkName "concat"))
                 (ListE (map mkChildListExpr children))
        | otherwise =
            -- Simple list when no optionals or lists
            ListE (map mkRequiredExpr children)

      -- Attribute rendering
      mkAttrRenderExpr attr =
        let fldName = mkName $ toFieldName (XSD.elementName el) (XSD.attributeName attr)
            fieldVal = AppE (VarE fldName) (VarE vName)
            attrNameStr = LitE (StringL (T.unpack (XSD.attributeName attr)))
            -- Apply type renderer if needed (e.g., renderXsInt for xs:int)
            renderVal val = xsdTypeRenderer (XSD.attributeType attr) val
        in if isRequiredAttr attr
           then -- [mkAttr "name" (renderXsInt (fieldVal v))]
             ListE [AppE (AppE (VarE (mkName "XSD.Helpers.mkAttr")) attrNameStr) (renderVal fieldVal)]
           else -- maybe [] (\x -> [mkAttr "name" (renderXsInt x)]) (fieldVal v)
             let xName = mkName "x"
                 singletonLam = LamE [VarP xName] (ListE [AppE (AppE (VarE (mkName "XSD.Helpers.mkAttr")) attrNameStr) (renderVal (VarE xName))])
             in AppE (AppE (AppE (VarE (mkName "maybe")) (ListE [])) singletonLam) fieldVal

      hasOptionalAttrs = any (not . isRequiredAttr) attrs

      attrListExpr
        | hasOptionalAttrs =
            -- concat [[mkAttr "a1" (f1 v)], maybe [] (\x -> [mkAttr "a2" x]) (f2 v), ...]
            AppE (VarE (mkName "concat"))
                 (ListE (map mkAttrRenderExpr attrs))
        | otherwise =
            -- [mkAttr "a1" (render (f1 v)), mkAttr "a2" (render (f2 v)), ...]
            ListE (map (\attr ->
              let fldName = mkName $ toFieldName (XSD.elementName el) (XSD.attributeName attr)
                  fieldVal = AppE (VarE fldName) (VarE vName)
                  attrNameStr = LitE (StringL (T.unpack (XSD.attributeName attr)))
                  rendered = xsdTypeRenderer (XSD.attributeType attr) fieldVal
              in AppE (AppE (VarE (mkName "XSD.Helpers.mkAttr")) attrNameStr) rendered
            ) attrs)

  in if null attrs
     then AppE (AppE (VarE (mkName "XSD.Helpers.wrapElement"))
                     (LitE (StringL (T.unpack (XSD.elementName el)))))
               childExprs
     else AppE (AppE (AppE (VarE (mkName "XSD.Helpers.wrapElementAttrs"))
                           (LitE (StringL (T.unpack (XSD.elementName el)))))
                     attrListExpr)
               childExprs

-- | Convert a field value to text for rendering
xsdTypeRenderer :: Maybe Text -> Exp -> Exp
xsdTypeRenderer Nothing val = val
xsdTypeRenderer (Just local) val = case local of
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
-- Always starts with a lowercase letter (Haskell record field requirement).
toFieldName :: Text -> Text -> String
toFieldName parent child =
  let p = T.map (\b -> if b == '-' then '_' else b) parent
      c = capitalize (T.map (\b -> if b == '-' then '_' else b) child)
      raw = T.append p c
  in T.unpack (lowercaseFirst raw)

-- | Build a record field name for a child element, pluralizing for list fields.
-- e.g. @toChildFieldName schema element@ gives @"schemaElements"@ for a list.
toChildFieldName :: XSD.Element -> XSD.Element -> String
toChildFieldName parent child =
  let base = toFieldName (XSD.elementName parent) (XSD.elementName child)
  in if isList child then base ++ "s" else base

lowercaseFirst :: Text -> Text
lowercaseFirst txt = case T.uncons txt of
  Nothing -> ""
  Just (c, rest) -> T.cons (toLower c) rest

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

