{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DisambiguateRecordFields #-}

-- | Code generator that takes 'GeneratedXSDSchema2.Schema' and produces
-- Haskell source code.  Directly flattens G2 types to the flat IR and
-- emits Template Haskell.  Does NOT depend on BootstrapSchema or GenerateBootstrap.
module XSD.Generate2
  ( genFromSchema
  , generateHaskellCode
  , flattenSchema
  , FlatElement (..)
  , FlatChild (..)
  , FlatAttr (..)
  ) where

import qualified XSD.GeneratedXSDSchema2 as G
import XSD.Generate.Helpers

import Data.Text (Text)
import qualified Data.Text as T
import Data.Char (toUpper, toLower)
import Data.Maybe (fromMaybe)

import Language.Haskell.TH (Q, Dec)
import qualified Language.Haskell.TH as TH

-- =========================================================
--  Public API (mirrors XSD.Generate but takes G.Schema)
-- =========================================================

genFromSchema :: G.Schema -> Q [Dec]
genFromSchema s =
  let (flat, roots) = flattenSchemaWithRoots s
  in genFromFlat flat roots

generateHaskellCode :: String -> G.Schema -> Q Text
generateHaskellCode modName s =
  let (flat, roots) = flattenSchemaWithRoots s
  in generateHaskellCodeFromFlat modName flat roots

flattenSchema :: G.Schema -> [FlatElement]
flattenSchema = fst . flattenSchemaWithRoots

-- =========================================================
--  TH codegen entry points
-- =========================================================

genFromFlat :: [FlatElement] -> [Text] -> Q [Dec]
genFromFlat allFlat rootNames = do
  perElement <- concat <$> mapM genFlatElement allFlat
  sumDecs <- if length rootNames > 1
             then genSumTypeFromNames rootNames
             else pure []
  pure (perElement ++ sumDecs)

generateHaskellCodeFromFlat :: String -> [FlatElement] -> [Text] -> Q Text
generateHaskellCodeFromFlat moduleName allFlat rootNames = do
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
  decls <- genFromFlat allFlat rootNames
  pure $ T.pack $ header ++ TH.pprint decls ++ "\n"

-- =========================================================
--  Schema-level flattening
-- =========================================================

-- | G2 Schema has no list-children fields (all top-level xs:schema children
-- use ref attributes and were skipped during generation), so this always
-- returns empty results.
flattenSchemaWithRoots :: G.Schema -> ([FlatElement], [Text])
flattenSchemaWithRoots _s = ([], [])

-- =========================================================
--  TH codegen helpers (inlined from GenerateBootstrap)
-- =========================================================

genFlatElement :: FlatElement -> Q [Dec]
genFlatElement fe
  | flatElemIsSimple fe && null (flatElemAttrs fe) = genSimpleElement fe
  | otherwise = genComplexFlatElement fe

genSimpleElement :: FlatElement -> Q [Dec]
genSimpleElement fe = do
  let baseName     = TH.mkName (toHsName' (flatElemName fe))
      typeName     = baseName
      parserName   = TH.mkName $ "parse"  ++ TH.nameBase baseName
      rendererName = TH.mkName $ "render" ++ TH.nameBase baseName
      fieldName    = TH.mkName "_content"
      fieldType    = TH.ConT (TH.mkName "T.Text")
      xmlElement   = TH.ConT (TH.mkName "Data.XML.Types.Element")
      validTy      = TH.ConT (TH.mkName "XSD.Helpers.Validation")
      dataDec = TH.NewtypeD [] typeName [] Nothing
                  (TH.RecC typeName [(fieldName, TH.Bang TH.NoSourceUnpackedness TH.NoSourceStrictness, fieldType)])
                  [TH.DerivClause Nothing [TH.ConT (TH.mkName "Show"), TH.ConT (TH.mkName "Eq")]]
      parseSig = TH.SigD parserName (TH.ArrowT `TH.AppT` xmlElement `TH.AppT` (validTy `TH.AppT` TH.ConT typeName))
      parseFun = TH.FunD parserName [TH.Clause [TH.VarP (TH.mkName "el")] (TH.NormalB (parseSimpleBody fe typeName)) []]
      renderSig = TH.SigD rendererName (TH.ArrowT `TH.AppT` TH.ConT typeName `TH.AppT` xmlElement)
      renderFun = TH.FunD rendererName [TH.Clause [TH.ConP typeName [] [TH.VarP (TH.mkName "c")]] (TH.NormalB (renderSimpleBody fe)) []]
      inst = mkXsdParseableInstance typeName parserName rendererName
  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

genComplexFlatElement :: FlatElement -> Q [Dec]
genComplexFlatElement fe = do
  let baseName     = TH.mkName (toHsName' (flatElemName fe))
      typeName     = baseName
      parserName   = TH.mkName $ "parse"  ++ TH.nameBase baseName
      rendererName = TH.mkName $ "render" ++ TH.nameBase baseName
      xmlElement   = TH.ConT (TH.mkName "Data.XML.Types.Element")
      validTy      = TH.ConT (TH.mkName "XSD.Helpers.Validation")

      mkAttrField attr =
        let fldName  = TH.mkName $ toFieldName (flatElemName fe) (flatAttrName attr)
            baseType = xsdTypeToHaskell (flatAttrType attr)
            fldType
              | flatAttrRequired attr = baseType
              | otherwise             = TH.AppT (TH.ConT (TH.mkName "Maybe")) baseType
        in (fldName, TH.Bang TH.NoSourceUnpackedness TH.NoSourceStrictness, fldType)

      mkRecField child =
        let fldName  = TH.mkName $ toChildFieldName fe child
            baseType
              | isComplexFlatChild child = TH.ConT (TH.mkName (toHsName' (flatChildName child)))
              | otherwise                = xsdTypeToHaskell (flatChildType child)
            fldType
              | flatChildIsList child   = TH.AppT TH.ListT baseType
              | flatChildOptional child = TH.AppT (TH.ConT (TH.mkName "Maybe")) baseType
              | otherwise               = baseType
        in (fldName, TH.Bang TH.NoSourceUnpackedness TH.NoSourceStrictness, fldType)

      recFields = map mkAttrField (flatElemAttrs fe) ++ map mkRecField (flatElemChildren fe)
      dataDec = TH.DataD [] typeName [] Nothing
                  [TH.RecC typeName recFields]
                  [TH.DerivClause Nothing [TH.ConT (TH.mkName "Show"), TH.ConT (TH.mkName "Eq")]]

      parseSig = TH.SigD parserName (TH.ArrowT `TH.AppT` xmlElement `TH.AppT` (validTy `TH.AppT` TH.ConT typeName))
      parseFun = TH.FunD parserName [TH.Clause [TH.VarP (TH.mkName "el")] (TH.NormalB (parseComplexBody fe typeName)) []]

      renderSig = TH.SigD rendererName (TH.ArrowT `TH.AppT` TH.ConT typeName `TH.AppT` xmlElement)
      hasAnyField = not (null (flatElemAttrs fe)) || not (null (flatElemChildren fe))
      renderVarName = if hasAnyField then TH.mkName "v" else TH.mkName "_v"
      renderFun = TH.FunD rendererName [TH.Clause [TH.VarP renderVarName] (TH.NormalB (renderComplexBody fe)) []]

      inst = mkXsdParseableInstance typeName parserName rendererName
  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

mkXsdParseableInstance :: TH.Name -> TH.Name -> TH.Name -> TH.Dec
mkXsdParseableInstance typeName parserName rendererName =
  TH.InstanceD Nothing []
    (TH.AppT (TH.ConT (TH.mkName "XSD.Helpers.XSDParseable")) (TH.ConT typeName))
    [ TH.FunD (TH.mkName "parseXML")  [TH.Clause [] (TH.NormalB (TH.VarE parserName)) []]
    , TH.FunD (TH.mkName "renderXML") [TH.Clause [] (TH.NormalB (TH.VarE rendererName)) []]
    ]

genSumTypeFromNames :: [Text] -> Q [Dec]
genSumTypeFromNames names = do
  let sumTyName    = TH.mkName "Root"
      xmlElement   = TH.ConT (TH.mkName "Data.XML.Types.Element")
      validTy      = TH.ConT (TH.mkName "XSD.Helpers.Validation")
      parserName   = TH.mkName "parseRoot"
      rendererName = TH.mkName "renderRoot"

      mkCon n =
        let hsName  = toHsName' n
            conName = TH.mkName $ "Root" ++ hsName
        in TH.NormalC conName [(TH.Bang TH.NoSourceUnpackedness TH.NoSourceStrictness, TH.ConT (TH.mkName hsName))]

      dataDec = TH.DataD [] sumTyName [] Nothing
                  (map mkCon names)
                  [TH.DerivClause Nothing [TH.ConT (TH.mkName "Show"), TH.ConT (TH.mkName "Eq")]]

      mkMatchN n =
        let xmlName  = T.unpack n
            hsName   = toHsName' n
            conName  = TH.mkName $ "Root" ++ hsName
            parserN  = TH.mkName $ "parse" ++ hsName
            matchElVar = TH.mkName "el"
            body = TH.InfixE
              (Just (TH.ConE conName))
              (TH.VarE (TH.mkName "fmap"))
              (Just (TH.AppE (TH.VarE parserN) (TH.VarE matchElVar)))
        in TH.Match (TH.LitP (TH.StringL xmlName)) (TH.NormalB body) []

      elVar       = TH.mkName "el"
      allNamesStr = map T.unpack names
      fallback    =
        let errExpr = TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.vError"))
              (TH.InfixE
                (Just (TH.LitE (TH.StringL ("Expected one of " ++ show allNamesStr ++ " but got <"))))
                (TH.VarE (TH.mkName "++"))
                (Just (TH.InfixE
                  (Just (TH.AppE (TH.VarE (TH.mkName "T.unpack"))
                                 (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.localName")) (TH.VarE elVar))))
                  (TH.VarE (TH.mkName "++"))
                  (Just (TH.LitE (TH.StringL ">"))))))
        in TH.Match TH.WildP (TH.NormalB errExpr) []

      parseSig = TH.SigD parserName (TH.ArrowT `TH.AppT` xmlElement `TH.AppT` (validTy `TH.AppT` TH.ConT sumTyName))
      parseFun = TH.FunD parserName
        [ TH.Clause [TH.VarP elVar]
            (TH.NormalB (TH.CaseE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.localName")) (TH.VarE elVar))
                                  (map mkMatchN names ++ [fallback])))
            []
        ]

      mkRenderClauseN n =
        let hsName   = toHsName' n
            conName  = TH.mkName $ "Root" ++ hsName
            rendName = TH.mkName $ "render" ++ hsName
            xName    = TH.mkName "x"
        in TH.Clause [TH.ConP conName [] [TH.VarP xName]] (TH.NormalB (TH.AppE (TH.VarE rendName) (TH.VarE xName))) []

      renderSig = TH.SigD rendererName (TH.ArrowT `TH.AppT` TH.ConT sumTyName `TH.AppT` xmlElement)
      renderFun = TH.FunD rendererName (map mkRenderClauseN names)

      inst = mkXsdParseableInstance sumTyName parserName rendererName

  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

-- =========================================================
--  Parse body generation
-- =========================================================

parseSimpleBody :: FlatElement -> TH.Name -> TH.Exp
parseSimpleBody fe typeName =
  let elVar  = TH.mkName "el"
      checkE = TH.AppE (TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.checkElement"))
                                          (TH.LitE (TH.StringL (T.unpack (flatElemXmlName fe)))))
                                 (TH.LitE (TH.IntegerL 0)))
                        (TH.VarE elVar)
      body   = TH.AppE (TH.ConE (TH.mkName "XSD.Helpers.Success"))
                        (TH.AppE (TH.ConE typeName) (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.nodeContentToText")) (TH.VarE elVar)))
  in TH.InfixE (Just checkE) (TH.VarE (TH.mkName "*>")) (Just body)

parseComplexBody :: FlatElement -> TH.Name -> TH.Exp
parseComplexBody fe typeName =
  let elVar = TH.mkName "el"
      parseSeqChildren seqExpr =
        TH.AppE (TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.parseSequenceChildren"))
                                   (TH.LitE (TH.StringL (T.unpack (flatElemXmlName fe)))))
                          (TH.VarE elVar))
                 seqExpr

      mkAttrSeqExpr attr =
        let attrNameStr  = TH.LitE (TH.StringL (T.unpack (flatAttrName attr)))
            isPlainText  = xsdTypeParserName (flatAttrType attr) == "Just"
        in TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.seqLift")) $
           if flatAttrRequired attr
           then if isPlainText
                then TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.getAttr")) attrNameStr) (TH.VarE elVar)
                else TH.AppE (TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.getAttrAs")) attrNameStr)
                                       (TH.VarE (TH.mkName (xsdTypeParserName (flatAttrType attr)))))
                              (TH.VarE elVar)
           else if isPlainText
                then TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.getOptionalAttr")) attrNameStr) (TH.VarE elVar)
                else TH.AppE (TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.getOptionalAttrAs")) attrNameStr)
                                       (TH.VarE (TH.mkName (xsdTypeParserName (flatAttrType attr)))))
                              (TH.VarE elVar)

      allExprs = map mkAttrSeqExpr (flatElemAttrs fe) ++ map mkSeqExpr (flatElemChildren fe)

  in case allExprs of
       [] -> parseSeqChildren (TH.AppE (TH.VarE (TH.mkName "pure")) (TH.ConE typeName))
       (firstExpr : restExprs) ->
         let applicativeChain = foldl
               (\acc p -> TH.InfixE (Just acc) (TH.VarE (TH.mkName "<*>")) (Just p))
               (TH.InfixE (Just (TH.ConE typeName)) (TH.VarE (TH.mkName "<$>")) (Just firstExpr))
               restExprs
         in parseSeqChildren applicativeChain

mkSeqExpr :: FlatChild -> TH.Exp
mkSeqExpr child
  | flatChildIsList child && flatChildOptional child && isComplexFlatChild child =
      mk "XSD.Helpers.seqOptionalListComplex" (Just ("parse" ++ toHsName' (flatChildName child)))
  | flatChildIsList child && flatChildOptional child =
      mk "XSD.Helpers.seqOptionalList" (Just (xsdTypeParserName (flatChildType child)))
  | flatChildIsList child && isComplexFlatChild child =
      mk "XSD.Helpers.seqListComplex" (Just ("parse" ++ toHsName' (flatChildName child)))
  | flatChildIsList child =
      mk "XSD.Helpers.seqList" (Just (xsdTypeParserName (flatChildType child)))
  | flatChildOptional child && isComplexFlatChild child =
      mk "XSD.Helpers.seqOptionalComplex" (Just ("parse" ++ toHsName' (flatChildName child)))
  | flatChildOptional child =
      mk "XSD.Helpers.seqOptional" (Just (xsdTypeParserName (flatChildType child)))
  | isComplexFlatChild child =
      mk "XSD.Helpers.seqRequiredComplex" (Just ("parse" ++ toHsName' (flatChildName child)))
  | otherwise =
      mk "XSD.Helpers.seqRequired" (Just (xsdTypeParserName (flatChildType child)))
  where
    xmlNameLit = TH.LitE (TH.StringL (T.unpack (flatChildXmlName child)))
    mk fn mParser =
      TH.AppE (TH.AppE (TH.VarE (TH.mkName fn)) xmlNameLit)
              (TH.VarE (TH.mkName (fromMaybe "Just" mParser)))

isComplexFlatChild :: FlatChild -> Bool
isComplexFlatChild child = flatChildComplex child /= Nothing

-- =========================================================
--  Render body generation
-- =========================================================

renderSimpleBody :: FlatElement -> TH.Exp
renderSimpleBody fe =
  TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.textElement"))
                    (TH.LitE (TH.StringL (T.unpack (flatElemXmlName fe)))))
           (TH.VarE (TH.mkName "c"))

renderComplexBody :: FlatElement -> TH.Exp
renderComplexBody fe =
  let vName    = TH.mkName "v"
      attrs    = flatElemAttrs fe
      children = flatElemChildren fe
      hasList      = any flatChildIsList children
      hasOptional  = any flatChildOptional children
      needsConcat  = hasList || hasOptional

      mkRequiredExpr child
        | isComplexFlatChild child =
            let fldName       = TH.mkName $ toChildFieldName fe child
                fieldVal      = TH.AppE (TH.VarE fldName) (TH.VarE vName)
                childRendName = TH.mkName $ "render" ++ toHsName' (flatChildName child)
            in TH.AppE (TH.VarE childRendName) fieldVal
        | otherwise =
            let fldName  = TH.mkName $ toChildFieldName fe child
                fieldVal = TH.AppE (TH.VarE fldName) (TH.VarE vName)
                rendered = xsdTypeRenderer (flatChildType child) fieldVal
            in TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.textElement"))
                                 (TH.LitE (TH.StringL (T.unpack (flatChildXmlName child)))))
                        rendered

      mkChildListExpr child
        | flatChildIsList child =
            let fldName  = TH.mkName $ toChildFieldName fe child
                fieldVal = TH.AppE (TH.VarE fldName) (TH.VarE vName)
                mapFn
                  | isComplexFlatChild child =
                      TH.VarE (TH.mkName $ "render" ++ toHsName' (flatChildName child))
                  | otherwise =
                      let xName    = TH.mkName "x"
                          rendered = xsdTypeRenderer (flatChildType child) (TH.VarE xName)
                          body     = TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.textElement"))
                                                       (TH.LitE (TH.StringL (T.unpack (flatChildXmlName child)))))
                                              rendered
                      in TH.LamE [TH.VarP xName] body
            in TH.AppE (TH.AppE (TH.VarE (TH.mkName "map")) mapFn) fieldVal
        | flatChildOptional child =
            let fldName  = TH.mkName $ toChildFieldName fe child
                fieldVal = TH.AppE (TH.VarE fldName) (TH.VarE vName)
                xName    = TH.mkName "x"
                renderX
                  | isComplexFlatChild child =
                      TH.AppE (TH.VarE (TH.mkName $ "render" ++ toHsName' (flatChildName child))) (TH.VarE xName)
                  | otherwise =
                      let rendered = xsdTypeRenderer (flatChildType child) (TH.VarE xName)
                      in TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.textElement"))
                                           (TH.LitE (TH.StringL (T.unpack (flatChildXmlName child)))))
                                  rendered
                singletonLam = TH.LamE [TH.VarP xName] (TH.ListE [renderX])
            in TH.AppE (TH.AppE (TH.AppE (TH.VarE (TH.mkName "maybe"))
                                          (TH.ListE []))
                                  singletonLam)
                        fieldVal
        | otherwise = TH.ListE [mkRequiredExpr child]

      childExprs
        | needsConcat =
            TH.AppE (TH.VarE (TH.mkName "concat"))
                     (TH.ListE (map mkChildListExpr children))
        | otherwise =
            TH.ListE (map mkRequiredExpr children)

      mkAttrRenderExpr attr =
        let fldName   = TH.mkName $ toFieldName (flatElemName fe) (flatAttrName attr)
            fieldVal  = TH.AppE (TH.VarE fldName) (TH.VarE vName)
            attrNmStr = TH.LitE (TH.StringL (T.unpack (flatAttrName attr)))
            renderVal v = xsdTypeRenderer (flatAttrType attr) v
        in if flatAttrRequired attr
           then TH.ListE [TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.mkAttr")) attrNmStr) (renderVal fieldVal)]
           else let xName = TH.mkName "x"
                    lam   = TH.LamE [TH.VarP xName] (TH.ListE [TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.mkAttr")) attrNmStr) (renderVal (TH.VarE xName))])
                in TH.AppE (TH.AppE (TH.AppE (TH.VarE (TH.mkName "maybe")) (TH.ListE [])) lam) fieldVal

      hasOptionalAttrs = any (not . flatAttrRequired) attrs
      attrListExpr
        | hasOptionalAttrs =
            TH.AppE (TH.VarE (TH.mkName "concat")) (TH.ListE (map mkAttrRenderExpr attrs))
        | otherwise =
            TH.ListE (map (\attr ->
              let fldName   = TH.mkName $ toFieldName (flatElemName fe) (flatAttrName attr)
                  fieldVal  = TH.AppE (TH.VarE fldName) (TH.VarE vName)
                  attrNmStr = TH.LitE (TH.StringL (T.unpack (flatAttrName attr)))
                  rendered  = xsdTypeRenderer (flatAttrType attr) fieldVal
              in TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.mkAttr")) attrNmStr) rendered
            ) attrs)

  in if null attrs
     then TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.wrapElement"))
                             (TH.LitE (TH.StringL (T.unpack (flatElemXmlName fe)))))
                   childExprs
     else TH.AppE (TH.AppE (TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.wrapElementAttrs"))
                                      (TH.LitE (TH.StringL (T.unpack (flatElemXmlName fe)))))
                             attrListExpr)
                   childExprs

-- =========================================================
--  XSD type mapping
-- =========================================================

xsdTypeToHaskell :: Maybe Text -> TH.Type
xsdTypeToHaskell Nothing      = TH.ConT (TH.mkName "T.Text")
xsdTypeToHaskell (Just local) = case local of
  "string"  -> TH.ConT (TH.mkName "T.Text")
  "int"     -> TH.ConT (TH.mkName "Int")
  "integer" -> TH.ConT (TH.mkName "Int")
  "long"    -> TH.ConT (TH.mkName "Int")
  "short"   -> TH.ConT (TH.mkName "Int")
  "byte"    -> TH.ConT (TH.mkName "Int")
  "boolean" -> TH.ConT (TH.mkName "Bool")
  "double"  -> TH.ConT (TH.mkName "Double")
  "float"   -> TH.ConT (TH.mkName "Double")
  "decimal" -> TH.ConT (TH.mkName "Double")
  _         -> TH.ConT (TH.mkName "T.Text")

xsdTypeParserName :: Maybe Text -> String
xsdTypeParserName Nothing      = "Just"
xsdTypeParserName (Just local) = case local of
  "string"  -> "Just"
  "int"     -> "XSD.Helpers.parseXsInt"
  "integer" -> "XSD.Helpers.parseXsInt"
  "long"    -> "XSD.Helpers.parseXsInt"
  "short"   -> "XSD.Helpers.parseXsInt"
  "byte"    -> "XSD.Helpers.parseXsInt"
  "boolean" -> "XSD.Helpers.parseXsBool"
  "double"  -> "XSD.Helpers.parseXsDouble"
  "float"   -> "XSD.Helpers.parseXsDouble"
  "decimal" -> "XSD.Helpers.parseXsDouble"
  _         -> "Just"

xsdTypeRenderer :: Maybe Text -> TH.Exp -> TH.Exp
xsdTypeRenderer Nothing    val = val
xsdTypeRenderer (Just loc) val = case loc of
  "string"  -> val
  "int"     -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsInt"))    val
  "integer" -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsInt"))    val
  "long"    -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsInt"))    val
  "short"   -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsInt"))    val
  "byte"    -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsInt"))    val
  "boolean" -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsBool"))   val
  "double"  -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsDouble")) val
  "float"   -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsDouble")) val
  "decimal" -> TH.AppE (TH.VarE (TH.mkName "XSD.Helpers.renderXsDouble")) val
  _         -> val

-- =========================================================
--  Name helpers
-- =========================================================

-- | Convert XSD element name (Text) to Haskell type name (String).
toHsName' :: Text -> String
toHsName' = T.unpack . capitalizeT . T.map (\b -> if b == '-' then '_' else b)

toFieldName :: Text -> Text -> String
toFieldName parent child =
  let p   = T.map (\b -> if b == '-' then '_' else b) parent
      c   = capitalizeT (T.map (\b -> if b == '-' then '_' else b) child)
      raw = T.append p c
  in T.unpack (lowercaseFirstT raw)

toChildFieldName :: FlatElement -> FlatChild -> String
toChildFieldName parent child =
  let base = toFieldName (flatElemName parent) (flatChildName child)
  in if flatChildIsList child then base ++ "s" else base

capitalizeT :: Text -> Text
capitalizeT txt = case T.uncons txt of
  Nothing        -> ""
  Just (c, rest) -> T.cons (toUpper c) rest

lowercaseFirstT :: Text -> Text
lowercaseFirstT txt = case T.uncons txt of
  Nothing        -> ""
  Just (c, rest) -> T.cons (toLower c) rest
