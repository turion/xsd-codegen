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
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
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
  pure $ T.pack $ header ++ TH.pprint decls

-- =========================================================
--  Resolve context
-- =========================================================

data ResolveCtx = ResolveCtx
  { ctxComplexTypes    :: Map.Map Text G.ComplexType
  , ctxAttributeGroups :: Map.Map Text G.AttributeGroup  -- keyed by name (not ref)
  }

mkResolveCtx :: G.Schema -> ResolveCtx
mkResolveCtx s = ResolveCtx
  { ctxComplexTypes    = Map.fromList [ (G.complexTypeName ct, ct)
                                      | ct <- schemaComplexTypes s ]
  , ctxAttributeGroups = Map.fromList [ (n, ag)
                                      | ag <- schemaAttributeGroups s
                                      , Just n <- [G.attributeGroupName ag] ]
  }

-- =========================================================
--  Schema field accessors (G2 uses singular Maybe fields)
-- =========================================================

schemaComplexTypes :: G.Schema -> [G.ComplexType]
schemaComplexTypes s = [ ct | Just ct <- [G.schemaComplexType s] ]

schemaAttributeGroups :: G.Schema -> [G.AttributeGroup]
schemaAttributeGroups s = [ ag | Just ag <- [G.schemaAttributeGroup s] ]

schemaElements :: G.Schema -> [G.Element]
schemaElements s = [ e | Just e <- [G.schemaElement s] ]

-- =========================================================
--  Schema-level flattening
-- =========================================================

flattenSchemaWithRoots :: G.Schema -> ([FlatElement], [Text])
flattenSchemaWithRoots s =
  let ctx    = mkResolveCtx s
      roots  = schemaElements s
      -- G2 elements have no name field; use elementComplexType as name
      namedElems = [ (t, e)
                   | e <- roots
                   , Just t <- [G.elementComplexType (e :: G.Element)]
                   ]
      topHsNames = Set.fromList (map (T.pack . toHsName . T.unpack . fst) namedElems)
      (_, result) = foldl (flattenNamedElemDep ctx topHsNames) (Set.empty, []) namedElems
      rootNames   = map fst namedElems
  in (result, rootNames)

flattenNamedElemDep
  :: ResolveCtx
  -> Set.Set Text
  -> (Set.Set Text, [FlatElement])
  -> (Text, G.Element)
  -> (Set.Set Text, [FlatElement])
flattenNamedElemDep ctx topHs (seen, acc) (typeName, el) =
  let hsName = T.pack (toHsName (T.unpack typeName))
  in if Set.member hsName seen || T.null typeName
     then (seen, acc)
     else
       let flat   = flattenNamedElement ctx Set.empty typeName el
           seen0  = Set.insert hsName seen
           cplxCh = [ cf
                    | child <- flatElemChildren flat
                    , Just cf <- [flatChildComplex child] ]
           (seen', acc') = foldl
             (\(s, a) cf ->
               let cfNm = T.pack (toHsName (T.unpack (flatElemName cf)))
               in if Set.member cfNm s || Set.member cfNm topHs then (s, a)
                  else
                    let allSub = collectAllFlat cf
                        (s', a') = foldl
                          (\(ss, aa) sub ->
                            let subNm = T.pack (toHsName (T.unpack (flatElemName sub)))
                            in if Set.member subNm ss || Set.member subNm topHs
                               then (ss, aa)
                               else (Set.insert subNm ss, aa ++ [sub]))
                          (s, a) allSub
                    in (s', a'))
             (seen0, acc) cplxCh
       in (seen', acc' ++ [flat])

-- =========================================================
--  Element flattening
-- =========================================================

flattenNamedElement :: ResolveCtx -> Set.Set Text -> Text -> G.Element -> FlatElement
flattenNamedElement ctx visited typeName el =
  case Map.lookup typeName (ctxComplexTypes ctx) of
    Just ct -> flattenComplexElement ctx visited typeName ct
    Nothing ->
      FlatElement
        { flatElemName      = typeName
        , flatElemXmlName   = typeName
        , flatElemAttrs     = []
        , flatElemChildren  = maybeToSimpleChild el
        , flatElemIsSimple  = True
        , flatElemMinOccurs = Nothing
        , flatElemMaxOccurs = Nothing
        }

maybeToSimpleChild :: G.Element -> [FlatChild]
maybeToSimpleChild _el = []

flattenComplexElement :: ResolveCtx -> Set.Set Text -> Text -> G.ComplexType -> FlatElement
flattenComplexElement ctx visited name ct =
  let (attrs, mCM) = resolveComplexTypeContent ctx visited ct
      children     = maybe [] (flattenContentModel ctx visited) mCM
      deduped      = deduplicateChildren children
  in FlatElement
    { flatElemName      = name
    , flatElemXmlName   = name
    , flatElemAttrs     = attrs
    , flatElemChildren  = deduped
    , flatElemIsSimple  = False
    , flatElemMinOccurs = Nothing
    , flatElemMaxOccurs = Nothing
    }

deduplicateChildren :: [FlatChild] -> [FlatChild]
deduplicateChildren = go Set.empty
  where
    go _ [] = []
    go seen (c : cs)
      | Set.member (flatChildName c) seen = go seen cs
      | otherwise =
          let n     = flatChildName c
              isDup = any (\x -> flatChildName x == n) cs
              c'    = if isDup then c { flatChildOptional = True } else c
          in c' : go (Set.insert n seen) cs

-- =========================================================
--  ComplexType content resolution
-- =========================================================

data ContentModel
  = CMSequence G.Sequence
  | CMChoice   G.Choice
  | CMAll      G.All
  | CMGroupRef Text

resolveComplexTypeContent
  :: ResolveCtx -> Set.Set Text -> G.ComplexType
  -> ([FlatAttr], Maybe ContentModel)
resolveComplexTypeContent ctx visited ct =
  let topAttrs = resolveAttrDecls ctx (G.complexTypeAttribute ct) (G.complexTypeAttributeGroup ct)
      (contentAttrs, mCM) =
        case (G.complexTypeSimpleContent ct, G.complexTypeComplexContent ct) of
          (Just sc, _) -> resolveSimpleContent ctx sc
          (_, Just cc) -> resolveComplexContent ctx visited cc
          _            -> ([], directContent ct)
  in (topAttrs ++ contentAttrs, mCM)

directContent :: G.ComplexType -> Maybe ContentModel
directContent ct =
  case (G.complexTypeSequence ct, G.complexTypeChoice ct, G.complexTypeAll ct, G.complexTypeGroup ct) of
    (Just sq, _, _, _) -> Just (CMSequence sq)
    (_, Just ch, _, _) -> Just (CMChoice ch)
    (_, _, Just al, _) -> Just (CMAll al)
    (_, _, _, Just g)  -> Just (CMGroupRef (G.groupRef g))
    _                  -> Nothing

resolveSimpleContent :: ResolveCtx -> G.SimpleContent -> ([FlatAttr], Maybe ContentModel)
resolveSimpleContent ctx sc =
  case G.simpleContentExtension sc of
    Just e  -> (resolveAttrDecls ctx (G.extensionAttribute e) (G.extensionAttributeGroup e), Nothing)
    Nothing -> ([], Nothing)

resolveComplexContent
  :: ResolveCtx -> Set.Set Text -> G.ComplexContent
  -> ([FlatAttr], Maybe ContentModel)
resolveComplexContent ctx visited cc =
  case G.complexContentExtension cc of
    Just e  -> resolveExtension ctx visited e
    Nothing -> ([], Nothing)

resolveExtension
  :: ResolveCtx -> Set.Set Text -> G.Extension
  -> ([FlatAttr], Maybe ContentModel)
resolveExtension ctx _visited ext =
  let attrs = resolveAttrDecls ctx (G.extensionAttribute ext) (G.extensionAttributeGroup ext)
  in (attrs, Nothing)

-- =========================================================
--  Attribute resolution
-- =========================================================

resolveAttrDecls
  :: ResolveCtx
  -> Maybe G.Attribute
  -> Maybe G.AttributeGroup
  -> [FlatAttr]
resolveAttrDecls ctx mAttr mAttrGroup =
  [ flattenAttr a | Just a <- [mAttr] ]
  ++ [ fa | Just ag <- [mAttrGroup]
           , fa <- resolveAttrGroup ctx ag ]

resolveAttrGroup :: ResolveCtx -> G.AttributeGroup -> [FlatAttr]
resolveAttrGroup ctx ag =
  case G.attributeGroupName ag of
    Just n  -> case Map.lookup n (ctxAttributeGroups ctx) of
      Just _defAg -> resolveAttrDecls ctx Nothing Nothing
      Nothing     -> []
    Nothing -> []

flattenAttr :: G.Attribute -> FlatAttr
flattenAttr a = FlatAttr
  { flatAttrName     = fromMaybe "" (G.attributeName (a :: G.Attribute))
  , flatAttrType     = G.attributeType (a :: G.Attribute)
  , flatAttrRequired = G.attributeUse a == Just "required"
  }

-- =========================================================
--  Content model flattening
-- =========================================================

flattenContentModel :: ResolveCtx -> Set.Set Text -> ContentModel -> [FlatChild]
flattenContentModel ctx visited cm = case cm of
  CMSequence sq  -> flattenSeqChildren ctx visited sq
  CMChoice ch    -> flattenChoiceModel ctx visited ch
  CMAll al       -> flattenAllChildren ctx visited al
  CMGroupRef ref -> expandGroupRef ctx visited ref Nothing

flattenSeqChildren :: ResolveCtx -> Set.Set Text -> G.Sequence -> [FlatChild]
flattenSeqChildren ctx visited sq =
  [ fc
  | Just el <- [G.sequenceElement sq]
  , let fc = flattenChildElement ctx visited el
  ]
  ++ [ fc
     | Just grp <- [G.sequenceGroup sq]
     , fc <- expandGroupRef ctx visited (G.groupRef grp) Nothing
     ]

flattenChoiceModel :: ResolveCtx -> Set.Set Text -> G.Choice -> [FlatChild]
flattenChoiceModel ctx visited ch = flattenChoiceChildren ctx visited ch

flattenChoiceChildren :: ResolveCtx -> Set.Set Text -> G.Choice -> [FlatChild]
flattenChoiceChildren ctx visited ch =
  [ markOpt (flattenChildElement ctx visited el)
  | Just el <- [G.choiceElement ch]
  ]
  ++ [ markOpt fc
     | Just grp <- [G.choiceGroup ch]
     , fc <- expandGroupRef ctx visited (G.groupRef grp) Nothing
     ]
  ++ [ markOpt fc
     | Just sq <- [G.choiceSequence ch]
     , fc <- flattenSeqChildren ctx visited sq
     ]
  where markOpt fc = fc { flatChildOptional = True }

flattenAllChildren :: ResolveCtx -> Set.Set Text -> G.All -> [FlatChild]
flattenAllChildren ctx visited al =
  [ flattenChildElement ctx visited el
  | Just el <- [G.allElement al]
  ]
  ++ [ fc
     | Just grp <- [G.allGroup al]
     , fc <- expandGroupRef ctx visited (G.groupRef grp) (G.allMaxOccurs al)
     ]

expandGroupRef :: ResolveCtx -> Set.Set Text -> Text -> Maybe Text -> [FlatChild]
expandGroupRef _ctx _visited _ref _maxOcc = []

flattenChildElement :: ResolveCtx -> Set.Set Text -> G.Element -> FlatChild
flattenChildElement ctx visited el =
  let mCt      = G.elementComplexType (el :: G.Element)
      childName = fromMaybe "" mCt
      mFlatElem = case mCt of
        Just t | not (T.null t) && not (Set.member t visited) ->
          case Map.lookup t (ctxComplexTypes ctx) of
            Just ct -> Just (flattenComplexElement ctx (Set.insert t visited) t ct)
            Nothing -> Nothing
        _ -> Nothing
  in FlatChild
    { flatChildName     = childName
    , flatChildXmlName  = childName
    , flatChildType     = if mFlatElem == Nothing then mCt else Nothing
    , flatChildComplex  = mFlatElem
    , flatChildOptional = False
    , flatChildIsList   = False
    }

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

-- | String variant used in flattening traversal for Set lookups.
toHsName :: String -> String
toHsName []       = []
toHsName (c : cs) = toUpper c : cs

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
