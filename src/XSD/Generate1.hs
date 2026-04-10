{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DisambiguateRecordFields #-}

-- | Code generator that takes 'GeneratedXSDSchema.Schema' and produces
-- Haskell source code.  Directly flattens G1 types to the flat IR and
-- emits Template Haskell.  Does NOT depend on BootstrapSchema or GenerateBootstrap.
module XSD.Generate1
  ( genFromSchema
  , generateHaskellCode
  , flattenSchema
  , FlatElement (..)
  , FlatChild (..)
  , FlatAttr (..)
  ) where

import qualified XSD.GeneratedXSDSchema as G
import XSD.Generate.Helpers

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Char (toUpper, toLower)
import Data.Maybe (fromMaybe)
import Text.Read (readMaybe)

import Language.Haskell.TH (Q, Dec)
import qualified Language.Haskell.TH as TH

-- =========================================================
--  Public API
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
--  Resolve context
-- =========================================================

data ResolveCtx = ResolveCtx
  { ctxComplexTypes    :: Map.Map Text G.ComplexType
  , ctxGroups          :: Map.Map Text G.Group
  , ctxAttributeGroups :: Map.Map Text G.AttributeGroup
  , ctxElements        :: Map.Map Text G.Element
  }

mkResolveCtx :: G.Schema -> ResolveCtx
mkResolveCtx s = ResolveCtx
  { ctxComplexTypes    = Map.fromList [ (G.complexTypeName ct, ct) | ct <- G.schemaComplexTypes s, not (T.null (G.complexTypeName ct)) ]
  , ctxGroups          = Map.fromList [ (G.groupName (g :: G.Group), g)  | g  <- G.schemaGroups s,          not (T.null (G.groupName (g :: G.Group))) ]
  , ctxAttributeGroups = Map.fromList [ (G.attributeGroupName ag, ag) | ag <- G.schemaAttributeGroups s, not (T.null (G.attributeGroupName ag)) ]
  , ctxElements        = Map.fromList [ (G.elementName (e :: G.Element), e)  | e  <- G.schemaElements s,         not (T.null (G.elementName (e :: G.Element))) ]
  }

-- =========================================================
--  Schema-level flattening
-- =========================================================

flattenSchemaWithRoots :: G.Schema -> ([FlatElement], [Text])
flattenSchemaWithRoots s =
  let ctx          = mkResolveCtx s
      roots        = G.schemaElements s
      rootNames    = [ G.elementName (e :: G.Element) | e <- roots, not (T.null (G.elementName (e :: G.Element))) ]
      topLevelHsNs = Set.fromList (map (T.pack . toHsName . T.unpack) rootNames)
      (_, result)  = foldl (flattenElementDep ctx topLevelHsNs) (Set.empty, []) roots
  in (result, rootNames)

flattenElementDep
  :: ResolveCtx
  -> Set.Set Text
  -> (Set.Set Text, [FlatElement])
  -> G.Element
  -> (Set.Set Text, [FlatElement])
flattenElementDep ctx topHs (seen, acc) el =
  let mName  = G.elementName (el :: G.Element)
      name   = mName
      hsName = T.pack (toHsName (T.unpack name))
  in if Set.member hsName seen || T.null name
     then (seen, acc)
     else
       let flat   = flattenElement ctx Set.empty el
           seen0  = Set.insert hsName seen
           cplxCh = [ cf | child <- flatElemChildren flat, Just cf <- [flatChildComplex child] ]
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

flattenElement :: ResolveCtx -> Set.Set Text -> G.Element -> FlatElement
flattenElement ctx visited el =
  let name = G.elementName (el :: G.Element)
      mCt  = getEffectiveComplexType ctx el
  in case mCt of
       Just ct -> flattenComplexElement ctx visited name ct
       Nothing ->
         FlatElement
           { flatElemName      = name
           , flatElemXmlName   = name
           , flatElemAttrs     = []
           , flatElemChildren  = []
           , flatElemIsSimple  = True
           , flatElemMinOccurs = Nothing
           , flatElemMaxOccurs = Nothing
           }

getEffectiveComplexType :: ResolveCtx -> G.Element -> Maybe G.ComplexType
getEffectiveComplexType ctx el =
  case G.elementComplexType el of
    Just ct -> Just ct
    Nothing -> G.elementType (el :: G.Element) >>= \t -> Map.lookup t (ctxComplexTypes ctx)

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
  let topAttrs = resolveAttrDecls ctx (G.complexTypeAttributes ct) (G.complexTypeAttributeGroups ct)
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
    (_, _, _, Just g)  -> let n = G.groupName (g :: G.Group) in if T.null n then Nothing else Just (CMGroupRef n)
    _                  -> Nothing

resolveSimpleContent :: ResolveCtx -> G.SimpleContent -> ([FlatAttr], Maybe ContentModel)
resolveSimpleContent _ctx sc =
  case G.simpleContentExtension sc of
    Just e  -> (resolveAttrDecls' (G.extensionAttributes e) (G.extensionAttributeGroups e), Nothing)
    Nothing -> ([], Nothing)
  where
    resolveAttrDecls' attrs _attrGroups = map flattenAttr attrs

resolveComplexContent
  :: ResolveCtx -> Set.Set Text -> G.ComplexContent
  -> ([FlatAttr], Maybe ContentModel)
resolveComplexContent ctx visited cc =
  case (G.complexContentRestriction cc, G.complexContentExtension cc) of
    (_, Just e) -> resolveExtension ctx visited e
    (Just r, _) -> resolveRestriction ctx visited r
    _           -> ([], Nothing)

-- | Resolve a complexContent restriction by inheriting base type content.
-- G.Restriction only exposes restrictionBase (no attributes/sequence fields
-- because XMLSchema.xsd uses topLevelAttribute which prohibits those).
-- We therefore treat restriction like extension: inherit the base type's
-- content model and attributes unchanged.  Prohibition overrides cannot
-- be applied without the missing fields.
resolveRestriction
  :: ResolveCtx -> Set.Set Text -> G.Restriction
  -> ([FlatAttr], Maybe ContentModel)
resolveRestriction ctx visited r =
  case G.restrictionBase r of
    Just baseName ->
      case Map.lookup baseName (ctxComplexTypes ctx) of
        Just baseCt | not (Set.member baseName visited) ->
          resolveComplexTypeContent ctx (Set.insert baseName visited) baseCt
        _ -> ([], Nothing)
    Nothing -> ([], Nothing)

resolveExtension
  :: ResolveCtx -> Set.Set Text -> G.Extension
  -> ([FlatAttr], Maybe ContentModel)
resolveExtension ctx visited ext =
  let baseName = G.extensionBase ext
      (baseAttrs, baseCM) = case Map.lookup baseName (ctxComplexTypes ctx) of
        Just baseCt | not (Set.member baseName visited) ->
          resolveComplexTypeContent ctx (Set.insert baseName visited) baseCt
        _ -> ([], Nothing)
      extAttrs = resolveAttrDecls ctx (G.extensionAttributes ext) (G.extensionAttributeGroups ext)
      extCM    = extensionContentModel ext
      mergedCM = extCM `firstJust` baseCM
  in (baseAttrs ++ extAttrs, mergedCM)

firstJust :: Maybe a -> Maybe a -> Maybe a
firstJust (Just x) _ = Just x
firstJust Nothing  y = y

extensionContentModel :: G.Extension -> Maybe ContentModel
extensionContentModel e =
  case (G.extensionSequence e, G.extensionChoice e, G.extensionAll e, G.extensionGroup e) of
    (Just sq, _, _, _) -> Just (CMSequence sq)
    (_, Just ch, _, _) -> Just (CMChoice ch)
    (_, _, Just al, _) -> Just (CMAll al)
    (_, _, _, Just g)  -> let n = G.groupName (g :: G.Group) in if T.null n then Nothing else Just (CMGroupRef n)
    _                  -> Nothing

-- =========================================================
--  Attribute resolution
-- =========================================================

resolveAttrDecls :: ResolveCtx -> [G.Attribute] -> [G.AttributeGroup] -> [FlatAttr]
resolveAttrDecls ctx attrs attrGroups =
  [ fa | a <- attrs
       , let fa = flattenAttr a
       , not (T.null (flatAttrName fa)) ]
  ++ concatMap (resolveAttrGroup ctx) attrGroups

resolveAttrGroup :: ResolveCtx -> G.AttributeGroup -> [FlatAttr]
resolveAttrGroup ctx ag =
  let n = G.attributeGroupName ag
  in if T.null n then []
     else case Map.lookup n (ctxAttributeGroups ctx) of
       Just defAg -> resolveAttrDecls ctx (G.attributeGroupAttributes defAg) (G.attributeGroupAttributeGroups defAg)
       Nothing    -> []

flattenAttr :: G.Attribute -> FlatAttr
flattenAttr a = FlatAttr
  { flatAttrName     = G.attributeName (a :: G.Attribute)
  , flatAttrType     = G.attributeType (a :: G.Attribute)
  , flatAttrRequired = False  -- G.Attribute (from topLevelAttribute) has no 'use'; always optional
  }

-- =========================================================
--  Content model flattening
-- =========================================================

flattenContentModel :: ResolveCtx -> Set.Set Text -> ContentModel -> [FlatChild]
flattenContentModel ctx visited cm = case cm of
  CMSequence sq  ->
    let children = concatMap (flattenSeqChild ctx visited) (seqChildren sq)
        isSeqOpt = G.sequenceMinOccurs sq == Just "0"
    in if isSeqOpt
       then map (\fc -> fc { flatChildOptional = True }) children
       else children
  CMChoice ch    -> flattenChoiceModel ctx visited ch
  CMAll al       -> concatMap (flattenAllChild ctx visited) (allChildren al)
  CMGroupRef ref -> expandGroupRef ctx visited ref Nothing

data SeqChild = SEElement G.Element | SEGroup G.Group | SEChoice G.Choice | SESeq G.Sequence

seqChildren :: G.Sequence -> [SeqChild]
seqChildren sq =
  map SEElement (G.sequenceElements sq)
  ++ map SEGroup  (G.sequenceGroups sq)
  ++ map SEChoice (G.sequenceChoices sq)
  ++ map SESeq    (G.sequenceSequences sq)

flattenSeqChild :: ResolveCtx -> Set.Set Text -> SeqChild -> [FlatChild]
flattenSeqChild ctx visited sc = case sc of
  SEElement el
    | not (T.null (G.elementName (el :: G.Element))) -> [flattenChildElement ctx visited el]
    | otherwise -> []  -- skip ref-only elements (no name attribute)
  SEGroup g    -> let n = G.groupName (g :: G.Group) in if T.null n then [] else expandGroupRef ctx visited n Nothing
  SEChoice ch  -> flattenChoiceModel ctx visited ch
  SESeq sq     ->
    let children = concatMap (flattenSeqChild ctx visited) (seqChildren sq)
        isList   = isListMaxOccurs (G.sequenceMaxOccurs sq)
        isOpt    = G.sequenceMinOccurs sq == Just "0"
    in if isList
       then map (\fc -> fc { flatChildIsList = True, flatChildOptional = True }) children
       else if isOpt
            then map (\fc -> fc { flatChildOptional = True }) children
            else children

data ChoiceChild = CCElement G.Element | CCGroup G.Group | CCChoice G.Choice | CCSeq G.Sequence

choiceChildren :: G.Choice -> [ChoiceChild]
choiceChildren ch =
  map CCElement (G.choiceElements ch)
  ++ map CCGroup  (G.choiceGroups ch)
  ++ map CCChoice (G.choiceChoices ch)
  ++ map CCSeq    (G.choiceSequences ch)

flattenChoiceModel :: ResolveCtx -> Set.Set Text -> G.Choice -> [FlatChild]
flattenChoiceModel ctx visited ch =
  let isList   = isListMaxOccurs (G.choiceMaxOccurs ch)
      children = concatMap (flattenChoiceChild ctx visited) (choiceChildren ch)
  in if isList
     then map (\fc -> fc { flatChildIsList = True, flatChildOptional = True }) children
     else children

flattenChoiceChild :: ResolveCtx -> Set.Set Text -> ChoiceChild -> [FlatChild]
flattenChoiceChild ctx visited cc = map markOpt $ case cc of
  CCElement el
    | not (T.null (G.elementName (el :: G.Element))) -> [flattenChildElement ctx visited el]
    | otherwise -> []  -- skip ref-only elements (no name attribute)
  CCGroup g    -> let n = G.groupName (g :: G.Group) in if T.null n then [] else expandGroupRef ctx visited n Nothing
  CCChoice ch  -> flattenChoiceModel ctx visited ch
  CCSeq sq     -> concatMap (flattenSeqChild ctx visited) (seqChildren sq)
  where markOpt fc = fc { flatChildOptional = True }

data AllChild = AEElement G.Element | AEGroup G.Group

allChildren :: G.All -> [AllChild]
allChildren al =
  map AEElement (G.allElements al)
  ++ map AEGroup (G.allGroups al)

flattenAllChild :: ResolveCtx -> Set.Set Text -> AllChild -> [FlatChild]
flattenAllChild ctx visited ac = case ac of
  AEElement el
    | not (T.null (G.elementName (el :: G.Element))) -> [flattenChildElement ctx visited el]
    | otherwise -> []  -- skip ref-only elements (no name attribute)
  AEGroup g    -> let n = G.groupName (g :: G.Group) in if T.null n then [] else expandGroupRef ctx visited n Nothing

expandGroupRef :: ResolveCtx -> Set.Set Text -> Text -> Maybe Text -> [FlatChild]
expandGroupRef ctx visited ref maxOcc =
  let isList   = isListMaxOccurs maxOcc
      children = case Map.lookup ref (ctxGroups ctx) of
        Just grp ->
          case (G.groupSequence grp, G.groupChoice grp, G.groupAll grp) of
            (Just sq, _, _) -> concatMap (flattenSeqChild ctx visited) (seqChildren sq)
            (_, Just ch, _) -> flattenChoiceModel ctx visited ch
            (_, _, Just al) -> concatMap (flattenAllChild ctx visited) (allChildren al)
            _               -> []
        Nothing -> []
  in if isList
     then map (\fc -> fc { flatChildIsList = True, flatChildOptional = True }) children
     else children

flattenChildElement :: ResolveCtx -> Set.Set Text -> G.Element -> FlatChild
flattenChildElement ctx visited el =
  let childName = G.elementName (el :: G.Element)
      mCt       = getEffectiveComplexType ctx el
      isList'   = isListElem el
      mFlatElem = case mCt of
        Just ct | not (Set.member childName visited) ->
          Just (flattenComplexElement ctx (Set.insert childName visited) childName ct)
        _ -> Nothing
  in FlatChild
    { flatChildName     = childName
    , flatChildXmlName  = childName
    , flatChildType     = if mFlatElem == Nothing then G.elementType (el :: G.Element) else Nothing
    , flatChildComplex  = mFlatElem
    , flatChildOptional = False
    , flatChildIsList   = isList'
    }

-- =========================================================
--  Occurrence helpers
-- =========================================================

isListMaxOccurs :: Maybe Text -> Bool
isListMaxOccurs (Just "unbounded") = True
isListMaxOccurs (Just n) = case readMaybe (T.unpack n) :: Maybe Int of
  Just m | m > 1 -> True
  _              -> False
isListMaxOccurs Nothing = False

isListElem :: G.Element -> Bool
isListElem _el = False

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

-- | Strip namespace prefix (e.g. "xs:" from "xs:double" -> "double").
stripNsPrefix :: Text -> Text
stripNsPrefix t = case T.breakOn ":" t of
  (_, rest) | T.length rest > 1 -> T.tail rest
  _                              -> t

xsdTypeToHaskell :: Maybe Text -> TH.Type
xsdTypeToHaskell Nothing      = TH.ConT (TH.mkName "T.Text")
xsdTypeToHaskell (Just qname) = case stripNsPrefix qname of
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
xsdTypeParserName (Just qname) = case stripNsPrefix qname of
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
xsdTypeRenderer Nothing      val = val
xsdTypeRenderer (Just qname) val = case stripNsPrefix qname of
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
-- Capitalises first letter and replaces '-' and ':' with '_'.
toHsName' :: Text -> String
toHsName' = T.unpack . capitalizeT . T.map (\b -> if b `elem` ("-:" :: String) then '_' else b)

-- | String variant used in the flattening traversal for Set lookups.
toHsName :: String -> String
toHsName []       = []
toHsName (c : cs) = toUpper c : map (\b -> if b `elem` ("-:" :: String) then '_' else b) cs

toFieldName :: Text -> Text -> String
toFieldName parent child =
  let sanitize t = T.map (\b -> if b `elem` ("-:" :: String) then '_' else b) t
      p   = sanitize parent
      c   = capitalizeT (sanitize child)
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
