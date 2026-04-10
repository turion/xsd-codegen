{-# LANGUAGE OverloadedStrings #-}

-- | Template Haskell generator for creating Haskell types and
-- serialization/parsing functions from a comprehensive 'Schema'.
--
-- Supports all XSD constructs in XMLSchema.xsd:
-- complexContent\/extension\/restriction, groups, attributeGroups,
-- choice, all, simpleContent, union, list, etc.
module XSD.GenerateBootstrap
  ( genFromSchema
  , generateHaskellCode
  , flattenSchema
  , FlatElement(..)
  , FlatChild(..)
  , FlatAttr(..)
  -- * Flat-IR code generation (for use by Generate1, Generate2)
  , genFromFlat
  , generateHaskellCodeFromFlat
  ) where

import XSD.BootstrapSchema as XSD
import XSD.Generate.Helpers hiding (capitalize)

import Language.Haskell.TH
import Language.Haskell.TH.Syntax as TH

import Data.Text (Text)
import qualified Data.Text as T
import Data.Char (toUpper, toLower)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Text.Read (readMaybe)
import Data.Maybe (fromMaybe)

-- =========================================================
--  Schema introspection
-- =========================================================

-- | Extract top-level elements from schema children.
schemaElements :: XSD.Schema -> [XSD.Element]
schemaElements s = [ e | SCElement e <- XSD.schemaChildren s ]

-- | Extract top-level complex types from schema children.
schemaComplexTypes :: XSD.Schema -> [XSD.ComplexType]
schemaComplexTypes s = [ ct | SCComplexType ct <- XSD.schemaChildren s ]

-- | Extract top-level simple types from schema children.
schemaSimpleTypes :: XSD.Schema -> [XSD.SimpleType]
schemaSimpleTypes s = [ st | SCSimpleType st <- XSD.schemaChildren s ]

-- | Extract top-level groups from schema children.
schemaGroups :: XSD.Schema -> [XSD.Group]
schemaGroups s = [ g | SCGroup g <- XSD.schemaChildren s ]

-- | Extract top-level attribute groups from schema children.
schemaAttributeGroups :: XSD.Schema -> [XSD.AttributeGroup]
schemaAttributeGroups s = [ ag | SCAttributeGroup ag <- XSD.schemaChildren s ]

-- | Extract top-level attributes from schema children.
schemaAttrs :: XSD.Schema -> [XSD.Attribute]
schemaAttrs s = [ a | SCAttribute a <- XSD.schemaChildren s ]

-- =========================================================
--  Named type resolution context
-- =========================================================

-- | Context with all lookup maps for resolving references.
data ResolveCtx = ResolveCtx
  { ctxComplexTypes    :: Map.Map Text XSD.ComplexType
  , ctxSimpleTypes     :: Map.Map Text XSD.SimpleType
  , ctxGroups          :: Map.Map Text XSD.Group
  , ctxAttributeGroups :: Map.Map Text XSD.AttributeGroup
  , ctxElements        :: Map.Map Text XSD.Element
  , ctxAttributes      :: Map.Map Text XSD.Attribute
  }

-- | Build a resolve context from a schema.
mkResolveCtx :: XSD.Schema -> ResolveCtx
mkResolveCtx schema = ResolveCtx
  { ctxComplexTypes    = Map.fromList [ (n, ct) | ct <- schemaComplexTypes schema, Just n <- [XSD.complexTypeName ct] ]
  , ctxSimpleTypes     = Map.fromList [ (n, st) | st <- schemaSimpleTypes schema, Just n <- [XSD.simpleTypeName st] ]
  , ctxGroups          = Map.fromList [ (n, g)  | g  <- schemaGroups schema, Just n <- [XSD.groupName g] ]
  , ctxAttributeGroups = Map.fromList [ (n, ag) | ag <- schemaAttributeGroups schema, Just n <- [XSD.attributeGroupName ag] ]
  , ctxElements        = Map.fromList [ (n, e)  | e  <- schemaElements schema, Just n <- [XSD.elementName e] ]
  , ctxAttributes      = Map.fromList [ (n, a)  | a  <- schemaAttrs schema, Just n <- [XSD.attributeName a] ]
  }

-- =========================================================
--  Flat representation for code generation
-- =========================================================

-- FlatElement, FlatAttr, FlatChild are imported from XSD.Generate.Helpers.

-- =========================================================
--  Flattening: Schema -> [FlatElement]
-- =========================================================

-- | Flatten all root elements into a list of FlatElements
-- in dependency order (children before parents), deduplicating
-- by Haskell type name.
flattenSchema :: XSD.Schema -> [FlatElement]
flattenSchema schema =
  let ctx = mkResolveCtx schema
      roots = schemaElements schema
      -- Collect names of all top-level elements.
      -- When these appear as children of other elements (potentially with a
      -- different type like localElement vs topLevelElement), we defer to
      -- the top-level definition.
      topLevelNames = Set.fromList
        [ T.pack (toHsName n)
        | e <- roots
        , let n = fromMaybe "" (XSD.elementName e)
        , not (T.null n)
        ]
      (_, result) = foldl (flattenElementDep ctx topLevelNames) (Set.empty, []) roots
  in result

-- | Flatten an element and all its dependencies (children first).
flattenElementDep :: ResolveCtx -> Set.Set Text -> (Set.Set Text, [FlatElement]) -> XSD.Element -> (Set.Set Text, [FlatElement])
flattenElementDep ctx topLevelNames (seen, acc) el =
  let name = fromMaybe "" (XSD.elementName el)
      hsName = T.pack (toHsName name)
  in if Set.member hsName seen || T.null name
     then (seen, acc)
     else
       let flat = flattenElement ctx Set.empty el
           seen0 = Set.insert hsName seen
           complexChildren = [ cf | child <- flatElemChildren flat, Just cf <- [flatChildComplex child] ]
           (seen', acc') = foldl (\(s, a) cf ->
             let cfName = T.pack (toHsName (flatElemName cf))
             in if Set.member cfName s
                then (s, a)
                -- If this child name is a top-level element name that
                -- hasn't been processed yet, skip it here.  It will be
                -- processed later when we reach the top-level element in
                -- the roots list, ensuring the correct type is used.
                else if Set.member cfName topLevelNames && not (Set.member cfName s)
                     then (s, a)
                     else let allSub = collectAllFlat cf
                              (s', a') = foldl (\(ss, aa) sub ->
                                let subName = T.pack (toHsName (flatElemName sub))
                                in if Set.member subName ss
                                   then (ss, aa)
                                   -- Don't add top-level element names from
                                   -- sub-children: they'll be processed as
                                   -- roots with their own (correct) type.
                                   else if Set.member subName topLevelNames
                                        then (ss, aa)
                                        else (Set.insert subName ss, aa ++ [sub])
                                ) (s, a) allSub
                          in (s', a')
             ) (seen0, acc) complexChildren
       in (seen', acc' ++ [flat])

-- | Collect all FlatElements from a tree (children first, then self).
-- | Flatten a single element into a FlatElement.
flattenElement :: ResolveCtx -> Set.Set Text -> XSD.Element -> FlatElement
flattenElement ctx visited el =
  let resolvedEl = resolveElementRef ctx el
      elemName = fromMaybe "" (XSD.elementName resolvedEl)
      mCt = getEffectiveComplexType ctx resolvedEl
  in case mCt of
       Just ct -> flattenComplexElement ctx visited elemName ct resolvedEl
       Nothing -> FlatElement
         { flatElemName = elemName
         , flatElemXmlName = elemName
         , flatElemAttrs = []
         , flatElemChildren = []
         , flatElemIsSimple = True
         , flatElemMinOccurs = XSD.elementMinOccurs resolvedEl
         , flatElemMaxOccurs = XSD.elementMaxOccurs resolvedEl
         }

-- | Resolve an element ref.
resolveElementRef :: ResolveCtx -> XSD.Element -> XSD.Element
resolveElementRef ctx el = case XSD.elementRef el of
  Just ref -> case Map.lookup ref (ctxElements ctx) of
    Just refEl -> refEl
    Nothing    -> el
  Nothing -> el

-- | Get the effective complex type for an element (inline or referenced).
getEffectiveComplexType :: ResolveCtx -> XSD.Element -> Maybe XSD.ComplexType
getEffectiveComplexType ctx el = case XSD.elementComplexType el of
  Just ct -> Just ct
  Nothing -> XSD.elementType el >>= \t -> Map.lookup t (ctxComplexTypes ctx)

-- | Flatten a complex element.
flattenComplexElement :: ResolveCtx -> Set.Set Text -> Text -> XSD.ComplexType -> XSD.Element -> FlatElement
flattenComplexElement ctx visited name ct el =
  let (attrs, mCM) = resolveComplexTypeContent ctx Set.empty ct
      children = case mCM of
        Just cm -> flattenContentModel ctx visited cm
        Nothing -> []
      -- Deduplicate children with the same Haskell field name.
      -- When the same element name appears in multiple choice branches
      -- or at different positions, merge them into a single optional field.
      deduped = deduplicateChildren children
  in FlatElement
    { flatElemName = name
    , flatElemXmlName = name
    , flatElemAttrs = attrs
    , flatElemChildren = deduped
    , flatElemIsSimple = False
    , flatElemMinOccurs = XSD.elementMinOccurs el
    , flatElemMaxOccurs = XSD.elementMaxOccurs el
    }

-- | Deduplicate children with the same field name.
-- If the same element name appears multiple times (e.g. from different
-- choice branches), keep only the first occurrence and mark it optional.
deduplicateChildren :: [FlatChild] -> [FlatChild]
deduplicateChildren = go Set.empty
  where
    go _ [] = []
    go seen (c:cs)
      | Set.member (flatChildName c) seen = go seen cs
      | otherwise =
          let name = flatChildName c
              isDup = any (\x -> flatChildName x == name) cs
              c' = if isDup then c { flatChildOptional = True } else c
          in c' : go (Set.insert name seen) cs

-- | Resolve the content of a complex type.
-- Returns (attributes, maybe content model).
resolveComplexTypeContent :: ResolveCtx -> Set.Set Text -> XSD.ComplexType
                          -> ([FlatAttr], Maybe XSD.ContentModel)
resolveComplexTypeContent ctx visited ct =
  let -- Top-level attribute declarations on the complexType itself
      topAttrs = resolveAttrDecls ctx (XSD.complexTypeAttrDecls ct)
      (contentAttrs, mCM) = case XSD.complexTypeContent ct of
        Nothing -> ([], Nothing)
        Just (CTDirect cm) -> ([], Just cm)
        Just (CTComplexContent cc) -> resolveComplexContent ctx visited cc
        Just (CTSimpleContent sc) -> resolveSimpleContent ctx sc
  in (topAttrs ++ contentAttrs, mCM)

-- | Resolve complexContent (extension or restriction).
resolveComplexContent :: ResolveCtx -> Set.Set Text -> XSD.ComplexContent
                      -> ([FlatAttr], Maybe XSD.ContentModel)
resolveComplexContent ctx visited cc = case XSD.complexContentChild cc of
  CCCExtension ext -> resolveExtension ctx visited ext
  CCCRestriction restr -> resolveRestriction ctx visited restr

-- | Resolve simpleContent.
resolveSimpleContent :: ResolveCtx -> XSD.SimpleContent
                     -> ([FlatAttr], Maybe XSD.ContentModel)
resolveSimpleContent ctx sc = case XSD.simpleContentChild sc of
  SCCExtension ext ->
    let attrs = resolveAttrDecls ctx (XSD.extensionAttrDecls ext)
    in (attrs, Nothing)
  SCCRestriction restr ->
    let attrs = resolveAttrDecls ctx (XSD.restrictionAttrDecls restr)
    in (attrs, Nothing)

-- | Resolve an extension.
resolveExtension :: ResolveCtx -> Set.Set Text -> XSD.Extension
                 -> ([FlatAttr], Maybe XSD.ContentModel)
resolveExtension ctx visited ext =
  let baseName = XSD.extensionBase ext
      (baseAttrs, baseCM) = case Map.lookup baseName (ctxComplexTypes ctx) of
        Just baseCt
          | not (Set.member baseName visited) ->
              resolveComplexTypeContent ctx (Set.insert baseName visited) baseCt
        _ -> ([], Nothing)
      extAttrs = resolveAttrDecls ctx (XSD.extensionAttrDecls ext)
      extCM = XSD.extensionContentModel ext
      allAttrs = baseAttrs ++ extAttrs
      mergedCM = case extCM of
        Just cm -> Just cm
        Nothing -> baseCM
  in (allAttrs, mergedCM)

-- | Resolve a restriction.
-- Inherits attributes from the base type, then applies the restriction's
-- own attribute declarations:
--   * Attributes with use="prohibited" are removed from the result type.
--   * Re-declared attributes (with a new use= or type=) override the base
--     version, including making an optional base attr required via
--     use="required".
--   * The restriction's own content model is used when present; otherwise
--     the base content model is inherited.
resolveRestriction :: ResolveCtx -> Set.Set Text -> XSD.Restriction
                   -> ([FlatAttr], Maybe XSD.ContentModel)
resolveRestriction ctx visited restr =
  let -- Get the base type's attributes
      baseName = XSD.restrictionBase restr
      (baseAttrs, baseCM) = case baseName of
        Just bn -> case Map.lookup bn (ctxComplexTypes ctx) of
          Just baseCt
            | not (Set.member bn visited) ->
                resolveComplexTypeContent ctx (Set.insert bn visited) baseCt
          _ -> ([], Nothing)
        Nothing -> ([], Nothing)
      -- Get the restriction's own attribute declarations
      restrAttrDecls = XSD.restrictionAttrDecls restr
      -- Collect names of attributes that are explicitly prohibited
      prohibitedNames = Set.fromList
        [ fromMaybe (fromMaybe "" (XSD.attributeRef a)) (XSD.attributeName a)
        | AOAttribute a <- restrAttrDecls
        , XSD.attributeUse a == Just "prohibited"
        ]
      -- Collect names of attributes that are re-declared (non-prohibited)
      redeclaredNames = Set.fromList
        [ fromMaybe "" (XSD.attributeName a)
        | AOAttribute a <- restrAttrDecls
        , XSD.attributeUse a /= Just "prohibited"
        ]
      -- Keep base attrs that are neither prohibited nor redeclared
      filteredBaseAttrs =
        [ fa
        | fa <- baseAttrs
        , not (Set.member (flatAttrName fa) prohibitedNames)
        , not (Set.member (flatAttrName fa) redeclaredNames)
        ]
      -- Resolve the restriction's own non-prohibited attrs.
      -- The restriction may make a base-optional attr required (use="required").
      restrAttrs = resolveAttrDecls ctx
        [ ad | ad <- restrAttrDecls
        , case ad of
            AOAttribute a -> XSD.attributeUse a /= Just "prohibited"
            _ -> True
        ]
      cm = XSD.restrictionContentModel restr `firstJustCM` baseCM
  in (filteredBaseAttrs ++ restrAttrs, cm)

-- | Pick the first non-Nothing content model.
firstJustCM :: Maybe XSD.ContentModel -> Maybe XSD.ContentModel -> Maybe XSD.ContentModel
firstJustCM (Just x) _ = Just x
firstJustCM Nothing  y = y

-- | Resolve attribute declarations, expanding attributeGroup references.
-- Attributes with empty names (after ref-fallback) are silently dropped.
resolveAttrDecls :: ResolveCtx -> [XSD.AttrOrAttrGroup] -> [FlatAttr]
resolveAttrDecls ctx = concatMap resolve
  where
    resolve (AOAttribute attr) =
      let fa = flattenAttr attr
      in if T.null (flatAttrName fa) then [] else [fa]
    resolve (AOAttributeGroupRef ref) =
      case Map.lookup ref (ctxAttributeGroups ctx) of
        Just ag -> resolveAttrDecls ctx (XSD.agcAttributes (XSD.attributeGroupContent ag))
        Nothing -> []

-- | Flatten an attribute.
-- Uses 'attributeRef' as fallback when 'attributeName' is absent
-- (e.g. @<xs:attribute ref="xml:lang"/>@).
flattenAttr :: XSD.Attribute -> FlatAttr
flattenAttr attr = FlatAttr
  { flatAttrName = fromMaybe (fromMaybe "" (XSD.attributeRef attr)) (XSD.attributeName attr)
  , flatAttrType = XSD.attributeType attr
  , flatAttrRequired = XSD.attributeUse attr == Just "required"
  }

-- | Flatten a content model into FlatChild list.
-- If the top-level sequence has minOccurs="0", all children become optional.
flattenContentModel :: ResolveCtx -> Set.Set Text -> XSD.ContentModel -> [FlatChild]
flattenContentModel ctx visited cm = case cm of
  CMSequence sq ->
    let children = concatMap (flattenSequenceChild ctx visited) (XSD.sequenceChildren sq)
        isSeqOpt = XSD.sequenceMinOccurs sq == Just "0"
    in if isSeqOpt
       then map (\fc -> fc { flatChildOptional = True }) children
       else children
  CMChoice ch   -> flattenChoiceModel ctx visited ch
  CMAll al      -> concatMap (flattenAllChild ctx visited) (XSD.allChildren al)
  CMGroupRef ref minOcc maxOcc -> expandGroupRef ctx visited ref minOcc maxOcc

flattenSequenceChild :: ResolveCtx -> Set.Set Text -> XSD.SequenceChild -> [FlatChild]
flattenSequenceChild ctx visited sc = case sc of
  SElement el -> [flattenChildElement ctx visited el]
  SSequence sq ->
    let children = concatMap (flattenSequenceChild ctx visited) (XSD.sequenceChildren sq)
        isSeqList = isListMaxOccurs (XSD.sequenceMaxOccurs sq)
        isSeqOpt  = XSD.sequenceMinOccurs sq == Just "0"
    in if isSeqList
       then map (\fc -> fc { flatChildIsList = True, flatChildOptional = True }) children
       else if isSeqOpt
            then map (\fc -> fc { flatChildOptional = True }) children
            else children
  SChoice ch -> flattenChoiceModel ctx visited ch
  SGroupRef ref minOcc maxOcc -> expandGroupRef ctx visited ref minOcc maxOcc
  SAny _any -> []

-- | Flatten a Choice model group, accounting for its own minOccurs/maxOccurs.
-- When maxOccurs > 1 or unbounded, all children become optional lists.
flattenChoiceModel :: ResolveCtx -> Set.Set Text -> XSD.Choice -> [FlatChild]
flattenChoiceModel ctx visited ch =
  let isList = isListMaxOccurs (XSD.choiceMaxOccurs ch)
      children = concatMap (flattenChoiceChild ctx visited) (XSD.choiceChildren ch)
  in if isList
     then map (\fc -> fc { flatChildIsList = True, flatChildOptional = True }) children
     else children

flattenChoiceChild :: ResolveCtx -> Set.Set Text -> XSD.ChoiceChild -> [FlatChild]
flattenChoiceChild ctx visited cc = map markOptional $ case cc of
  CElement el -> [flattenChildElement ctx visited el]
  CSequence sq -> concatMap (flattenSequenceChild ctx visited) (XSD.sequenceChildren sq)
  CChoice ch -> flattenChoiceModel ctx visited ch
  CGroupRef ref minOcc maxOcc -> expandGroupRef ctx visited ref minOcc maxOcc
  CAny _any -> []
  where
    markOptional fc = fc { flatChildOptional = True }

flattenAllChild :: ResolveCtx -> Set.Set Text -> XSD.AllChild -> [FlatChild]
flattenAllChild ctx visited ac = case ac of
  AElement el -> [flattenChildElement ctx visited el]
  AAny _any -> []
  AGroupRef ref minOcc maxOcc -> expandGroupRef ctx visited ref minOcc maxOcc

expandGroupRef :: ResolveCtx -> Set.Set Text -> Text -> Maybe Text -> Maybe Text -> [FlatChild]
expandGroupRef ctx visited ref _minOcc maxOcc =
  let isList = isListMaxOccurs maxOcc
      children = case Map.lookup ref (ctxGroups ctx) of
        Just grp -> case XSD.groupContent grp of
          Just (GSequence sq) -> concatMap (flattenSequenceChild ctx visited) (XSD.sequenceChildren sq)
          Just (GChoice ch)   -> flattenChoiceModel ctx visited ch
          Just (GAll al)      -> concatMap (flattenAllChild ctx visited) (XSD.allChildren al)
          Nothing -> []
        Nothing -> []
  in if isList
     then map (\fc -> fc { flatChildIsList = True, flatChildOptional = True }) children
     else children

-- | Flatten a child element.
-- Note: minOccurs/maxOccurs live on the *reference* element (el), not the
-- resolved definition (resolvedEl), so we check both.
flattenChildElement :: ResolveCtx -> Set.Set Text -> XSD.Element -> FlatChild
flattenChildElement ctx visited el =
  let resolvedEl = resolveElementRef ctx el
      childName = fromMaybe "" (XSD.elementName resolvedEl)
      mCt = getEffectiveComplexType ctx resolvedEl
      -- minOccurs/maxOccurs come from the reference, not the definition
      isOpt = isOptionalElem el || isOptionalElem resolvedEl
      isList' = isListElem el || isListElem resolvedEl
      mFlatElem = case mCt of
        Just ct
          | not (Set.member childName visited) ->
              Just (flattenComplexElement ctx (Set.insert childName visited) childName ct resolvedEl)
        _ -> Nothing
  in FlatChild
    { flatChildName = childName
    , flatChildXmlName = childName
    , flatChildType = if mFlatElem == Nothing then XSD.elementType resolvedEl else Nothing
    , flatChildComplex = mFlatElem
    , flatChildOptional = isOpt
    , flatChildIsList = isList'
    }

-- | Does a 'maxOccurs' value mean "list"?
isListMaxOccurs :: Maybe Text -> Bool
isListMaxOccurs (Just "unbounded") = True
isListMaxOccurs (Just n) = case readMaybe (T.unpack n) :: Maybe Int of
  Just m | m > 1 -> True
  _ -> False
isListMaxOccurs Nothing = False

-- | Is this element optional (minOccurs == 0)?
isOptionalElem :: XSD.Element -> Bool
isOptionalElem el = XSD.elementMinOccurs el == Just "0"

-- | Is this element a list (maxOccurs > 1 or unbounded)?
isListElem :: XSD.Element -> Bool
isListElem el = case XSD.elementMaxOccurs el of
  Just "unbounded" -> True
  Just n -> case readMaybe (T.unpack n) :: Maybe Int of
    Just m | m > 1 -> True
    _ -> False
  Nothing -> False

-- =========================================================
--  Code generation
-- =========================================================

-- | Generate declarations from a schema.
genFromSchema :: XSD.Schema -> Q [Dec]
genFromSchema schema = do
  let allFlat = flattenSchema schema
      roots = schemaElements schema
  perElement <- concat <$> mapM genFlatElement allFlat
  sumDecs <- if length roots > 1
             then genSumType roots
             else pure []
  pure (perElement ++ sumDecs)

-- | Generate declarations for a single flat element.
genFlatElement :: FlatElement -> Q [Dec]
genFlatElement fe
  | flatElemIsSimple fe && null (flatElemAttrs fe) = genSimpleElement fe
  | otherwise = genComplexFlatElement fe

-- | Generate for an element with simple text content.
genSimpleElement :: FlatElement -> Q [Dec]
genSimpleElement fe = do
  let baseName     = mkName (toHsName (flatElemName fe))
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
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseSimpleBody fe typeName)) []]
      renderSig = SigD rendererName (ArrowT `AppT` ConT typeName `AppT` xmlElement)
      renderFun = FunD rendererName [Clause [ConP typeName [] [VarP (mkName "c")]] (NormalB (renderSimpleBody fe)) []]
      inst = mkXsdParseableInstance typeName parserName rendererName
  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

-- | Generate for a complex element.
genComplexFlatElement :: FlatElement -> Q [Dec]
genComplexFlatElement fe = do
  let baseName     = mkName (toHsName (flatElemName fe))
      typeName     = baseName
      parserName   = mkName $ "parse" ++ nameBase baseName
      rendererName = mkName $ "render" ++ nameBase baseName
      xmlElement   = ConT (mkName "Data.XML.Types.Element")
      validTy      = ConT (mkName "XSD.Helpers.Validation")

      mkAttrField attr =
        let fldName = mkName $ toFieldName (flatElemName fe) (flatAttrName attr)
            baseType = xsdTypeToHaskell (flatAttrType attr)
            fldType
              | flatAttrRequired attr = baseType
              | otherwise             = AppT (ConT (mkName "Maybe")) baseType
        in (fldName, Bang NoSourceUnpackedness NoSourceStrictness, fldType)

      mkRecField child =
        let fldName = mkName $ toChildFieldName fe child
            baseType
              | isComplexFlatChild child = ConT (mkName (toHsName (flatChildName child)))
              | otherwise = xsdTypeToHaskell (flatChildType child)
            fldType
              | flatChildIsList child    = AppT ListT baseType
              | flatChildOptional child  = AppT (ConT (mkName "Maybe")) baseType
              | otherwise                = baseType
        in (fldName, Bang NoSourceUnpackedness NoSourceStrictness, fldType)

      attrFields = map mkAttrField (flatElemAttrs fe)
      childFields = map mkRecField (flatElemChildren fe)
      recFields = attrFields ++ childFields

      dataDec = DataD [] typeName [] Nothing
                [RecC typeName recFields]
                [DerivClause Nothing [ConT (mkName "Show"), ConT (mkName "Eq")]]

      parseSig = SigD parserName (ArrowT `AppT` xmlElement `AppT` (validTy `AppT` ConT typeName))
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseComplexBody fe typeName)) []]

      renderSig = SigD rendererName (ArrowT `AppT` ConT typeName `AppT` xmlElement)
      hasAnyField = not (null (flatElemAttrs fe)) || not (null (flatElemChildren fe))
      renderVarName = if hasAnyField then mkName "v" else mkName "_v"
      renderFun = FunD rendererName [Clause [VarP renderVarName] (NormalB (renderComplexBody fe)) []]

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

genSumType :: [XSD.Element] -> Q [Dec]
genSumType elements = do
  let sumTyName = mkName "Root"
      xmlElement = ConT (mkName "Data.XML.Types.Element")
      validTy    = ConT (mkName "XSD.Helpers.Validation")

      mkCon el =
        let elName = fromMaybe "" (XSD.elementName el)
            hsName = toHsName elName
            conName = mkName $ "Root" ++ hsName
        in NormalC conName [(Bang NoSourceUnpackedness NoSourceStrictness, ConT (mkName hsName))]

      dataDec = DataD [] sumTyName [] Nothing
                (map mkCon elements)
                [DerivClause Nothing [ConT (mkName "Show"), ConT (mkName "Eq")]]

      parserName   = mkName "parseRoot"
      rendererName = mkName "renderRoot"

      parseSig = SigD parserName (ArrowT `AppT` xmlElement `AppT` (validTy `AppT` ConT sumTyName))
      parseFun = FunD parserName [Clause [VarP (mkName "el")] (NormalB (parseSumBody elements)) []]

      renderSig = SigD rendererName (ArrowT `AppT` ConT sumTyName `AppT` xmlElement)
      renderFun = FunD rendererName (map mkRenderClause elements)

      inst = mkXsdParseableInstance sumTyName parserName rendererName

  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

parseSumBody :: [XSD.Element] -> Exp
parseSumBody elements =
  let elVar = mkName "el"
      scrutinee = AppE (VarE (mkName "XSD.Helpers.localName")) (VarE elVar)
      mkMatch el =
        let elName = fromMaybe "" (XSD.elementName el)
            xmlName = T.unpack elName
            hsName  = toHsName elName
            conName = mkName $ "Root" ++ hsName
            parserN = mkName $ "parse" ++ hsName
            body = InfixE
              (Just (ConE conName))
              (VarE (mkName "fmap"))
              (Just (AppE (VarE parserN) (VarE elVar)))
        in Match (LitP (StringL xmlName)) (NormalB body) []
      fallback =
        let allNames = map (T.unpack . fromMaybe "" . XSD.elementName) elements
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

mkRenderClause :: XSD.Element -> Clause
mkRenderClause el =
  let elName = fromMaybe "" (XSD.elementName el)
      hsName   = toHsName elName
      conName  = mkName $ "Root" ++ hsName
      rendName = mkName $ "render" ++ hsName
      xName    = mkName "x"
  in Clause [ConP conName [] [VarP xName]] (NormalB (AppE (VarE rendName) (VarE xName))) []

-- =========================================================
--  XSD type mapping
-- =========================================================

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

parseSimpleBody :: FlatElement -> TH.Name -> Exp
parseSimpleBody fe typeName =
  let elVar   = mkName "el"
      checkE  = AppE (AppE (AppE (VarE (mkName "XSD.Helpers.checkElement"))
                                 (LitE (StringL (T.unpack (flatElemXmlName fe)))))
                           (LitE (IntegerL 0)))
                     (VarE elVar)
      body    = AppE (ConE (mkName "XSD.Helpers.Success"))
                     (AppE (ConE typeName) (AppE (VarE (mkName "XSD.Helpers.nodeContentToText")) (VarE elVar)))
  in InfixE (Just checkE) (VarE (mkName "*>")) (Just body)

-- | Build the SeqParser expression for a single child element.
mkSeqExpr :: FlatChild -> Exp
mkSeqExpr child
  | flatChildIsList child && flatChildOptional child && isComplexFlatChild child =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqOptionalListComplex"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName $ "parse" ++ toHsName (flatChildName child)))
  | flatChildIsList child && flatChildOptional child =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqOptionalList"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName (xsdTypeParserName (flatChildType child))))
  | flatChildIsList child && isComplexFlatChild child =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqListComplex"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName $ "parse" ++ toHsName (flatChildName child)))
  | flatChildIsList child =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqList"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName (xsdTypeParserName (flatChildType child))))
  | flatChildOptional child && isComplexFlatChild child =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqOptionalComplex"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName $ "parse" ++ toHsName (flatChildName child)))
  | flatChildOptional child =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqOptional"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName (xsdTypeParserName (flatChildType child))))
  | isComplexFlatChild child =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqRequiredComplex"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName $ "parse" ++ toHsName (flatChildName child)))
  | otherwise =
      AppE (AppE (VarE (mkName "XSD.Helpers.seqRequired"))
                  (LitE (StringL (T.unpack (flatChildXmlName child)))))
            (VarE (mkName (xsdTypeParserName (flatChildType child))))

isComplexFlatChild :: FlatChild -> Bool
isComplexFlatChild child = flatChildComplex child /= Nothing

-- | Build parse body for a complex element.
parseComplexBody :: FlatElement -> TH.Name -> Exp
parseComplexBody fe typeName =
  let elVar = mkName "el"
      parseSeqChildren seqExpr =
        AppE (AppE (AppE (VarE (mkName "XSD.Helpers.parseSequenceChildren"))
                         (LitE (StringL (T.unpack (flatElemXmlName fe)))))
                   (VarE elVar))
             seqExpr

      mkAttrSeqExpr attr =
        let attrNameStr = LitE (StringL (T.unpack (flatAttrName attr)))
            isPlainText = xsdTypeParserName (flatAttrType attr) == "Just"
        in AppE (VarE (mkName "XSD.Helpers.seqLift")) $
           if flatAttrRequired attr
           then if isPlainText
                then AppE (AppE (VarE (mkName "XSD.Helpers.getAttr")) attrNameStr) (VarE elVar)
                else AppE (AppE (AppE (VarE (mkName "XSD.Helpers.getAttrAs")) attrNameStr)
                             (VarE (mkName (xsdTypeParserName (flatAttrType attr)))))
                       (VarE elVar)
           else if isPlainText
                then AppE (AppE (VarE (mkName "XSD.Helpers.getOptionalAttr")) attrNameStr) (VarE elVar)
                else AppE (AppE (AppE (VarE (mkName "XSD.Helpers.getOptionalAttrAs")) attrNameStr)
                             (VarE (mkName (xsdTypeParserName (flatAttrType attr)))))
                       (VarE elVar)

      allExprs = map mkAttrSeqExpr (flatElemAttrs fe) ++ map mkSeqExpr (flatElemChildren fe)

  in if null allExprs
     then parseSeqChildren (AppE (VarE (mkName "pure")) (ConE typeName))
     else case allExprs of
       [] -> parseSeqChildren (AppE (VarE (mkName "pure")) (ConE typeName))
       (firstExpr : restExprs) ->
         let applicativeChain = foldl
               (\acc p -> InfixE (Just acc) (VarE (mkName "<*>")) (Just p))
               (InfixE (Just (ConE typeName)) (VarE (mkName "<$>")) (Just firstExpr))
               restExprs
         in parseSeqChildren applicativeChain

-- =========================================================
--  Render body generation
-- =========================================================

renderSimpleBody :: FlatElement -> Exp
renderSimpleBody fe =
  AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
             (LitE (StringL (T.unpack (flatElemXmlName fe)))))
       (VarE (mkName "c"))

renderComplexBody :: FlatElement -> Exp
renderComplexBody fe =
  let vName = mkName "v"
      attrs = flatElemAttrs fe
      children = flatElemChildren fe
      hasOptional = any flatChildOptional children
      hasList    = any flatChildIsList children
      needsConcat = hasOptional || hasList

      mkRequiredExpr child
        | isComplexFlatChild child =
            let fldName      = mkName $ toChildFieldName fe child
                fieldVal     = AppE (VarE fldName) (VarE vName)
                childRendName = mkName $ "render" ++ toHsName (flatChildName child)
            in AppE (VarE childRendName) fieldVal
        | otherwise =
            let fldName     = mkName $ toChildFieldName fe child
                fieldVal    = AppE (VarE fldName) (VarE vName)
                rendered    = xsdTypeRenderer (flatChildType child) fieldVal
            in AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
                          (LitE (StringL (T.unpack (flatChildXmlName child)))))
                    rendered

      mkChildListExpr child
        | flatChildIsList child =
            let fldName = mkName $ toChildFieldName fe child
                fieldVal = AppE (VarE fldName) (VarE vName)
                mapFn
                  | isComplexFlatChild child =
                      VarE (mkName $ "render" ++ toHsName (flatChildName child))
                  | otherwise =
                      let xName = mkName "x"
                          rendered = xsdTypeRenderer (flatChildType child) (VarE xName)
                          body = AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
                                            (LitE (StringL (T.unpack (flatChildXmlName child)))))
                                      rendered
                      in LamE [VarP xName] body
            in AppE (AppE (VarE (mkName "map")) mapFn) fieldVal
        | flatChildOptional child =
            let fldName = mkName $ toChildFieldName fe child
                fieldVal = AppE (VarE fldName) (VarE vName)
                xName = mkName "x"
                renderX
                  | isComplexFlatChild child =
                      AppE (VarE (mkName $ "render" ++ toHsName (flatChildName child))) (VarE xName)
                  | otherwise =
                      let rendered = xsdTypeRenderer (flatChildType child) (VarE xName)
                      in AppE (AppE (VarE (mkName "XSD.Helpers.textElement"))
                                    (LitE (StringL (T.unpack (flatChildXmlName child)))))
                              rendered
                singletonLam = LamE [VarP xName] (ListE [renderX])
            in AppE (AppE (AppE (VarE (mkName "maybe"))
                                (ListE []))
                          singletonLam)
                    fieldVal
        | otherwise =
            ListE [mkRequiredExpr child]

      childExprs
        | needsConcat =
            AppE (VarE (mkName "concat"))
                 (ListE (map mkChildListExpr children))
        | otherwise =
            ListE (map mkRequiredExpr children)

      mkAttrRenderExpr attr =
        let fldName = mkName $ toFieldName (flatElemName fe) (flatAttrName attr)
            fieldVal = AppE (VarE fldName) (VarE vName)
            attrNameStr = LitE (StringL (T.unpack (flatAttrName attr)))
            renderVal val = xsdTypeRenderer (flatAttrType attr) val
        in if flatAttrRequired attr
           then ListE [AppE (AppE (VarE (mkName "XSD.Helpers.mkAttr")) attrNameStr) (renderVal fieldVal)]
           else let xName = mkName "x"
                    singletonLam = LamE [VarP xName] (ListE [AppE (AppE (VarE (mkName "XSD.Helpers.mkAttr")) attrNameStr) (renderVal (VarE xName))])
                in AppE (AppE (AppE (VarE (mkName "maybe")) (ListE [])) singletonLam) fieldVal

      hasOptionalAttrs = any (not . flatAttrRequired) attrs

      attrListExpr
        | hasOptionalAttrs =
            AppE (VarE (mkName "concat"))
                 (ListE (map mkAttrRenderExpr attrs))
        | otherwise =
            ListE (map (\attr ->
              let fldName = mkName $ toFieldName (flatElemName fe) (flatAttrName attr)
                  fieldVal = AppE (VarE fldName) (VarE vName)
                  attrNameStr = LitE (StringL (T.unpack (flatAttrName attr)))
                  rendered = xsdTypeRenderer (flatAttrType attr) fieldVal
              in AppE (AppE (VarE (mkName "XSD.Helpers.mkAttr")) attrNameStr) rendered
            ) attrs)

  in if null attrs
     then AppE (AppE (VarE (mkName "XSD.Helpers.wrapElement"))
                     (LitE (StringL (T.unpack (flatElemXmlName fe)))))
               childExprs
     else AppE (AppE (AppE (VarE (mkName "XSD.Helpers.wrapElementAttrs"))
                           (LitE (StringL (T.unpack (flatElemXmlName fe)))))
                     attrListExpr)
               childExprs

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

toHsName :: Text -> String
toHsName = T.unpack . capitalize . T.map (\b -> if b == '-' then '_' else b)

toFieldName :: Text -> Text -> String
toFieldName parent child =
  let p = T.map (\b -> if b == '-' then '_' else b) parent
      c = capitalize (T.map (\b -> if b == '-' then '_' else b) child)
      raw = T.append p c
  in T.unpack (lowercaseFirst raw)

toChildFieldName :: FlatElement -> FlatChild -> String
toChildFieldName parent child =
  let base = toFieldName (flatElemName parent) (flatChildName child)
  in if flatChildIsList child then base ++ "s" else base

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
  pure $ T.pack $ header ++ declsStr ++ "\n"

-- | Generate TH declarations from a pre-flattened list of elements and
-- root element names (for the sum type).  Used by Generate1/Generate2.
genFromFlat :: [FlatElement] -> [Text] -> Q [Dec]
genFromFlat allFlat rootNames = do
  perElement <- concat <$> mapM genFlatElement allFlat
  sumDecs <- if length rootNames > 1
             then genSumTypeFromNames rootNames
             else pure []
  pure (perElement ++ sumDecs)

-- | Generate a sum type from a list of root element XML names.
genSumTypeFromNames :: [Text] -> Q [Dec]
genSumTypeFromNames names = do
  let sumTyName  = mkName "Root"
      xmlElement = ConT (mkName "Data.XML.Types.Element")
      validTy    = ConT (mkName "XSD.Helpers.Validation")

      mkCon n =
        let hsName  = toHsName n
            conName = mkName $ "Root" ++ hsName
        in NormalC conName [(Bang NoSourceUnpackedness NoSourceStrictness, ConT (mkName hsName))]

      dataDec = DataD [] sumTyName [] Nothing
                (map mkCon names)
                [DerivClause Nothing [ConT (mkName "Show"), ConT (mkName "Eq")]]

      parserName   = mkName "parseRoot"
      rendererName = mkName "renderRoot"

      mkMatchN n =
        let xmlName  = T.unpack n
            hsName   = toHsName n
            conName  = mkName $ "Root" ++ hsName
            parserN  = mkName $ "parse" ++ hsName
            matchElVar = mkName "el"
            body = InfixE
              (Just (ConE conName))
              (VarE (mkName "fmap"))
              (Just (AppE (VarE parserN) (VarE matchElVar)))
        in Match (LitP (StringL xmlName)) (NormalB body) []

      elVar = mkName "el"
      allNamesStr = map T.unpack names
      fallback =
        let errExpr = AppE (VarE (mkName "XSD.Helpers.vError"))
              (InfixE
                (Just (LitE (StringL ("Expected one of " ++ show allNamesStr ++ " but got <"))))
                (VarE (mkName "++"))
                (Just (InfixE
                  (Just (AppE (VarE (mkName "T.unpack"))
                              (AppE (VarE (mkName "XSD.Helpers.localName")) (VarE elVar))))
                  (VarE (mkName "++"))
                  (Just (LitE (StringL ">"))))))
        in Match WildP (NormalB errExpr) []

      parseSig = SigD parserName (ArrowT `AppT` xmlElement `AppT` (validTy `AppT` ConT sumTyName))
      parseFun = FunD parserName
        [ Clause [VarP elVar]
            (NormalB (CaseE (AppE (VarE (mkName "XSD.Helpers.localName")) (VarE elVar))
                            (map mkMatchN names ++ [fallback])))
            []
        ]

      mkRenderClauseN n =
        let hsName  = toHsName n
            conName = mkName $ "Root" ++ hsName
            rendName = mkName $ "render" ++ hsName
            xName   = mkName "x"
        in Clause [ConP conName [] [VarP xName]] (NormalB (AppE (VarE rendName) (VarE xName))) []

      renderSig = SigD rendererName (ArrowT `AppT` ConT sumTyName `AppT` xmlElement)
      renderFun = FunD rendererName (map mkRenderClauseN names)

      inst = mkXsdParseableInstance sumTyName parserName rendererName

  pure [dataDec, parseSig, parseFun, renderSig, renderFun, inst]

-- | Generate Haskell source from a pre-flattened schema.
-- Used by Generate1/Generate2 instead of going through BootstrapSchema.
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
  pure $ T.pack $ header ++ pprint decls ++ "\n"
