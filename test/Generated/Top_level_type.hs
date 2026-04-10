{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Top_level_type where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Item
    = Item {itemId :: (Maybe T.Text),
            itemName :: (Maybe T.Text),
            itemRef :: (Maybe T.Text),
            itemScope :: (Maybe T.Text),
            itemMinCount :: (Maybe T.Text),
            itemMaxCount :: (Maybe T.Text),
            itemDescription :: T.Text}
    deriving (Show, Eq)
parseItem :: Data.XML.Types.Element -> XSD.Helpers.Validation Item
parseItem el = XSD.Helpers.parseSequenceChildren "item" el (((((((Item <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "scope" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "minCount" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "maxCount" el)) <*> XSD.Helpers.seqRequired "description" Just)
renderItem :: Item -> Data.XML.Types.Element
renderItem v = XSD.Helpers.wrapElementAttrs "item" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (itemId v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (itemName v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (itemRef v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "scope" x]) (itemScope v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "minCount" x]) (itemMinCount v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "maxCount" x]) (itemMaxCount v)]) [XSD.Helpers.textElement "description" (itemDescription v)]
instance XSD.Helpers.XSDParseable Item
    where {parseXML = parseItem; renderXML = renderItem}
data Container = Container {} deriving (Show, Eq)
parseContainer :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Container
parseContainer el = XSD.Helpers.parseSequenceChildren "container" el (pure Container)
renderContainer :: Container -> Data.XML.Types.Element
renderContainer _v = XSD.Helpers.wrapElement "container" []
instance XSD.Helpers.XSDParseable Container
    where {parseXML = parseContainer; renderXML = renderContainer}
data Root
    = RootItem Item
    | RootContainer Container
    deriving (Show, Eq)
parseRoot :: Data.XML.Types.Element -> XSD.Helpers.Validation Root
parseRoot el = case XSD.Helpers.localName el of
               {"item" -> RootItem `fmap` parseItem el;
                "container" -> RootContainer `fmap` parseContainer el;
                _ -> XSD.Helpers.vError ("Expected one of [\"item\",\"container\"] but got <" ++ (T.unpack (XSD.Helpers.localName el) ++ ">"))}
renderRoot :: Root -> Data.XML.Types.Element
renderRoot (RootItem x) = renderItem x
renderRoot (RootContainer x) = renderContainer x
instance XSD.Helpers.XSDParseable Root
    where {parseXML = parseRoot; renderXML = renderRoot}
