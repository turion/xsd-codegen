{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Top_level_type where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Item
    = Item {itemId :: (Maybe T.Text),
            itemName :: T.Text,
            itemDescription :: (Maybe T.Text)}
    deriving (Show, Eq)
parseItem :: Data.XML.Types.Element -> XSD.Helpers.Validation Item
parseItem el = XSD.Helpers.parseSequenceChildren "item" el (((Item <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqOptional "description" Just)
renderItem :: Item -> Data.XML.Types.Element
renderItem v = XSD.Helpers.wrapElementAttrs "item" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (itemId v),
                                                            [XSD.Helpers.mkAttr "name" (itemName v)]]) (concat [maybe [] (\x -> [XSD.Helpers.textElement "description" x]) (itemDescription v)])
instance XSD.Helpers.XSDParseable Item
    where {parseXML = parseItem; renderXML = renderItem}
data Container
    = Container {containerItems :: [Item]}
    deriving (Show, Eq)
parseContainer :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Container
parseContainer el = XSD.Helpers.parseSequenceChildren "container" el (Container <$> XSD.Helpers.seqOptionalListComplex "item" parseItem)
renderContainer :: Container -> Data.XML.Types.Element
renderContainer v = XSD.Helpers.wrapElement "container" (concat [map renderItem (containerItems v)])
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
