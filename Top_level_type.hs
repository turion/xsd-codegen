{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Top_level_type where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Item = Item {} deriving (Show, Eq)
parseItem :: Data.XML.Types.Element -> XSD.Helpers.Validation Item
parseItem el = XSD.Helpers.parseSequenceChildren "item" el (pure Item)
renderItem :: Item -> Data.XML.Types.Element
renderItem _v = XSD.Helpers.wrapElement "item" []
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
