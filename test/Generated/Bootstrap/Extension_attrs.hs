{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Extension_attrs where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Item
    = Item {itemId :: (Maybe T.Text),
            itemName :: T.Text,
            itemDescription :: (Maybe T.Text),
            itemValue :: T.Text}
    deriving (Show, Eq)
parseItem :: Data.XML.Types.Element -> XSD.Helpers.Validation Item
parseItem el = XSD.Helpers.parseSequenceChildren "item" el ((((Item <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "name" el)) <*> XSD.Helpers.seqOptional "description" Just) <*> XSD.Helpers.seqRequired "value" Just)
renderItem :: Item -> Data.XML.Types.Element
renderItem v = XSD.Helpers.wrapElementAttrs "item" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (itemId v),
                                                            [XSD.Helpers.mkAttr "name" (itemName v)]]) (concat [maybe [] (\x -> [XSD.Helpers.textElement "description" x]) (itemDescription v),
                                                                                                                [XSD.Helpers.textElement "value" (itemValue v)]])
instance XSD.Helpers.XSDParseable Item
    where {parseXML = parseItem; renderXML = renderItem}
