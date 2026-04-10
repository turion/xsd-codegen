{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Generate1.Extension_attrs where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Item
    = Item {itemId :: (Maybe T.Text),
            itemName :: (Maybe T.Text),
            itemCategory :: (Maybe T.Text),
            itemValue :: T.Text}
    deriving (Show, Eq)
parseItem :: Data.XML.Types.Element -> XSD.Helpers.Validation Item
parseItem el = XSD.Helpers.parseSequenceChildren "item" el ((((Item <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "category" el)) <*> XSD.Helpers.seqRequired "value" Just)
renderItem :: Item -> Data.XML.Types.Element
renderItem v = XSD.Helpers.wrapElementAttrs "item" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (itemId v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (itemName v),
                                                            maybe [] (\x -> [XSD.Helpers.mkAttr "category" x]) (itemCategory v)]) [XSD.Helpers.textElement "value" (itemValue v)]
instance XSD.Helpers.XSDParseable Item
    where {parseXML = parseItem; renderXML = renderItem}
