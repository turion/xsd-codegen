{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Ext_restrict where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Widget
    = Widget {widgetId :: (Maybe T.Text),
              widgetRef :: (Maybe T.Text),
              widgetCategory :: (Maybe T.Text),
              widgetName :: (Maybe T.Text),
              widgetNote :: (Maybe T.Text),
              widgetValue :: T.Text}
    deriving (Show, Eq)
parseWidget :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Widget
parseWidget el = XSD.Helpers.parseSequenceChildren "widget" el ((((((Widget <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "id" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "ref" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "category" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqOptional "note" Just) <*> XSD.Helpers.seqRequired "value" Just)
renderWidget :: Widget -> Data.XML.Types.Element
renderWidget v = XSD.Helpers.wrapElementAttrs "widget" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "id" x]) (widgetId v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "ref" x]) (widgetRef v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "category" x]) (widgetCategory v),
                                                                maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (widgetName v)]) (concat [maybe [] (\x -> [XSD.Helpers.textElement "note" x]) (widgetNote v),
                                                                                                                                         [XSD.Helpers.textElement "value" (widgetValue v)]])
instance XSD.Helpers.XSDParseable Widget
    where {parseXML = parseWidget; renderXML = renderWidget}
