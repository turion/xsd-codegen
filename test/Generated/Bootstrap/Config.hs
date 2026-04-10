{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Config where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Config
    = Config {configAppName :: T.Text,
              configDebugMode :: Bool,
              configVersion :: T.Text,
              configTimeout :: Double}
    deriving (Show, Eq)
parseConfig :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Config
parseConfig el = XSD.Helpers.parseSequenceChildren "config" el ((((Config <$> XSD.Helpers.seqRequired "appName" Just) <*> XSD.Helpers.seqRequired "debugMode" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "version" Just) <*> XSD.Helpers.seqRequired "timeout" XSD.Helpers.parseXsDouble)
renderConfig :: Config -> Data.XML.Types.Element
renderConfig v = XSD.Helpers.wrapElement "config" [XSD.Helpers.textElement "appName" (configAppName v),
                                                   XSD.Helpers.textElement "debugMode" (XSD.Helpers.renderXsBool (configDebugMode v)),
                                                   XSD.Helpers.textElement "version" (configVersion v),
                                                   XSD.Helpers.textElement "timeout" (XSD.Helpers.renderXsDouble (configTimeout v))]
instance XSD.Helpers.XSDParseable Config
    where {parseXML = parseConfig; renderXML = renderConfig}
