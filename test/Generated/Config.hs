{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Config where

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
parseConfig el = XSD.Helpers.checkElement "config" 4 el >>= (\cs -> (((Config <$> XSD.Helpers.parseChild "appName" Just cs 0) <*> XSD.Helpers.parseChild "debugMode" XSD.Helpers.parseXsBool cs 1) <*> XSD.Helpers.parseChild "version" Just cs 2) <*> XSD.Helpers.parseChild "timeout" XSD.Helpers.parseXsDouble cs 3)
renderConfig :: Config -> Data.XML.Types.Element
renderConfig v = XSD.Helpers.wrapElement "config" [XSD.Helpers.textElement "appName" (configAppName v),
                                                   XSD.Helpers.textElement "debugMode" (XSD.Helpers.renderXsBool (configDebugMode v)),
                                                   XSD.Helpers.textElement "version" (configVersion v),
                                                   XSD.Helpers.textElement "timeout" (XSD.Helpers.renderXsDouble (configTimeout v))]
instance XSD.Helpers.XSDParseable Config
    where {parseXML = parseConfig; renderXML = renderConfig}