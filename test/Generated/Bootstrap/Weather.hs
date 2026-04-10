{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Weather where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Weather
    = Weather {weatherCity :: T.Text,
               weatherTemperature :: Double,
               weatherHumidity :: Double,
               weatherRaining :: Bool}
    deriving (Show, Eq)
parseWeather :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Weather
parseWeather el = XSD.Helpers.parseSequenceChildren "weather" el ((((Weather <$> XSD.Helpers.seqRequired "city" Just) <*> XSD.Helpers.seqRequired "temperature" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "humidity" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "raining" XSD.Helpers.parseXsBool)
renderWeather :: Weather -> Data.XML.Types.Element
renderWeather v = XSD.Helpers.wrapElement "weather" [XSD.Helpers.textElement "city" (weatherCity v),
                                                     XSD.Helpers.textElement "temperature" (XSD.Helpers.renderXsDouble (weatherTemperature v)),
                                                     XSD.Helpers.textElement "humidity" (XSD.Helpers.renderXsDouble (weatherHumidity v)),
                                                     XSD.Helpers.textElement "raining" (XSD.Helpers.renderXsBool (weatherRaining v))]
instance XSD.Helpers.XSDParseable Weather
    where {parseXML = parseWeather; renderXML = renderWeather}
