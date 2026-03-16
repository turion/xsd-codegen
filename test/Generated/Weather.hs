{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Weather where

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
parseWeather el = XSD.Helpers.checkElement "weather" 4 el >>= (\cs -> (((Weather <$> XSD.Helpers.parseChild "city" Just cs 0) <*> XSD.Helpers.parseChild "temperature" XSD.Helpers.parseXsDouble cs 1) <*> XSD.Helpers.parseChild "humidity" XSD.Helpers.parseXsDouble cs 2) <*> XSD.Helpers.parseChild "raining" XSD.Helpers.parseXsBool cs 3)
renderWeather :: Weather -> Data.XML.Types.Element
renderWeather v = XSD.Helpers.wrapElement "weather" [XSD.Helpers.textElement "city" (weatherCity v),
                                                     XSD.Helpers.textElement "temperature" (XSD.Helpers.renderXsDouble (weatherTemperature v)),
                                                     XSD.Helpers.textElement "humidity" (XSD.Helpers.renderXsDouble (weatherHumidity v)),
                                                     XSD.Helpers.textElement "raining" (XSD.Helpers.renderXsBool (weatherRaining v))]
instance XSD.Helpers.XSDParseable Weather
    where {parseXML = parseWeather; renderXML = renderWeather}