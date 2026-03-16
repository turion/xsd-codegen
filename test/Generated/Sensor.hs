{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Sensor where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Sensor
    = Sensor {sensorSensorName :: T.Text,
              sensorReading :: Int,
              sensorCalibration :: Double,
              sensorOperational :: Bool}
    deriving (Show, Eq)
parseSensor :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Sensor
parseSensor el = XSD.Helpers.checkElement "sensor" 4 el >>= (\cs -> (((Sensor <$> XSD.Helpers.parseChild "sensorName" Just cs 0) <*> XSD.Helpers.parseChild "reading" XSD.Helpers.parseXsInt cs 1) <*> XSD.Helpers.parseChild "calibration" XSD.Helpers.parseXsDouble cs 2) <*> XSD.Helpers.parseChild "operational" XSD.Helpers.parseXsBool cs 3)
renderSensor :: Sensor -> Data.XML.Types.Element
renderSensor v = XSD.Helpers.wrapElement "sensor" [XSD.Helpers.textElement "sensorName" (sensorSensorName v),
                                                   XSD.Helpers.textElement "reading" (XSD.Helpers.renderXsInt (sensorReading v)),
                                                   XSD.Helpers.textElement "calibration" (XSD.Helpers.renderXsDouble (sensorCalibration v)),
                                                   XSD.Helpers.textElement "operational" (XSD.Helpers.renderXsBool (sensorOperational v))]
instance XSD.Helpers.XSDParseable Sensor
    where {parseXML = parseSensor; renderXML = renderSensor}