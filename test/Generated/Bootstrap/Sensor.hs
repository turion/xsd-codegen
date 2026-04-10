{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Sensor where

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
parseSensor el = XSD.Helpers.parseSequenceChildren "sensor" el ((((Sensor <$> XSD.Helpers.seqRequired "sensorName" Just) <*> XSD.Helpers.seqRequired "reading" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "calibration" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "operational" XSD.Helpers.parseXsBool)
renderSensor :: Sensor -> Data.XML.Types.Element
renderSensor v = XSD.Helpers.wrapElement "sensor" [XSD.Helpers.textElement "sensorName" (sensorSensorName v),
                                                   XSD.Helpers.textElement "reading" (XSD.Helpers.renderXsInt (sensorReading v)),
                                                   XSD.Helpers.textElement "calibration" (XSD.Helpers.renderXsDouble (sensorCalibration v)),
                                                   XSD.Helpers.textElement "operational" (XSD.Helpers.renderXsBool (sensorOperational v))]
instance XSD.Helpers.XSDParseable Sensor
    where {parseXML = parseSensor; renderXML = renderSensor}
