{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Measurement where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Measurement
    = Measurement {measurementSensorId :: T.Text,
                   measurementByteVal :: Int,
                   measurementShortVal :: Int,
                   measurementIntVal :: Int,
                   measurementLongVal :: Int}
    deriving (Show, Eq)
parseMeasurement :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Measurement
parseMeasurement el = XSD.Helpers.checkElement "measurement" 5 el >>= (\cs -> ((((Measurement <$> XSD.Helpers.parseChild "sensorId" Just cs 0) <*> XSD.Helpers.parseChild "byteVal" XSD.Helpers.parseXsInt cs 1) <*> XSD.Helpers.parseChild "shortVal" XSD.Helpers.parseXsInt cs 2) <*> XSD.Helpers.parseChild "intVal" XSD.Helpers.parseXsInt cs 3) <*> XSD.Helpers.parseChild "longVal" XSD.Helpers.parseXsInt cs 4)
renderMeasurement :: Measurement -> Data.XML.Types.Element
renderMeasurement v = XSD.Helpers.wrapElement "measurement" [XSD.Helpers.textElement "sensorId" (measurementSensorId v),
                                                             XSD.Helpers.textElement "byteVal" (XSD.Helpers.renderXsInt (measurementByteVal v)),
                                                             XSD.Helpers.textElement "shortVal" (XSD.Helpers.renderXsInt (measurementShortVal v)),
                                                             XSD.Helpers.textElement "intVal" (XSD.Helpers.renderXsInt (measurementIntVal v)),
                                                             XSD.Helpers.textElement "longVal" (XSD.Helpers.renderXsInt (measurementLongVal v))]
instance XSD.Helpers.XSDParseable Measurement
    where {parseXML = parseMeasurement; renderXML = renderMeasurement}