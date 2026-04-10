{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Measurement where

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
parseMeasurement el = XSD.Helpers.parseSequenceChildren "measurement" el (((((Measurement <$> XSD.Helpers.seqRequired "sensorId" Just) <*> XSD.Helpers.seqRequired "byteVal" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "shortVal" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "intVal" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "longVal" XSD.Helpers.parseXsInt)
renderMeasurement :: Measurement -> Data.XML.Types.Element
renderMeasurement v = XSD.Helpers.wrapElement "measurement" [XSD.Helpers.textElement "sensorId" (measurementSensorId v),
                                                             XSD.Helpers.textElement "byteVal" (XSD.Helpers.renderXsInt (measurementByteVal v)),
                                                             XSD.Helpers.textElement "shortVal" (XSD.Helpers.renderXsInt (measurementShortVal v)),
                                                             XSD.Helpers.textElement "intVal" (XSD.Helpers.renderXsInt (measurementIntVal v)),
                                                             XSD.Helpers.textElement "longVal" (XSD.Helpers.renderXsInt (measurementLongVal v))]
instance XSD.Helpers.XSDParseable Measurement
    where {parseXML = parseMeasurement; renderXML = renderMeasurement}
