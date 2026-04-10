{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Coordinates where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Coordinates
    = Coordinates {coordinatesLatitude :: Double,
                   coordinatesLongitude :: Double,
                   coordinatesLabel :: T.Text}
    deriving (Show, Eq)
parseCoordinates :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Coordinates
parseCoordinates el = XSD.Helpers.parseSequenceChildren "coordinates" el (((Coordinates <$> XSD.Helpers.seqRequired "latitude" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "longitude" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "label" Just)
renderCoordinates :: Coordinates -> Data.XML.Types.Element
renderCoordinates v = XSD.Helpers.wrapElement "coordinates" [XSD.Helpers.textElement "latitude" (XSD.Helpers.renderXsDouble (coordinatesLatitude v)),
                                                             XSD.Helpers.textElement "longitude" (XSD.Helpers.renderXsDouble (coordinatesLongitude v)),
                                                             XSD.Helpers.textElement "label" (coordinatesLabel v)]
instance XSD.Helpers.XSDParseable Coordinates
    where {parseXML = parseCoordinates; renderXML = renderCoordinates}
