{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Coordinates where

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
parseCoordinates el = XSD.Helpers.checkElement "coordinates" 3 el >>= (\cs -> ((Coordinates <$> XSD.Helpers.parseChild "latitude" XSD.Helpers.parseXsDouble cs 0) <*> XSD.Helpers.parseChild "longitude" XSD.Helpers.parseXsDouble cs 1) <*> XSD.Helpers.parseChild "label" Just cs 2)
renderCoordinates :: Coordinates -> Data.XML.Types.Element
renderCoordinates v = XSD.Helpers.wrapElement "coordinates" [XSD.Helpers.textElement "latitude" (XSD.Helpers.renderXsDouble (coordinatesLatitude v)),
                                                             XSD.Helpers.textElement "longitude" (XSD.Helpers.renderXsDouble (coordinatesLongitude v)),
                                                             XSD.Helpers.textElement "label" (coordinatesLabel v)]
instance XSD.Helpers.XSDParseable Coordinates
    where {parseXML = parseCoordinates; renderXML = renderCoordinates}