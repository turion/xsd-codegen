{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Vehicles where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Car
    = Car {carMake :: T.Text,
           carModel :: T.Text,
           carYear :: Int,
           carHorsepower :: Int}
    deriving (Show, Eq)
parseCar :: Data.XML.Types.Element -> XSD.Helpers.Validation Car
parseCar el = XSD.Helpers.parseSequenceChildren "car" el ((((Car <$> XSD.Helpers.seqRequired "make" Just) <*> XSD.Helpers.seqRequired "model" Just) <*> XSD.Helpers.seqRequired "year" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "horsepower" XSD.Helpers.parseXsInt)
renderCar :: Car -> Data.XML.Types.Element
renderCar v = XSD.Helpers.wrapElement "car" [XSD.Helpers.textElement "make" (carMake v),
                                             XSD.Helpers.textElement "model" (carModel v),
                                             XSD.Helpers.textElement "year" (XSD.Helpers.renderXsInt (carYear v)),
                                             XSD.Helpers.textElement "horsepower" (XSD.Helpers.renderXsInt (carHorsepower v))]
instance XSD.Helpers.XSDParseable Car
    where {parseXML = parseCar; renderXML = renderCar}
data Bicycle
    = Bicycle {bicycleBrand :: T.Text,
               bicycleGears :: Int,
               bicycleWeight :: Double}
    deriving (Show, Eq)
parseBicycle :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Bicycle
parseBicycle el = XSD.Helpers.parseSequenceChildren "bicycle" el (((Bicycle <$> XSD.Helpers.seqRequired "brand" Just) <*> XSD.Helpers.seqRequired "gears" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "weight" XSD.Helpers.parseXsDouble)
renderBicycle :: Bicycle -> Data.XML.Types.Element
renderBicycle v = XSD.Helpers.wrapElement "bicycle" [XSD.Helpers.textElement "brand" (bicycleBrand v),
                                                     XSD.Helpers.textElement "gears" (XSD.Helpers.renderXsInt (bicycleGears v)),
                                                     XSD.Helpers.textElement "weight" (XSD.Helpers.renderXsDouble (bicycleWeight v))]
instance XSD.Helpers.XSDParseable Bicycle
    where {parseXML = parseBicycle; renderXML = renderBicycle}
data Truck
    = Truck {truckMake :: T.Text,
             truckModel :: T.Text,
             truckYear :: Int,
             truckPayload :: Double,
             truckAxles :: Int}
    deriving (Show, Eq)
parseTruck :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Truck
parseTruck el = XSD.Helpers.parseSequenceChildren "truck" el (((((Truck <$> XSD.Helpers.seqRequired "make" Just) <*> XSD.Helpers.seqRequired "model" Just) <*> XSD.Helpers.seqRequired "year" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "payload" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "axles" XSD.Helpers.parseXsInt)
renderTruck :: Truck -> Data.XML.Types.Element
renderTruck v = XSD.Helpers.wrapElement "truck" [XSD.Helpers.textElement "make" (truckMake v),
                                                 XSD.Helpers.textElement "model" (truckModel v),
                                                 XSD.Helpers.textElement "year" (XSD.Helpers.renderXsInt (truckYear v)),
                                                 XSD.Helpers.textElement "payload" (XSD.Helpers.renderXsDouble (truckPayload v)),
                                                 XSD.Helpers.textElement "axles" (XSD.Helpers.renderXsInt (truckAxles v))]
instance XSD.Helpers.XSDParseable Truck
    where {parseXML = parseTruck; renderXML = renderTruck}
data Root
    = RootCar Car
    | RootBicycle Bicycle
    | RootTruck Truck
    deriving (Show, Eq)
parseRoot :: Data.XML.Types.Element -> XSD.Helpers.Validation Root
parseRoot el = case XSD.Helpers.localName el of
               {"car" -> RootCar `fmap` parseCar el;
                "bicycle" -> RootBicycle `fmap` parseBicycle el;
                "truck" -> RootTruck `fmap` parseTruck el;
                _ -> XSD.Helpers.vError ("Expected one of [\"car\",\"bicycle\",\"truck\"] but got <" ++ (T.unpack (XSD.Helpers.localName el) ++ ">"))}
renderRoot :: Root -> Data.XML.Types.Element
renderRoot (RootCar x) = renderCar x
renderRoot (RootBicycle x) = renderBicycle x
renderRoot (RootTruck x) = renderTruck x
instance XSD.Helpers.XSDParseable Root
    where {parseXML = parseRoot; renderXML = renderRoot}
