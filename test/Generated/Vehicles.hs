{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Vehicles where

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
parseCar el = XSD.Helpers.checkElement "car" 4 el >>= (\cs -> (((Car <$> XSD.Helpers.parseChild "make" Just cs 0) <*> XSD.Helpers.parseChild "model" Just cs 1) <*> XSD.Helpers.parseChild "year" XSD.Helpers.parseXsInt cs 2) <*> XSD.Helpers.parseChild "horsepower" XSD.Helpers.parseXsInt cs 3)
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
parseBicycle el = XSD.Helpers.checkElement "bicycle" 3 el >>= (\cs -> ((Bicycle <$> XSD.Helpers.parseChild "brand" Just cs 0) <*> XSD.Helpers.parseChild "gears" XSD.Helpers.parseXsInt cs 1) <*> XSD.Helpers.parseChild "weight" XSD.Helpers.parseXsDouble cs 2)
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
parseTruck el = XSD.Helpers.checkElement "truck" 5 el >>= (\cs -> ((((Truck <$> XSD.Helpers.parseChild "make" Just cs 0) <*> XSD.Helpers.parseChild "model" Just cs 1) <*> XSD.Helpers.parseChild "year" XSD.Helpers.parseXsInt cs 2) <*> XSD.Helpers.parseChild "payload" XSD.Helpers.parseXsDouble cs 3) <*> XSD.Helpers.parseChild "axles" XSD.Helpers.parseXsInt cs 4)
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