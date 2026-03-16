{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Shapes where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Circle
    = Circle {circleRadius :: Double, circleColor :: T.Text}
    deriving (Show, Eq)
parseCircle :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Circle
parseCircle el = XSD.Helpers.checkElement "circle" 2 el >>= (\cs -> (Circle <$> XSD.Helpers.parseChild "radius" XSD.Helpers.parseXsDouble cs 0) <*> XSD.Helpers.parseChild "color" Just cs 1)
renderCircle :: Circle -> Data.XML.Types.Element
renderCircle v = XSD.Helpers.wrapElement "circle" [XSD.Helpers.textElement "radius" (XSD.Helpers.renderXsDouble (circleRadius v)),
                                                   XSD.Helpers.textElement "color" (circleColor v)]
instance XSD.Helpers.XSDParseable Circle
    where {parseXML = parseCircle; renderXML = renderCircle}
data Rectangle
    = Rectangle {rectangleWidth :: Double,
                 rectangleHeight :: Double,
                 rectangleColor :: T.Text}
    deriving (Show, Eq)
parseRectangle :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Rectangle
parseRectangle el = XSD.Helpers.checkElement "rectangle" 3 el >>= (\cs -> ((Rectangle <$> XSD.Helpers.parseChild "width" XSD.Helpers.parseXsDouble cs 0) <*> XSD.Helpers.parseChild "height" XSD.Helpers.parseXsDouble cs 1) <*> XSD.Helpers.parseChild "color" Just cs 2)
renderRectangle :: Rectangle -> Data.XML.Types.Element
renderRectangle v = XSD.Helpers.wrapElement "rectangle" [XSD.Helpers.textElement "width" (XSD.Helpers.renderXsDouble (rectangleWidth v)),
                                                         XSD.Helpers.textElement "height" (XSD.Helpers.renderXsDouble (rectangleHeight v)),
                                                         XSD.Helpers.textElement "color" (rectangleColor v)]
instance XSD.Helpers.XSDParseable Rectangle
    where {parseXML = parseRectangle; renderXML = renderRectangle}
data Triangle
    = Triangle {triangleBase :: Double,
                triangleHeight :: Double,
                triangleColor :: T.Text}
    deriving (Show, Eq)
parseTriangle :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Triangle
parseTriangle el = XSD.Helpers.checkElement "triangle" 3 el >>= (\cs -> ((Triangle <$> XSD.Helpers.parseChild "base" XSD.Helpers.parseXsDouble cs 0) <*> XSD.Helpers.parseChild "height" XSD.Helpers.parseXsDouble cs 1) <*> XSD.Helpers.parseChild "color" Just cs 2)
renderTriangle :: Triangle -> Data.XML.Types.Element
renderTriangle v = XSD.Helpers.wrapElement "triangle" [XSD.Helpers.textElement "base" (XSD.Helpers.renderXsDouble (triangleBase v)),
                                                       XSD.Helpers.textElement "height" (XSD.Helpers.renderXsDouble (triangleHeight v)),
                                                       XSD.Helpers.textElement "color" (triangleColor v)]
instance XSD.Helpers.XSDParseable Triangle
    where {parseXML = parseTriangle; renderXML = renderTriangle}
data Root
    = RootCircle Circle
    | RootRectangle Rectangle
    | RootTriangle Triangle
    deriving (Show, Eq)
parseRoot :: Data.XML.Types.Element -> XSD.Helpers.Validation Root
parseRoot el = case XSD.Helpers.localName el of
               {"circle" -> RootCircle `fmap` parseCircle el;
                "rectangle" -> RootRectangle `fmap` parseRectangle el;
                "triangle" -> RootTriangle `fmap` parseTriangle el;
                _ -> XSD.Helpers.vError ("Expected one of [\"circle\",\"rectangle\",\"triangle\"] but got <" ++ (T.unpack (XSD.Helpers.localName el) ++ ">"))}
renderRoot :: Root -> Data.XML.Types.Element
renderRoot (RootCircle x) = renderCircle x
renderRoot (RootRectangle x) = renderRectangle x
renderRoot (RootTriangle x) = renderTriangle x
instance XSD.Helpers.XSDParseable Root
    where {parseXML = parseRoot; renderXML = renderRoot}