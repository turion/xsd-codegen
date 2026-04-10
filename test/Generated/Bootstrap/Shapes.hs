{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Shapes where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Circle
    = Circle {circleRadius :: Double, circleColor :: T.Text}
    deriving (Show, Eq)
parseCircle :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Circle
parseCircle el = XSD.Helpers.parseSequenceChildren "circle" el ((Circle <$> XSD.Helpers.seqRequired "radius" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "color" Just)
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
parseRectangle el = XSD.Helpers.parseSequenceChildren "rectangle" el (((Rectangle <$> XSD.Helpers.seqRequired "width" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "height" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "color" Just)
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
parseTriangle el = XSD.Helpers.parseSequenceChildren "triangle" el (((Triangle <$> XSD.Helpers.seqRequired "base" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "height" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "color" Just)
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
