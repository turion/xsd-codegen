{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Product where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Product
    = Product {productName :: T.Text,
               productQuantity :: Int,
               productWeight :: Double,
               productInStock :: Bool}
    deriving (Show, Eq)
parseProduct :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Product
parseProduct el = XSD.Helpers.checkElement "product" 4 el >>= (\cs -> (((Product <$> XSD.Helpers.parseChild "name" Just cs 0) <*> XSD.Helpers.parseChild "quantity" XSD.Helpers.parseXsInt cs 1) <*> XSD.Helpers.parseChild "weight" XSD.Helpers.parseXsDouble cs 2) <*> XSD.Helpers.parseChild "inStock" XSD.Helpers.parseXsBool cs 3)
renderProduct :: Product -> Data.XML.Types.Element
renderProduct v = XSD.Helpers.wrapElement "product" [XSD.Helpers.textElement "name" (productName v),
                                                     XSD.Helpers.textElement "quantity" (XSD.Helpers.renderXsInt (productQuantity v)),
                                                     XSD.Helpers.textElement "weight" (XSD.Helpers.renderXsDouble (productWeight v)),
                                                     XSD.Helpers.textElement "inStock" (XSD.Helpers.renderXsBool (productInStock v))]
instance XSD.Helpers.XSDParseable Product
    where {parseXML = parseProduct; renderXML = renderProduct}