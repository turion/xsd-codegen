{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Product where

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
parseProduct el = XSD.Helpers.parseSequenceChildren "product" el ((((Product <$> XSD.Helpers.seqRequired "name" Just) <*> XSD.Helpers.seqRequired "quantity" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "weight" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "inStock" XSD.Helpers.parseXsBool)
renderProduct :: Product -> Data.XML.Types.Element
renderProduct v = XSD.Helpers.wrapElement "product" [XSD.Helpers.textElement "name" (productName v),
                                                     XSD.Helpers.textElement "quantity" (XSD.Helpers.renderXsInt (productQuantity v)),
                                                     XSD.Helpers.textElement "weight" (XSD.Helpers.renderXsDouble (productWeight v)),
                                                     XSD.Helpers.textElement "inStock" (XSD.Helpers.renderXsBool (productInStock v))]
instance XSD.Helpers.XSDParseable Product
    where {parseXML = parseProduct; renderXML = renderProduct}
