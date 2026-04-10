{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Address where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Address
    = Address {addressStreet :: T.Text,
               addressCity :: T.Text,
               addressState :: T.Text,
               addressZip :: T.Text,
               addressCountry :: T.Text}
    deriving (Show, Eq)
parseAddress :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Address
parseAddress el = XSD.Helpers.parseSequenceChildren "address" el (((((Address <$> XSD.Helpers.seqRequired "street" Just) <*> XSD.Helpers.seqRequired "city" Just) <*> XSD.Helpers.seqRequired "state" Just) <*> XSD.Helpers.seqRequired "zip" Just) <*> XSD.Helpers.seqRequired "country" Just)
renderAddress :: Address -> Data.XML.Types.Element
renderAddress v = XSD.Helpers.wrapElement "address" [XSD.Helpers.textElement "street" (addressStreet v),
                                                     XSD.Helpers.textElement "city" (addressCity v),
                                                     XSD.Helpers.textElement "state" (addressState v),
                                                     XSD.Helpers.textElement "zip" (addressZip v),
                                                     XSD.Helpers.textElement "country" (addressCountry v)]
instance XSD.Helpers.XSDParseable Address
    where {parseXML = parseAddress; renderXML = renderAddress}
