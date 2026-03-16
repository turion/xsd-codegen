{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Address where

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
parseAddress el = XSD.Helpers.checkElement "address" 5 el >>= (\cs -> ((((Address <$> XSD.Helpers.parseChild "street" Just cs 0) <*> XSD.Helpers.parseChild "city" Just cs 1) <*> XSD.Helpers.parseChild "state" Just cs 2) <*> XSD.Helpers.parseChild "zip" Just cs 3) <*> XSD.Helpers.parseChild "country" Just cs 4)
renderAddress :: Address -> Data.XML.Types.Element
renderAddress v = XSD.Helpers.wrapElement "address" [XSD.Helpers.textElement "street" (addressStreet v),
                                                     XSD.Helpers.textElement "city" (addressCity v),
                                                     XSD.Helpers.textElement "state" (addressState v),
                                                     XSD.Helpers.textElement "zip" (addressZip v),
                                                     XSD.Helpers.textElement "country" (addressCountry v)]
instance XSD.Helpers.XSDParseable Address
    where {parseXML = parseAddress; renderXML = renderAddress}