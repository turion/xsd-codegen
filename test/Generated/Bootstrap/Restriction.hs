{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Restriction where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Address
    = Address {addressStreet :: T.Text, addressCity :: T.Text}
    deriving (Show, Eq)
parseAddress :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Address
parseAddress el = XSD.Helpers.parseSequenceChildren "address" el ((Address <$> XSD.Helpers.seqRequired "street" Just) <*> XSD.Helpers.seqRequired "city" Just)
renderAddress :: Address -> Data.XML.Types.Element
renderAddress v = XSD.Helpers.wrapElement "address" [XSD.Helpers.textElement "street" (addressStreet v),
                                                     XSD.Helpers.textElement "city" (addressCity v)]
instance XSD.Helpers.XSDParseable Address
    where {parseXML = parseAddress; renderXML = renderAddress}
data Person
    = Person {personName :: T.Text, personAddress :: Address}
    deriving (Show, Eq)
parsePerson :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Person
parsePerson el = XSD.Helpers.parseSequenceChildren "person" el ((Person <$> XSD.Helpers.seqRequired "name" Just) <*> XSD.Helpers.seqRequiredComplex "address" parseAddress)
renderPerson :: Person -> Data.XML.Types.Element
renderPerson v = XSD.Helpers.wrapElement "person" [XSD.Helpers.textElement "name" (personName v),
                                                   renderAddress (personAddress v)]
instance XSD.Helpers.XSDParseable Person
    where {parseXML = parsePerson; renderXML = renderPerson}
