{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Typeref where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Home
    = Home {homeStreet :: T.Text, homeCity :: T.Text}
    deriving (Show, Eq)
parseHome :: Data.XML.Types.Element -> XSD.Helpers.Validation Home
parseHome el = XSD.Helpers.parseSequenceChildren "home" el ((Home <$> XSD.Helpers.seqRequired "street" Just) <*> XSD.Helpers.seqRequired "city" Just)
renderHome :: Home -> Data.XML.Types.Element
renderHome v = XSD.Helpers.wrapElement "home" [XSD.Helpers.textElement "street" (homeStreet v),
                                               XSD.Helpers.textElement "city" (homeCity v)]
instance XSD.Helpers.XSDParseable Home
    where {parseXML = parseHome; renderXML = renderHome}
data Person
    = Person {personName :: T.Text, personHome :: Home}
    deriving (Show, Eq)
parsePerson :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Person
parsePerson el = XSD.Helpers.parseSequenceChildren "person" el ((Person <$> XSD.Helpers.seqRequired "name" Just) <*> XSD.Helpers.seqRequiredComplex "home" parseHome)
renderPerson :: Person -> Data.XML.Types.Element
renderPerson v = XSD.Helpers.wrapElement "person" [XSD.Helpers.textElement "name" (personName v),
                                                   renderHome (personHome v)]
instance XSD.Helpers.XSDParseable Person
    where {parseXML = parsePerson; renderXML = renderPerson}
