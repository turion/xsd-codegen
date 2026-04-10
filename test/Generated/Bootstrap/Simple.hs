{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Simple where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Person
    = Person {personName :: T.Text, personAge :: Int}
    deriving (Show, Eq)
parsePerson :: Data.XML.Types.Element ->
               XSD.Helpers.Validation Person
parsePerson el = XSD.Helpers.parseSequenceChildren "person" el ((Person <$> XSD.Helpers.seqRequired "name" Just) <*> XSD.Helpers.seqRequired "age" XSD.Helpers.parseXsInt)
renderPerson :: Person -> Data.XML.Types.Element
renderPerson v = XSD.Helpers.wrapElement "person" [XSD.Helpers.textElement "name" (personName v),
                                                   XSD.Helpers.textElement "age" (XSD.Helpers.renderXsInt (personAge v))]
instance XSD.Helpers.XSDParseable Person
    where {parseXML = parsePerson; renderXML = renderPerson}
