{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Employee where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Employee
    = Employee {employeeFirstName :: T.Text,
                employeeLastName :: T.Text,
                employeeAge :: Int,
                employeeActive :: Bool}
    deriving (Show, Eq)
parseEmployee :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Employee
parseEmployee el = XSD.Helpers.parseSequenceChildren "employee" el ((((Employee <$> XSD.Helpers.seqRequired "firstName" Just) <*> XSD.Helpers.seqRequired "lastName" Just) <*> XSD.Helpers.seqRequired "age" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "active" XSD.Helpers.parseXsBool)
renderEmployee :: Employee -> Data.XML.Types.Element
renderEmployee v = XSD.Helpers.wrapElement "employee" [XSD.Helpers.textElement "firstName" (employeeFirstName v),
                                                       XSD.Helpers.textElement "lastName" (employeeLastName v),
                                                       XSD.Helpers.textElement "age" (XSD.Helpers.renderXsInt (employeeAge v)),
                                                       XSD.Helpers.textElement "active" (XSD.Helpers.renderXsBool (employeeActive v))]
instance XSD.Helpers.XSDParseable Employee
    where {parseXML = parseEmployee; renderXML = renderEmployee}
