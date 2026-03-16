{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Employee where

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
parseEmployee el = XSD.Helpers.checkElement "employee" 4 el >>= (\cs -> (((Employee <$> XSD.Helpers.parseChild "firstName" Just cs 0) <*> XSD.Helpers.parseChild "lastName" Just cs 1) <*> XSD.Helpers.parseChild "age" XSD.Helpers.parseXsInt cs 2) <*> XSD.Helpers.parseChild "active" XSD.Helpers.parseXsBool cs 3)
renderEmployee :: Employee -> Data.XML.Types.Element
renderEmployee v = XSD.Helpers.wrapElement "employee" [XSD.Helpers.textElement "firstName" (employeeFirstName v),
                                                       XSD.Helpers.textElement "lastName" (employeeLastName v),
                                                       XSD.Helpers.textElement "age" (XSD.Helpers.renderXsInt (employeeAge v)),
                                                       XSD.Helpers.textElement "active" (XSD.Helpers.renderXsBool (employeeActive v))]
instance XSD.Helpers.XSDParseable Employee
    where {parseXML = parseEmployee; renderXML = renderEmployee}