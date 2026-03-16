{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Student where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Student
    = Student {studentName :: T.Text,
               studentStudentId :: Int,
               studentGpa :: Double,
               studentEnrolled :: Bool}
    deriving (Show, Eq)
parseStudent :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Student
parseStudent el = XSD.Helpers.checkElement "student" 4 el >>= (\cs -> (((Student <$> XSD.Helpers.parseChild "name" Just cs 0) <*> XSD.Helpers.parseChild "studentId" XSD.Helpers.parseXsInt cs 1) <*> XSD.Helpers.parseChild "gpa" XSD.Helpers.parseXsDouble cs 2) <*> XSD.Helpers.parseChild "enrolled" XSD.Helpers.parseXsBool cs 3)
renderStudent :: Student -> Data.XML.Types.Element
renderStudent v = XSD.Helpers.wrapElement "student" [XSD.Helpers.textElement "name" (studentName v),
                                                     XSD.Helpers.textElement "studentId" (XSD.Helpers.renderXsInt (studentStudentId v)),
                                                     XSD.Helpers.textElement "gpa" (XSD.Helpers.renderXsDouble (studentGpa v)),
                                                     XSD.Helpers.textElement "enrolled" (XSD.Helpers.renderXsBool (studentEnrolled v))]
instance XSD.Helpers.XSDParseable Student
    where {parseXML = parseStudent; renderXML = renderStudent}