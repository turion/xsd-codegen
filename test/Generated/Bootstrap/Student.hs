{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Student where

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
parseStudent el = XSD.Helpers.parseSequenceChildren "student" el ((((Student <$> XSD.Helpers.seqRequired "name" Just) <*> XSD.Helpers.seqRequired "studentId" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "gpa" XSD.Helpers.parseXsDouble) <*> XSD.Helpers.seqRequired "enrolled" XSD.Helpers.parseXsBool)
renderStudent :: Student -> Data.XML.Types.Element
renderStudent v = XSD.Helpers.wrapElement "student" [XSD.Helpers.textElement "name" (studentName v),
                                                     XSD.Helpers.textElement "studentId" (XSD.Helpers.renderXsInt (studentStudentId v)),
                                                     XSD.Helpers.textElement "gpa" (XSD.Helpers.renderXsDouble (studentGpa v)),
                                                     XSD.Helpers.textElement "enrolled" (XSD.Helpers.renderXsBool (studentEnrolled v))]
instance XSD.Helpers.XSDParseable Student
    where {parseXML = parseStudent; renderXML = renderStudent}
