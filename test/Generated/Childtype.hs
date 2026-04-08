{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Childtype where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data MyBase
    = MyBase {myBaseName :: (Maybe T.Text),
              myBaseField1 :: T.Text,
              myBaseField2 :: T.Text}
    deriving (Show, Eq)
parseMyBase :: Data.XML.Types.Element ->
               XSD.Helpers.Validation MyBase
parseMyBase el = XSD.Helpers.parseSequenceChildren "myBase" el (((MyBase <$> XSD.Helpers.seqLift (XSD.Helpers.getOptionalAttr "name" el)) <*> XSD.Helpers.seqRequired "field1" Just) <*> XSD.Helpers.seqRequired "field2" Just)
renderMyBase :: MyBase -> Data.XML.Types.Element
renderMyBase v = XSD.Helpers.wrapElementAttrs "myBase" (concat [maybe [] (\x -> [XSD.Helpers.mkAttr "name" x]) (myBaseName v)]) [XSD.Helpers.textElement "field1" (myBaseField1 v),
                                                                                                                                 XSD.Helpers.textElement "field2" (myBaseField2 v)]
instance XSD.Helpers.XSDParseable MyBase
    where {parseXML = parseMyBase; renderXML = renderMyBase}
data Wrapper
    = Wrapper {wrapperMyBase :: MyBase}
    deriving (Show, Eq)
parseWrapper :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Wrapper
parseWrapper el = XSD.Helpers.parseSequenceChildren "wrapper" el (Wrapper <$> XSD.Helpers.seqRequiredComplex "myBase" parseMyBase)
renderWrapper :: Wrapper -> Data.XML.Types.Element
renderWrapper v = XSD.Helpers.wrapElement "wrapper" [renderMyBase (wrapperMyBase v)]
instance XSD.Helpers.XSDParseable Wrapper
    where {parseXML = parseWrapper; renderXML = renderWrapper}
