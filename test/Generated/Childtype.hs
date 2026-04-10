{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Childtype where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data MyBase = MyBase {} deriving (Show, Eq)
parseMyBase :: Data.XML.Types.Element ->
               XSD.Helpers.Validation MyBase
parseMyBase el = XSD.Helpers.parseSequenceChildren "myBase" el (pure MyBase)
renderMyBase :: MyBase -> Data.XML.Types.Element
renderMyBase _v = XSD.Helpers.wrapElement "myBase" []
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
