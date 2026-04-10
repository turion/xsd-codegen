{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Energy where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

newtype GEG_Energieausweis
    = GEG_Energieausweis {_content :: T.Text}
    deriving (Show, Eq)
parseGEG_Energieausweis :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation GEG_Energieausweis
parseGEG_Energieausweis el = XSD.Helpers.checkElement "GEG-Energieausweis" 0 el *> XSD.Helpers.Success (GEG_Energieausweis (XSD.Helpers.nodeContentToText el))
renderGEG_Energieausweis :: GEG_Energieausweis ->
                            Data.XML.Types.Element
renderGEG_Energieausweis (GEG_Energieausweis c) = XSD.Helpers.textElement "GEG-Energieausweis" c
instance XSD.Helpers.XSDParseable GEG_Energieausweis
    where {parseXML = parseGEG_Energieausweis;
           renderXML = renderGEG_Energieausweis}
