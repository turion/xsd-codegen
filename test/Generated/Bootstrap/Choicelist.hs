{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Choicelist where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Container
    = Container {containerApples :: [T.Text],
                 containerBananas :: [T.Text]}
    deriving (Show, Eq)
parseContainer :: Data.XML.Types.Element ->
                  XSD.Helpers.Validation Container
parseContainer el = XSD.Helpers.parseSequenceChildren "container" el ((Container <$> XSD.Helpers.seqOptionalList "apple" Just) <*> XSD.Helpers.seqOptionalList "banana" Just)
renderContainer :: Container -> Data.XML.Types.Element
renderContainer v = XSD.Helpers.wrapElement "container" (concat [map (\x -> XSD.Helpers.textElement "apple" x) (containerApples v),
                                                                 map (\x -> XSD.Helpers.textElement "banana" x) (containerBananas v)])
instance XSD.Helpers.XSDParseable Container
    where {parseXML = parseContainer; renderXML = renderContainer}
