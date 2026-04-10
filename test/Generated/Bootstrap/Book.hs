{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Book where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Book
    = Book {bookTitle :: T.Text, bookPages :: Int, bookPrice :: Double}
    deriving (Show, Eq)
parseBook :: Data.XML.Types.Element -> XSD.Helpers.Validation Book
parseBook el = XSD.Helpers.parseSequenceChildren "book" el (((Book <$> XSD.Helpers.seqRequired "title" Just) <*> XSD.Helpers.seqRequired "pages" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "price" XSD.Helpers.parseXsDouble)
renderBook :: Book -> Data.XML.Types.Element
renderBook v = XSD.Helpers.wrapElement "book" [XSD.Helpers.textElement "title" (bookTitle v),
                                               XSD.Helpers.textElement "pages" (XSD.Helpers.renderXsInt (bookPages v)),
                                               XSD.Helpers.textElement "price" (XSD.Helpers.renderXsDouble (bookPrice v))]
instance XSD.Helpers.XSDParseable Book
    where {parseXML = parseBook; renderXML = renderBook}
