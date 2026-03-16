{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Book where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Book
    = Book {bookTitle :: T.Text, bookPages :: Int, bookPrice :: Double}
    deriving (Show, Eq)
parseBook :: Data.XML.Types.Element -> XSD.Helpers.Validation Book
parseBook el = XSD.Helpers.checkElement "book" 3 el >>= (\cs -> ((Book <$> XSD.Helpers.parseChild "title" Just cs 0) <*> XSD.Helpers.parseChild "pages" XSD.Helpers.parseXsInt cs 1) <*> XSD.Helpers.parseChild "price" XSD.Helpers.parseXsDouble cs 2)
renderBook :: Book -> Data.XML.Types.Element
renderBook v = XSD.Helpers.wrapElement "book" [XSD.Helpers.textElement "title" (bookTitle v),
                                               XSD.Helpers.textElement "pages" (XSD.Helpers.renderXsInt (bookPages v)),
                                               XSD.Helpers.textElement "price" (XSD.Helpers.renderXsDouble (bookPrice v))]
instance XSD.Helpers.XSDParseable Book
    where {parseXML = parseBook; renderXML = renderBook}