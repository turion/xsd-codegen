{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Library where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Book
    = Book {bookTitle :: T.Text,
            bookAuthor :: T.Text,
            bookIsbn :: T.Text,
            bookPages :: Int}
    deriving (Show, Eq)
parseBook :: Data.XML.Types.Element -> XSD.Helpers.Validation Book
parseBook el = XSD.Helpers.parseSequenceChildren "book" el ((((Book <$> XSD.Helpers.seqRequired "title" Just) <*> XSD.Helpers.seqRequired "author" Just) <*> XSD.Helpers.seqRequired "isbn" Just) <*> XSD.Helpers.seqRequired "pages" XSD.Helpers.parseXsInt)
renderBook :: Book -> Data.XML.Types.Element
renderBook v = XSD.Helpers.wrapElement "book" [XSD.Helpers.textElement "title" (bookTitle v),
                                               XSD.Helpers.textElement "author" (bookAuthor v),
                                               XSD.Helpers.textElement "isbn" (bookIsbn v),
                                               XSD.Helpers.textElement "pages" (XSD.Helpers.renderXsInt (bookPages v))]
instance XSD.Helpers.XSDParseable Book
    where {parseXML = parseBook; renderXML = renderBook}
data Dvd
    = Dvd {dvdTitle :: T.Text,
           dvdDirector :: T.Text,
           dvdDuration :: Int,
           dvdRating :: Double}
    deriving (Show, Eq)
parseDvd :: Data.XML.Types.Element -> XSD.Helpers.Validation Dvd
parseDvd el = XSD.Helpers.parseSequenceChildren "dvd" el ((((Dvd <$> XSD.Helpers.seqRequired "title" Just) <*> XSD.Helpers.seqRequired "director" Just) <*> XSD.Helpers.seqRequired "duration" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "rating" XSD.Helpers.parseXsDouble)
renderDvd :: Dvd -> Data.XML.Types.Element
renderDvd v = XSD.Helpers.wrapElement "dvd" [XSD.Helpers.textElement "title" (dvdTitle v),
                                             XSD.Helpers.textElement "director" (dvdDirector v),
                                             XSD.Helpers.textElement "duration" (XSD.Helpers.renderXsInt (dvdDuration v)),
                                             XSD.Helpers.textElement "rating" (XSD.Helpers.renderXsDouble (dvdRating v))]
instance XSD.Helpers.XSDParseable Dvd
    where {parseXML = parseDvd; renderXML = renderDvd}
data Root
    = RootBook Book
    | RootDvd Dvd
    deriving (Show, Eq)
parseRoot :: Data.XML.Types.Element -> XSD.Helpers.Validation Root
parseRoot el = case XSD.Helpers.localName el of
               {"book" -> RootBook `fmap` parseBook el;
                "dvd" -> RootDvd `fmap` parseDvd el;
                _ -> XSD.Helpers.vError ("Expected one of [\"book\",\"dvd\"] but got <" ++ (T.unpack (XSD.Helpers.localName el) ++ ">"))}
renderRoot :: Root -> Data.XML.Types.Element
renderRoot (RootBook x) = renderBook x
renderRoot (RootDvd x) = renderDvd x
instance XSD.Helpers.XSDParseable Root
    where {parseXML = parseRoot; renderXML = renderRoot}
