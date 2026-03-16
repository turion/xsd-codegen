{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Invoice where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Invoice
    = Invoice {invoiceInvoiceNumber :: T.Text,
               invoiceLineItems :: Int,
               invoiceTotal :: Double}
    deriving (Show, Eq)
parseInvoice :: Data.XML.Types.Element ->
                XSD.Helpers.Validation Invoice
parseInvoice el = XSD.Helpers.checkElement "invoice" 3 el >>= (\cs -> ((Invoice <$> XSD.Helpers.parseChild "invoiceNumber" Just cs 0) <*> XSD.Helpers.parseChild "lineItems" XSD.Helpers.parseXsInt cs 1) <*> XSD.Helpers.parseChild "total" XSD.Helpers.parseXsDouble cs 2)
renderInvoice :: Invoice -> Data.XML.Types.Element
renderInvoice v = XSD.Helpers.wrapElement "invoice" [XSD.Helpers.textElement "invoiceNumber" (invoiceInvoiceNumber v),
                                                     XSD.Helpers.textElement "lineItems" (XSD.Helpers.renderXsInt (invoiceLineItems v)),
                                                     XSD.Helpers.textElement "total" (XSD.Helpers.renderXsDouble (invoiceTotal v))]
instance XSD.Helpers.XSDParseable Invoice
    where {parseXML = parseInvoice; renderXML = renderInvoice}