{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Invoice where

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
parseInvoice el = XSD.Helpers.parseSequenceChildren "invoice" el (((Invoice <$> XSD.Helpers.seqRequired "invoiceNumber" Just) <*> XSD.Helpers.seqRequired "lineItems" XSD.Helpers.parseXsInt) <*> XSD.Helpers.seqRequired "total" XSD.Helpers.parseXsDouble)
renderInvoice :: Invoice -> Data.XML.Types.Element
renderInvoice v = XSD.Helpers.wrapElement "invoice" [XSD.Helpers.textElement "invoiceNumber" (invoiceInvoiceNumber v),
                                                     XSD.Helpers.textElement "lineItems" (XSD.Helpers.renderXsInt (invoiceLineItems v)),
                                                     XSD.Helpers.textElement "total" (XSD.Helpers.renderXsDouble (invoiceTotal v))]
instance XSD.Helpers.XSDParseable Invoice
    where {parseXML = parseInvoice; renderXML = renderInvoice}
