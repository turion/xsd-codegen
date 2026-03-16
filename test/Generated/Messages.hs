{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Messages where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data Email
    = Email {emailFrom :: T.Text,
             emailTo :: T.Text,
             emailSubject :: T.Text,
             emailBody :: T.Text}
    deriving (Show, Eq)
parseEmail :: Data.XML.Types.Element ->
              XSD.Helpers.Validation Email
parseEmail el = XSD.Helpers.checkElement "email" 4 el >>= (\cs -> (((Email <$> XSD.Helpers.parseChild "from" Just cs 0) <*> XSD.Helpers.parseChild "to" Just cs 1) <*> XSD.Helpers.parseChild "subject" Just cs 2) <*> XSD.Helpers.parseChild "body" Just cs 3)
renderEmail :: Email -> Data.XML.Types.Element
renderEmail v = XSD.Helpers.wrapElement "email" [XSD.Helpers.textElement "from" (emailFrom v),
                                                 XSD.Helpers.textElement "to" (emailTo v),
                                                 XSD.Helpers.textElement "subject" (emailSubject v),
                                                 XSD.Helpers.textElement "body" (emailBody v)]
instance XSD.Helpers.XSDParseable Email
    where {parseXML = parseEmail; renderXML = renderEmail}
data Sms
    = Sms {smsSender :: T.Text,
           smsRecipient :: T.Text,
           smsText :: T.Text}
    deriving (Show, Eq)
parseSms :: Data.XML.Types.Element -> XSD.Helpers.Validation Sms
parseSms el = XSD.Helpers.checkElement "sms" 3 el >>= (\cs -> ((Sms <$> XSD.Helpers.parseChild "sender" Just cs 0) <*> XSD.Helpers.parseChild "recipient" Just cs 1) <*> XSD.Helpers.parseChild "text" Just cs 2)
renderSms :: Sms -> Data.XML.Types.Element
renderSms v = XSD.Helpers.wrapElement "sms" [XSD.Helpers.textElement "sender" (smsSender v),
                                             XSD.Helpers.textElement "recipient" (smsRecipient v),
                                             XSD.Helpers.textElement "text" (smsText v)]
instance XSD.Helpers.XSDParseable Sms
    where {parseXML = parseSms; renderXML = renderSms}
data Root
    = RootEmail Email
    | RootSms Sms
    deriving (Show, Eq)
parseRoot :: Data.XML.Types.Element -> XSD.Helpers.Validation Root
parseRoot el = case XSD.Helpers.localName el of
               {"email" -> RootEmail `fmap` parseEmail el;
                "sms" -> RootSms `fmap` parseSms el;
                _ -> XSD.Helpers.vError ("Expected one of [\"email\",\"sms\"] but got <" ++ (T.unpack (XSD.Helpers.localName el) ++ ">"))}
renderRoot :: Root -> Data.XML.Types.Element
renderRoot (RootEmail x) = renderEmail x
renderRoot (RootSms x) = renderSms x
instance XSD.Helpers.XSDParseable Root
    where {parseXML = parseRoot; renderXML = renderRoot}