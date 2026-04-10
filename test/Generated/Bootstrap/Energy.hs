{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module Generated.Bootstrap.Energy where

import qualified Data.Text as T
import qualified Data.XML.Types
import XSD.Helpers

data NWG_Diagramm_Daten
    = NWG_Diagramm_Daten {nWG_Diagramm_DatenNutzenergiebedarf_Heizung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenNutzenergiebedarf_Trinkwarmwasser_Diagramm :: T.Text,
                          nWG_Diagramm_DatenNutzenergiebedarf_Beleuchtung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenNutzenergiebedarf_Lueftung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenNutzenergiebedarf_Kuehlung_Befeuchtung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenEndenergiebedarf_Heizung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenEndenergiebedarf_Trinkwarmwasser_Diagramm :: T.Text,
                          nWG_Diagramm_DatenEndenergiebedarf_Beleuchtung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenEndenergiebedarf_Lueftung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenEndenergiebedarf_Kuehlung_Befeuchtung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenPrimaerenergiebedarf_Heizung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenPrimaerenergiebedarf_Trinkwarmwasser_Diagramm :: T.Text,
                          nWG_Diagramm_DatenPrimaerenergiebedarf_Beleuchtung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenPrimaerenergiebedarf_Lueftung_Diagramm :: T.Text,
                          nWG_Diagramm_DatenPrimaerenergiebedarf_Kuehlung_Befeuchtung_Diagramm :: T.Text}
    deriving (Show, Eq)
parseNWG_Diagramm_Daten :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation NWG_Diagramm_Daten
parseNWG_Diagramm_Daten el = XSD.Helpers.parseSequenceChildren "NWG-Diagramm-Daten" el (((((((((((((((NWG_Diagramm_Daten <$> XSD.Helpers.seqRequired "Nutzenergiebedarf-Heizung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Nutzenergiebedarf-Trinkwarmwasser-Diagramm" Just) <*> XSD.Helpers.seqRequired "Nutzenergiebedarf-Beleuchtung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Nutzenergiebedarf-Lueftung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Nutzenergiebedarf-Kuehlung-Befeuchtung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Heizung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Trinkwarmwasser-Diagramm" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Beleuchtung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Lueftung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Kuehlung-Befeuchtung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Heizung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Trinkwarmwasser-Diagramm" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Beleuchtung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Lueftung-Diagramm" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Kuehlung-Befeuchtung-Diagramm" Just)
renderNWG_Diagramm_Daten :: NWG_Diagramm_Daten ->
                            Data.XML.Types.Element
renderNWG_Diagramm_Daten v = XSD.Helpers.wrapElement "NWG-Diagramm-Daten" [XSD.Helpers.textElement "Nutzenergiebedarf-Heizung-Diagramm" (nWG_Diagramm_DatenNutzenergiebedarf_Heizung_Diagramm v),
                                                                           XSD.Helpers.textElement "Nutzenergiebedarf-Trinkwarmwasser-Diagramm" (nWG_Diagramm_DatenNutzenergiebedarf_Trinkwarmwasser_Diagramm v),
                                                                           XSD.Helpers.textElement "Nutzenergiebedarf-Beleuchtung-Diagramm" (nWG_Diagramm_DatenNutzenergiebedarf_Beleuchtung_Diagramm v),
                                                                           XSD.Helpers.textElement "Nutzenergiebedarf-Lueftung-Diagramm" (nWG_Diagramm_DatenNutzenergiebedarf_Lueftung_Diagramm v),
                                                                           XSD.Helpers.textElement "Nutzenergiebedarf-Kuehlung-Befeuchtung-Diagramm" (nWG_Diagramm_DatenNutzenergiebedarf_Kuehlung_Befeuchtung_Diagramm v),
                                                                           XSD.Helpers.textElement "Endenergiebedarf-Heizung-Diagramm" (nWG_Diagramm_DatenEndenergiebedarf_Heizung_Diagramm v),
                                                                           XSD.Helpers.textElement "Endenergiebedarf-Trinkwarmwasser-Diagramm" (nWG_Diagramm_DatenEndenergiebedarf_Trinkwarmwasser_Diagramm v),
                                                                           XSD.Helpers.textElement "Endenergiebedarf-Beleuchtung-Diagramm" (nWG_Diagramm_DatenEndenergiebedarf_Beleuchtung_Diagramm v),
                                                                           XSD.Helpers.textElement "Endenergiebedarf-Lueftung-Diagramm" (nWG_Diagramm_DatenEndenergiebedarf_Lueftung_Diagramm v),
                                                                           XSD.Helpers.textElement "Endenergiebedarf-Kuehlung-Befeuchtung-Diagramm" (nWG_Diagramm_DatenEndenergiebedarf_Kuehlung_Befeuchtung_Diagramm v),
                                                                           XSD.Helpers.textElement "Primaerenergiebedarf-Heizung-Diagramm" (nWG_Diagramm_DatenPrimaerenergiebedarf_Heizung_Diagramm v),
                                                                           XSD.Helpers.textElement "Primaerenergiebedarf-Trinkwarmwasser-Diagramm" (nWG_Diagramm_DatenPrimaerenergiebedarf_Trinkwarmwasser_Diagramm v),
                                                                           XSD.Helpers.textElement "Primaerenergiebedarf-Beleuchtung-Diagramm" (nWG_Diagramm_DatenPrimaerenergiebedarf_Beleuchtung_Diagramm v),
                                                                           XSD.Helpers.textElement "Primaerenergiebedarf-Lueftung-Diagramm" (nWG_Diagramm_DatenPrimaerenergiebedarf_Lueftung_Diagramm v),
                                                                           XSD.Helpers.textElement "Primaerenergiebedarf-Kuehlung-Befeuchtung-Diagramm" (nWG_Diagramm_DatenPrimaerenergiebedarf_Kuehlung_Befeuchtung_Diagramm v)]
instance XSD.Helpers.XSDParseable NWG_Diagramm_Daten
    where {parseXML = parseNWG_Diagramm_Daten;
           renderXML = renderNWG_Diagramm_Daten}
data Gebaeudebezogene_Daten
    = Gebaeudebezogene_Daten {gebaeudebezogene_DatenProjektbezeichnung_Aussteller :: (Maybe T.Text),
                              gebaeudebezogene_DatenGebaeudeadresse_Strasse_Nr :: T.Text,
                              gebaeudebezogene_DatenGebaeudeadresse_Postleitzahl :: T.Text,
                              gebaeudebezogene_DatenGebaeudeadresse_Ort :: T.Text,
                              gebaeudebezogene_DatenAusstellervorname :: (Maybe T.Text),
                              gebaeudebezogene_DatenAusstellername :: (Maybe T.Text),
                              gebaeudebezogene_DatenAussteller_Bezeichnung :: (Maybe T.Text),
                              gebaeudebezogene_DatenAussteller_Strasse_Nr :: (Maybe T.Text),
                              gebaeudebezogene_DatenAussteller_PLZ :: (Maybe T.Text),
                              gebaeudebezogene_DatenAussteller_Ort :: (Maybe T.Text),
                              gebaeudebezogene_DatenZusatzinfos_beigefuegt :: Bool,
                              gebaeudebezogene_DatenAngaben_erhaeltlich :: T.Text,
                              gebaeudebezogene_DatenErgaenzdende_Erlaeuterungen :: (Maybe T.Text),
                              gebaeudebezogene_DatenErgaenzdende_Erlaeuterungen_EE :: (Maybe T.Text),
                              gebaeudebezogene_DatenNWG_Diagramm_Daten :: (Maybe NWG_Diagramm_Daten)}
    deriving (Show, Eq)
parseGebaeudebezogene_Daten :: Data.XML.Types.Element ->
                               XSD.Helpers.Validation Gebaeudebezogene_Daten
parseGebaeudebezogene_Daten el = XSD.Helpers.parseSequenceChildren "Gebaeudebezogene-Daten" el (((((((((((((((Gebaeudebezogene_Daten <$> XSD.Helpers.seqOptional "Projektbezeichnung-Aussteller" Just) <*> XSD.Helpers.seqRequired "Gebaeudeadresse-Strasse-Nr" Just) <*> XSD.Helpers.seqRequired "Gebaeudeadresse-Postleitzahl" Just) <*> XSD.Helpers.seqRequired "Gebaeudeadresse-Ort" Just) <*> XSD.Helpers.seqOptional "Ausstellervorname" Just) <*> XSD.Helpers.seqOptional "Ausstellername" Just) <*> XSD.Helpers.seqOptional "Aussteller-Bezeichnung" Just) <*> XSD.Helpers.seqOptional "Aussteller-Strasse-Nr" Just) <*> XSD.Helpers.seqOptional "Aussteller-PLZ" Just) <*> XSD.Helpers.seqOptional "Aussteller-Ort" Just) <*> XSD.Helpers.seqRequired "Zusatzinfos-beigefuegt" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Angaben-erhaeltlich" Just) <*> XSD.Helpers.seqOptional "Ergaenzdende-Erlaeuterungen" Just) <*> XSD.Helpers.seqOptional "Ergaenzdende-Erlaeuterungen-EE" Just) <*> XSD.Helpers.seqOptionalComplex "NWG-Diagramm-Daten" parseNWG_Diagramm_Daten)
renderGebaeudebezogene_Daten :: Gebaeudebezogene_Daten ->
                                Data.XML.Types.Element
renderGebaeudebezogene_Daten v = XSD.Helpers.wrapElement "Gebaeudebezogene-Daten" (concat [maybe [] (\x -> [XSD.Helpers.textElement "Projektbezeichnung-Aussteller" x]) (gebaeudebezogene_DatenProjektbezeichnung_Aussteller v),
                                                                                           [XSD.Helpers.textElement "Gebaeudeadresse-Strasse-Nr" (gebaeudebezogene_DatenGebaeudeadresse_Strasse_Nr v)],
                                                                                           [XSD.Helpers.textElement "Gebaeudeadresse-Postleitzahl" (gebaeudebezogene_DatenGebaeudeadresse_Postleitzahl v)],
                                                                                           [XSD.Helpers.textElement "Gebaeudeadresse-Ort" (gebaeudebezogene_DatenGebaeudeadresse_Ort v)],
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Ausstellervorname" x]) (gebaeudebezogene_DatenAusstellervorname v),
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Ausstellername" x]) (gebaeudebezogene_DatenAusstellername v),
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Aussteller-Bezeichnung" x]) (gebaeudebezogene_DatenAussteller_Bezeichnung v),
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Aussteller-Strasse-Nr" x]) (gebaeudebezogene_DatenAussteller_Strasse_Nr v),
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Aussteller-PLZ" x]) (gebaeudebezogene_DatenAussteller_PLZ v),
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Aussteller-Ort" x]) (gebaeudebezogene_DatenAussteller_Ort v),
                                                                                           [XSD.Helpers.textElement "Zusatzinfos-beigefuegt" (XSD.Helpers.renderXsBool (gebaeudebezogene_DatenZusatzinfos_beigefuegt v))],
                                                                                           [XSD.Helpers.textElement "Angaben-erhaeltlich" (gebaeudebezogene_DatenAngaben_erhaeltlich v)],
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Ergaenzdende-Erlaeuterungen" x]) (gebaeudebezogene_DatenErgaenzdende_Erlaeuterungen v),
                                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Ergaenzdende-Erlaeuterungen-EE" x]) (gebaeudebezogene_DatenErgaenzdende_Erlaeuterungen_EE v),
                                                                                           maybe [] (\x -> [renderNWG_Diagramm_Daten x]) (gebaeudebezogene_DatenNWG_Diagramm_Daten v)])
instance XSD.Helpers.XSDParseable Gebaeudebezogene_Daten
    where {parseXML = parseGebaeudebezogene_Daten;
           renderXML = renderGebaeudebezogene_Daten}
data Zeitraum
    = Zeitraum {zeitraumStartdatum :: T.Text,
                zeitraumEnddatum :: T.Text,
                zeitraumVerbrauchte_Menge :: T.Text,
                zeitraumEnergieverbrauch :: T.Text,
                zeitraumEnergieverbrauchsanteil_Warmwasser_zentral :: T.Text,
                zeitraumWarmwasserwertermittlung :: T.Text,
                zeitraumEnergieverbrauchsanteil_thermisch_erzeugte_Kaelte :: (Maybe T.Text),
                zeitraumEnergieverbrauchsanteil_Heizung :: T.Text,
                zeitraumKlimafaktor :: T.Text,
                zeitraumVerbrauchswert_kWh_Strom :: (Maybe T.Text)}
    deriving (Show, Eq)
parseZeitraum :: Data.XML.Types.Element ->
                 XSD.Helpers.Validation Zeitraum
parseZeitraum el = XSD.Helpers.parseSequenceChildren "Zeitraum" el ((((((((((Zeitraum <$> XSD.Helpers.seqRequired "Startdatum" Just) <*> XSD.Helpers.seqRequired "Enddatum" Just) <*> XSD.Helpers.seqRequired "Verbrauchte-Menge" Just) <*> XSD.Helpers.seqRequired "Energieverbrauch" Just) <*> XSD.Helpers.seqRequired "Energieverbrauchsanteil-Warmwasser-zentral" Just) <*> XSD.Helpers.seqRequired "Warmwasserwertermittlung" Just) <*> XSD.Helpers.seqOptional "Energieverbrauchsanteil-thermisch-erzeugte-Kaelte" Just) <*> XSD.Helpers.seqRequired "Energieverbrauchsanteil-Heizung" Just) <*> XSD.Helpers.seqRequired "Klimafaktor" Just) <*> XSD.Helpers.seqOptional "Verbrauchswert-kWh-Strom" Just)
renderZeitraum :: Zeitraum -> Data.XML.Types.Element
renderZeitraum v = XSD.Helpers.wrapElement "Zeitraum" (concat [[XSD.Helpers.textElement "Startdatum" (zeitraumStartdatum v)],
                                                               [XSD.Helpers.textElement "Enddatum" (zeitraumEnddatum v)],
                                                               [XSD.Helpers.textElement "Verbrauchte-Menge" (zeitraumVerbrauchte_Menge v)],
                                                               [XSD.Helpers.textElement "Energieverbrauch" (zeitraumEnergieverbrauch v)],
                                                               [XSD.Helpers.textElement "Energieverbrauchsanteil-Warmwasser-zentral" (zeitraumEnergieverbrauchsanteil_Warmwasser_zentral v)],
                                                               [XSD.Helpers.textElement "Warmwasserwertermittlung" (zeitraumWarmwasserwertermittlung v)],
                                                               maybe [] (\x -> [XSD.Helpers.textElement "Energieverbrauchsanteil-thermisch-erzeugte-Kaelte" x]) (zeitraumEnergieverbrauchsanteil_thermisch_erzeugte_Kaelte v),
                                                               [XSD.Helpers.textElement "Energieverbrauchsanteil-Heizung" (zeitraumEnergieverbrauchsanteil_Heizung v)],
                                                               [XSD.Helpers.textElement "Klimafaktor" (zeitraumKlimafaktor v)],
                                                               maybe [] (\x -> [XSD.Helpers.textElement "Verbrauchswert-kWh-Strom" x]) (zeitraumVerbrauchswert_kWh_Strom v)])
instance XSD.Helpers.XSDParseable Zeitraum
    where {parseXML = parseZeitraum; renderXML = renderZeitraum}
data Energietraeger
    = Energietraeger {energietraegerEnergietraeger_Verbrauch :: (Maybe T.Text),
                      energietraegerSonstiger_Energietraeger_Verbrauch :: (Maybe T.Text),
                      energietraegerUnterer_Heizwert :: T.Text,
                      energietraegerPrimaerenergiefaktor :: T.Text,
                      energietraegerEmissionsfaktor :: T.Text,
                      energietraegerZeitraums :: [Zeitraum]}
    deriving (Show, Eq)
parseEnergietraeger :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation Energietraeger
parseEnergietraeger el = XSD.Helpers.parseSequenceChildren "Energietraeger" el ((((((Energietraeger <$> XSD.Helpers.seqOptional "Energietraeger-Verbrauch" Just) <*> XSD.Helpers.seqOptional "Sonstiger-Energietraeger-Verbrauch" Just) <*> XSD.Helpers.seqRequired "Unterer-Heizwert" Just) <*> XSD.Helpers.seqRequired "Primaerenergiefaktor" Just) <*> XSD.Helpers.seqRequired "Emissionsfaktor" Just) <*> XSD.Helpers.seqListComplex "Zeitraum" parseZeitraum)
renderEnergietraeger :: Energietraeger -> Data.XML.Types.Element
renderEnergietraeger v = XSD.Helpers.wrapElement "Energietraeger" (concat [maybe [] (\x -> [XSD.Helpers.textElement "Energietraeger-Verbrauch" x]) (energietraegerEnergietraeger_Verbrauch v),
                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Sonstiger-Energietraeger-Verbrauch" x]) (energietraegerSonstiger_Energietraeger_Verbrauch v),
                                                                           [XSD.Helpers.textElement "Unterer-Heizwert" (energietraegerUnterer_Heizwert v)],
                                                                           [XSD.Helpers.textElement "Primaerenergiefaktor" (energietraegerPrimaerenergiefaktor v)],
                                                                           [XSD.Helpers.textElement "Emissionsfaktor" (energietraegerEmissionsfaktor v)],
                                                                           map renderZeitraum (energietraegerZeitraums v)])
instance XSD.Helpers.XSDParseable Energietraeger
    where {parseXML = parseEnergietraeger;
           renderXML = renderEnergietraeger}
data Leerstandszuschlag_nach_Bekanntmachung
    = Leerstandszuschlag_nach_Bekanntmachung {leerstandszuschlag_nach_BekanntmachungLeerstandsfaktor :: T.Text,
                                              leerstandszuschlag_nach_BekanntmachungStartdatum :: T.Text,
                                              leerstandszuschlag_nach_BekanntmachungEnddatum :: T.Text,
                                              leerstandszuschlag_nach_BekanntmachungLeerstandszuschlag_kWh :: T.Text,
                                              leerstandszuschlag_nach_BekanntmachungPrimaerenergiefaktor :: T.Text}
    deriving (Show, Eq)
parseLeerstandszuschlag_nach_Bekanntmachung :: Data.XML.Types.Element ->
                                               XSD.Helpers.Validation Leerstandszuschlag_nach_Bekanntmachung
parseLeerstandszuschlag_nach_Bekanntmachung el = XSD.Helpers.parseSequenceChildren "Leerstandszuschlag-nach-Bekanntmachung" el (((((Leerstandszuschlag_nach_Bekanntmachung <$> XSD.Helpers.seqRequired "Leerstandsfaktor" Just) <*> XSD.Helpers.seqRequired "Startdatum" Just) <*> XSD.Helpers.seqRequired "Enddatum" Just) <*> XSD.Helpers.seqRequired "Leerstandszuschlag-kWh" Just) <*> XSD.Helpers.seqRequired "Primaerenergiefaktor" Just)
renderLeerstandszuschlag_nach_Bekanntmachung :: Leerstandszuschlag_nach_Bekanntmachung ->
                                                Data.XML.Types.Element
renderLeerstandszuschlag_nach_Bekanntmachung v = XSD.Helpers.wrapElement "Leerstandszuschlag-nach-Bekanntmachung" [XSD.Helpers.textElement "Leerstandsfaktor" (leerstandszuschlag_nach_BekanntmachungLeerstandsfaktor v),
                                                                                                                   XSD.Helpers.textElement "Startdatum" (leerstandszuschlag_nach_BekanntmachungStartdatum v),
                                                                                                                   XSD.Helpers.textElement "Enddatum" (leerstandszuschlag_nach_BekanntmachungEnddatum v),
                                                                                                                   XSD.Helpers.textElement "Leerstandszuschlag-kWh" (leerstandszuschlag_nach_BekanntmachungLeerstandszuschlag_kWh v),
                                                                                                                   XSD.Helpers.textElement "Primaerenergiefaktor" (leerstandszuschlag_nach_BekanntmachungPrimaerenergiefaktor v)]
instance XSD.Helpers.XSDParseable Leerstandszuschlag_nach_Bekanntmachung
    where {parseXML = parseLeerstandszuschlag_nach_Bekanntmachung;
           renderXML = renderLeerstandszuschlag_nach_Bekanntmachung}
data Leerstandszuschlag_Heizung
    = Leerstandszuschlag_Heizung {leerstandszuschlag_HeizungKein_Leerstand :: (Maybe T.Text),
                                  leerstandszuschlag_HeizungLeerstandszuschlag_nach_Bekanntmachung :: (Maybe Leerstandszuschlag_nach_Bekanntmachung),
                                  leerstandszuschlag_HeizungZuschlagsfaktor :: (Maybe T.Text),
                                  leerstandszuschlag_HeizungWitterungsbereinigter_Endenergieverbrauchsanteil_fuer_Heizung :: (Maybe T.Text)}
    deriving (Show, Eq)
parseLeerstandszuschlag_Heizung :: Data.XML.Types.Element ->
                                   XSD.Helpers.Validation Leerstandszuschlag_Heizung
parseLeerstandszuschlag_Heizung el = XSD.Helpers.parseSequenceChildren "Leerstandszuschlag-Heizung" el ((((Leerstandszuschlag_Heizung <$> XSD.Helpers.seqOptional "kein-Leerstand" Just) <*> XSD.Helpers.seqOptionalComplex "Leerstandszuschlag-nach-Bekanntmachung" parseLeerstandszuschlag_nach_Bekanntmachung) <*> XSD.Helpers.seqOptional "Zuschlagsfaktor" Just) <*> XSD.Helpers.seqOptional "witterungsbereinigter-Endenergieverbrauchsanteil-fuer-Heizung" Just)
renderLeerstandszuschlag_Heizung :: Leerstandszuschlag_Heizung ->
                                    Data.XML.Types.Element
renderLeerstandszuschlag_Heizung v = XSD.Helpers.wrapElement "Leerstandszuschlag-Heizung" (concat [maybe [] (\x -> [XSD.Helpers.textElement "kein-Leerstand" x]) (leerstandszuschlag_HeizungKein_Leerstand v),
                                                                                                   maybe [] (\x -> [renderLeerstandszuschlag_nach_Bekanntmachung x]) (leerstandszuschlag_HeizungLeerstandszuschlag_nach_Bekanntmachung v),
                                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Zuschlagsfaktor" x]) (leerstandszuschlag_HeizungZuschlagsfaktor v),
                                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "witterungsbereinigter-Endenergieverbrauchsanteil-fuer-Heizung" x]) (leerstandszuschlag_HeizungWitterungsbereinigter_Endenergieverbrauchsanteil_fuer_Heizung v)])
instance XSD.Helpers.XSDParseable Leerstandszuschlag_Heizung
    where {parseXML = parseLeerstandszuschlag_Heizung;
           renderXML = renderLeerstandszuschlag_Heizung}
data Leerstandszuschlag_Warmwasser
    = Leerstandszuschlag_Warmwasser {leerstandszuschlag_WarmwasserKeine_Nutzung_von_WW :: Bool,
                                     leerstandszuschlag_WarmwasserKein_Leerstand :: (Maybe T.Text),
                                     leerstandszuschlag_WarmwasserLeerstandszuschlag_nach_Bekanntmachung :: (Maybe Leerstandszuschlag_nach_Bekanntmachung)}
    deriving (Show, Eq)
parseLeerstandszuschlag_Warmwasser :: Data.XML.Types.Element ->
                                      XSD.Helpers.Validation Leerstandszuschlag_Warmwasser
parseLeerstandszuschlag_Warmwasser el = XSD.Helpers.parseSequenceChildren "Leerstandszuschlag-Warmwasser" el (((Leerstandszuschlag_Warmwasser <$> XSD.Helpers.seqRequired "keine-Nutzung-von-WW" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "kein-Leerstand" Just) <*> XSD.Helpers.seqOptionalComplex "Leerstandszuschlag-nach-Bekanntmachung" parseLeerstandszuschlag_nach_Bekanntmachung)
renderLeerstandszuschlag_Warmwasser :: Leerstandszuschlag_Warmwasser ->
                                       Data.XML.Types.Element
renderLeerstandszuschlag_Warmwasser v = XSD.Helpers.wrapElement "Leerstandszuschlag-Warmwasser" (concat [[XSD.Helpers.textElement "keine-Nutzung-von-WW" (XSD.Helpers.renderXsBool (leerstandszuschlag_WarmwasserKeine_Nutzung_von_WW v))],
                                                                                                         maybe [] (\x -> [XSD.Helpers.textElement "kein-Leerstand" x]) (leerstandszuschlag_WarmwasserKein_Leerstand v),
                                                                                                         maybe [] (\x -> [renderLeerstandszuschlag_nach_Bekanntmachung x]) (leerstandszuschlag_WarmwasserLeerstandszuschlag_nach_Bekanntmachung v)])
instance XSD.Helpers.XSDParseable Leerstandszuschlag_Warmwasser
    where {parseXML = parseLeerstandszuschlag_Warmwasser;
           renderXML = renderLeerstandszuschlag_Warmwasser}
data Warmwasserzuschlag
    = Warmwasserzuschlag {warmwasserzuschlagStartdatum :: T.Text,
                          warmwasserzuschlagEnddatum :: T.Text,
                          warmwasserzuschlagPrimaerenergiefaktor :: T.Text,
                          warmwasserzuschlagWarmwasserzuschlag_kWh :: T.Text}
    deriving (Show, Eq)
parseWarmwasserzuschlag :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation Warmwasserzuschlag
parseWarmwasserzuschlag el = XSD.Helpers.parseSequenceChildren "Warmwasserzuschlag" el ((((Warmwasserzuschlag <$> XSD.Helpers.seqRequired "Startdatum" Just) <*> XSD.Helpers.seqRequired "Enddatum" Just) <*> XSD.Helpers.seqRequired "Primaerenergiefaktor" Just) <*> XSD.Helpers.seqRequired "Warmwasserzuschlag-kWh" Just)
renderWarmwasserzuschlag :: Warmwasserzuschlag ->
                            Data.XML.Types.Element
renderWarmwasserzuschlag v = XSD.Helpers.wrapElement "Warmwasserzuschlag" [XSD.Helpers.textElement "Startdatum" (warmwasserzuschlagStartdatum v),
                                                                           XSD.Helpers.textElement "Enddatum" (warmwasserzuschlagEnddatum v),
                                                                           XSD.Helpers.textElement "Primaerenergiefaktor" (warmwasserzuschlagPrimaerenergiefaktor v),
                                                                           XSD.Helpers.textElement "Warmwasserzuschlag-kWh" (warmwasserzuschlagWarmwasserzuschlag_kWh v)]
instance XSD.Helpers.XSDParseable Warmwasserzuschlag
    where {parseXML = parseWarmwasserzuschlag;
           renderXML = renderWarmwasserzuschlag}
data Kuehlzuschlag
    = Kuehlzuschlag {kuehlzuschlagStartdatum :: T.Text,
                     kuehlzuschlagEnddatum :: T.Text,
                     kuehlzuschlagGebaeudenutzflaeche_gekuehlt :: T.Text,
                     kuehlzuschlagPrimaerenergiefaktor :: T.Text,
                     kuehlzuschlagKuehlzuschlag_kWh :: T.Text}
    deriving (Show, Eq)
parseKuehlzuschlag :: Data.XML.Types.Element ->
                      XSD.Helpers.Validation Kuehlzuschlag
parseKuehlzuschlag el = XSD.Helpers.parseSequenceChildren "Kuehlzuschlag" el (((((Kuehlzuschlag <$> XSD.Helpers.seqRequired "Startdatum" Just) <*> XSD.Helpers.seqRequired "Enddatum" Just) <*> XSD.Helpers.seqRequired "Gebaeudenutzflaeche-gekuehlt" Just) <*> XSD.Helpers.seqRequired "Primaerenergiefaktor" Just) <*> XSD.Helpers.seqRequired "Kuehlzuschlag-kWh" Just)
renderKuehlzuschlag :: Kuehlzuschlag -> Data.XML.Types.Element
renderKuehlzuschlag v = XSD.Helpers.wrapElement "Kuehlzuschlag" [XSD.Helpers.textElement "Startdatum" (kuehlzuschlagStartdatum v),
                                                                 XSD.Helpers.textElement "Enddatum" (kuehlzuschlagEnddatum v),
                                                                 XSD.Helpers.textElement "Gebaeudenutzflaeche-gekuehlt" (kuehlzuschlagGebaeudenutzflaeche_gekuehlt v),
                                                                 XSD.Helpers.textElement "Primaerenergiefaktor" (kuehlzuschlagPrimaerenergiefaktor v),
                                                                 XSD.Helpers.textElement "Kuehlzuschlag-kWh" (kuehlzuschlagKuehlzuschlag_kWh v)]
instance XSD.Helpers.XSDParseable Kuehlzuschlag
    where {parseXML = parseKuehlzuschlag;
           renderXML = renderKuehlzuschlag}
data Verbrauchswerte
    = Verbrauchswerte {verbrauchswerteFlaechenermittlung_AN_aus_Wohnflaeche :: Bool,
                       verbrauchswerteWohnflaeche :: (Maybe T.Text),
                       verbrauchswerteKeller_beheizt :: (Maybe T.Text),
                       verbrauchswerteEnergietraegers :: [Energietraeger],
                       verbrauchswerteLeerstandszuschlag_Heizung :: Leerstandszuschlag_Heizung,
                       verbrauchswerteLeerstandszuschlag_Warmwasser :: Leerstandszuschlag_Warmwasser,
                       verbrauchswerteWarmwasserzuschlag :: (Maybe Warmwasserzuschlag),
                       verbrauchswerteKuehlzuschlag :: (Maybe Kuehlzuschlag),
                       verbrauchswerteMittlerer_Endenergieverbrauch :: T.Text,
                       verbrauchswerteMittlerer_Primaerenergieverbrauch :: T.Text,
                       verbrauchswerteEnergieeffizienzklasse :: T.Text}
    deriving (Show, Eq)
parseVerbrauchswerte :: Data.XML.Types.Element ->
                        XSD.Helpers.Validation Verbrauchswerte
parseVerbrauchswerte el = XSD.Helpers.parseSequenceChildren "Verbrauchswerte" el (((((((((((Verbrauchswerte <$> XSD.Helpers.seqRequired "Flaechenermittlung-AN-aus-Wohnflaeche" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Wohnflaeche" Just) <*> XSD.Helpers.seqOptional "Keller-beheizt" Just) <*> XSD.Helpers.seqListComplex "Energietraeger" parseEnergietraeger) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-Heizung" parseLeerstandszuschlag_Heizung) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-Warmwasser" parseLeerstandszuschlag_Warmwasser) <*> XSD.Helpers.seqOptionalComplex "Warmwasserzuschlag" parseWarmwasserzuschlag) <*> XSD.Helpers.seqOptionalComplex "Kuehlzuschlag" parseKuehlzuschlag) <*> XSD.Helpers.seqRequired "Mittlerer-Endenergieverbrauch" Just) <*> XSD.Helpers.seqRequired "Mittlerer-Primaerenergieverbrauch" Just) <*> XSD.Helpers.seqRequired "Energieeffizienzklasse" Just)
renderVerbrauchswerte :: Verbrauchswerte -> Data.XML.Types.Element
renderVerbrauchswerte v = XSD.Helpers.wrapElement "Verbrauchswerte" (concat [[XSD.Helpers.textElement "Flaechenermittlung-AN-aus-Wohnflaeche" (XSD.Helpers.renderXsBool (verbrauchswerteFlaechenermittlung_AN_aus_Wohnflaeche v))],
                                                                             maybe [] (\x -> [XSD.Helpers.textElement "Wohnflaeche" x]) (verbrauchswerteWohnflaeche v),
                                                                             maybe [] (\x -> [XSD.Helpers.textElement "Keller-beheizt" x]) (verbrauchswerteKeller_beheizt v),
                                                                             map renderEnergietraeger (verbrauchswerteEnergietraegers v),
                                                                             [renderLeerstandszuschlag_Heizung (verbrauchswerteLeerstandszuschlag_Heizung v)],
                                                                             [renderLeerstandszuschlag_Warmwasser (verbrauchswerteLeerstandszuschlag_Warmwasser v)],
                                                                             maybe [] (\x -> [renderWarmwasserzuschlag x]) (verbrauchswerteWarmwasserzuschlag v),
                                                                             maybe [] (\x -> [renderKuehlzuschlag x]) (verbrauchswerteKuehlzuschlag v),
                                                                             [XSD.Helpers.textElement "Mittlerer-Endenergieverbrauch" (verbrauchswerteMittlerer_Endenergieverbrauch v)],
                                                                             [XSD.Helpers.textElement "Mittlerer-Primaerenergieverbrauch" (verbrauchswerteMittlerer_Primaerenergieverbrauch v)],
                                                                             [XSD.Helpers.textElement "Energieeffizienzklasse" (verbrauchswerteEnergieeffizienzklasse v)]])
instance XSD.Helpers.XSDParseable Verbrauchswerte
    where {parseXML = parseVerbrauchswerte;
           renderXML = renderVerbrauchswerte}
data Bedarfswerte_easy
    = Bedarfswerte_easy {bedarfswerte_easyWohngebaeude_Anbaugrad :: T.Text,
                         bedarfswerte_easyAnzahl_Geschosse :: T.Text,
                         bedarfswerte_easyGeschoss_Bruttogeschossflaechenumfang :: T.Text,
                         bedarfswerte_easyGeschoss_Bruttogeschossflaeche :: T.Text,
                         bedarfswerte_easyDach_Bruttogeschossflaechenumfang :: T.Text,
                         bedarfswerte_easyDach_Bruttogeschossflaeche :: T.Text,
                         bedarfswerte_easyAufsummierte_Bruttogeschossflaeche :: T.Text,
                         bedarfswerte_easyMittlere_Geschosshoehe :: T.Text,
                         bedarfswerte_easyKompaktheit :: Bool,
                         bedarfswerte_easyDeckungsgleichheit :: Bool,
                         bedarfswerte_easyFensterflaechenanteil_Nordost_Nord_Nordwest :: T.Text,
                         bedarfswerte_easyFensterflaechenanteil_Gesamt :: T.Text,
                         bedarfswerte_easyDach_transparente_Bauteile_Fensterflaechenanteil :: T.Text,
                         bedarfswerte_easySpezielle_Fenstertueren_Flaechenanteil :: T.Text,
                         bedarfswerte_easyAußentueren_Flaechenanteil :: T.Text,
                         bedarfswerte_easyKeine_Anlage_zur_Kuehlung :: Bool,
                         bedarfswerte_easyAnforderung_Waermebruecken_erfuellt :: Bool,
                         bedarfswerte_easyGebaeudedichtheit :: Bool,
                         bedarfswerte_easyHeiz_Warmwassersystem :: T.Text,
                         bedarfswerte_easyLueftungsanlagenanforderungen :: Bool,
                         bedarfswerte_easyWaermeschutz_Variante :: T.Text,
                         bedarfswerte_easyEndenergiebedarf :: T.Text,
                         bedarfswerte_easyEnergieeffizienzklasse :: T.Text,
                         bedarfswerte_easyPrimaerenergiebedarf_Ist_Wert :: T.Text,
                         bedarfswerte_easyPrimaerenergiebedarf_Anforderungswert :: T.Text,
                         bedarfswerte_easyEnergetische_Qualitaet_Ist_Wert :: T.Text,
                         bedarfswerte_easyEnergetische_Qualitaet_Anforderungs_Wert :: T.Text,
                         bedarfswerte_easySommerlicher_Waermeschutz :: Bool,
                         bedarfswerte_easyAbminderung_Sonnenschutz :: T.Text,
                         bedarfswerte_easyArt_der_Nutzung_erneuerbaren_Energie_1 :: (Maybe T.Text),
                         bedarfswerte_easyDeckungsanteil_1 :: (Maybe T.Text),
                         bedarfswerte_easyAnteil_der_Pflichterfuellung_1 :: (Maybe T.Text),
                         bedarfswerte_easyArt_der_Nutzung_erneuerbaren_Energie_2 :: (Maybe T.Text),
                         bedarfswerte_easyDeckungsanteil_2 :: (Maybe T.Text),
                         bedarfswerte_easyAnteil_der_Pflichterfuellung_2 :: (Maybe T.Text)}
    deriving (Show, Eq)
parseBedarfswerte_easy :: Data.XML.Types.Element ->
                          XSD.Helpers.Validation Bedarfswerte_easy
parseBedarfswerte_easy el = XSD.Helpers.parseSequenceChildren "Bedarfswerte-easy" el (((((((((((((((((((((((((((((((((((Bedarfswerte_easy <$> XSD.Helpers.seqRequired "Wohngebaeude-Anbaugrad" Just) <*> XSD.Helpers.seqRequired "Anzahl-Geschosse" Just) <*> XSD.Helpers.seqRequired "Geschoss-Bruttogeschossflaechenumfang" Just) <*> XSD.Helpers.seqRequired "Geschoss-Bruttogeschossflaeche" Just) <*> XSD.Helpers.seqRequired "Dach-Bruttogeschossflaechenumfang" Just) <*> XSD.Helpers.seqRequired "Dach-Bruttogeschossflaeche" Just) <*> XSD.Helpers.seqRequired "Aufsummierte-Bruttogeschossflaeche" Just) <*> XSD.Helpers.seqRequired "Mittlere-Geschosshoehe" Just) <*> XSD.Helpers.seqRequired "Kompaktheit" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Deckungsgleichheit" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Fensterflaechenanteil-Nordost-Nord-Nordwest" Just) <*> XSD.Helpers.seqRequired "Fensterflaechenanteil-Gesamt" Just) <*> XSD.Helpers.seqRequired "Dach-transparente-Bauteile-Fensterflaechenanteil" Just) <*> XSD.Helpers.seqRequired "Spezielle-Fenstertueren-Flaechenanteil" Just) <*> XSD.Helpers.seqRequired "Au\223entueren-Flaechenanteil" Just) <*> XSD.Helpers.seqRequired "Keine-Anlage-zur-Kuehlung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Anforderung-Waermebruecken-erfuellt" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Gebaeudedichtheit" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Heiz-Warmwassersystem" Just) <*> XSD.Helpers.seqRequired "Lueftungsanlagenanforderungen" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Waermeschutz-Variante" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf" Just) <*> XSD.Helpers.seqRequired "Energieeffizienzklasse" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Ist-Wert" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Anforderungswert" Just) <*> XSD.Helpers.seqRequired "Energetische-Qualitaet-Ist-Wert" Just) <*> XSD.Helpers.seqRequired "Energetische-Qualitaet-Anforderungs-Wert" Just) <*> XSD.Helpers.seqRequired "Sommerlicher-Waermeschutz" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Abminderung-Sonnenschutz" Just) <*> XSD.Helpers.seqOptional "Art-der-Nutzung-erneuerbaren-Energie-1" Just) <*> XSD.Helpers.seqOptional "Deckungsanteil-1" Just) <*> XSD.Helpers.seqOptional "Anteil-der-Pflichterfuellung-1" Just) <*> XSD.Helpers.seqOptional "Art-der-Nutzung-erneuerbaren-Energie-2" Just) <*> XSD.Helpers.seqOptional "Deckungsanteil-2" Just) <*> XSD.Helpers.seqOptional "Anteil-der-Pflichterfuellung-2" Just)
renderBedarfswerte_easy :: Bedarfswerte_easy ->
                           Data.XML.Types.Element
renderBedarfswerte_easy v = XSD.Helpers.wrapElement "Bedarfswerte-easy" (concat [[XSD.Helpers.textElement "Wohngebaeude-Anbaugrad" (bedarfswerte_easyWohngebaeude_Anbaugrad v)],
                                                                                 [XSD.Helpers.textElement "Anzahl-Geschosse" (bedarfswerte_easyAnzahl_Geschosse v)],
                                                                                 [XSD.Helpers.textElement "Geschoss-Bruttogeschossflaechenumfang" (bedarfswerte_easyGeschoss_Bruttogeschossflaechenumfang v)],
                                                                                 [XSD.Helpers.textElement "Geschoss-Bruttogeschossflaeche" (bedarfswerte_easyGeschoss_Bruttogeschossflaeche v)],
                                                                                 [XSD.Helpers.textElement "Dach-Bruttogeschossflaechenumfang" (bedarfswerte_easyDach_Bruttogeschossflaechenumfang v)],
                                                                                 [XSD.Helpers.textElement "Dach-Bruttogeschossflaeche" (bedarfswerte_easyDach_Bruttogeschossflaeche v)],
                                                                                 [XSD.Helpers.textElement "Aufsummierte-Bruttogeschossflaeche" (bedarfswerte_easyAufsummierte_Bruttogeschossflaeche v)],
                                                                                 [XSD.Helpers.textElement "Mittlere-Geschosshoehe" (bedarfswerte_easyMittlere_Geschosshoehe v)],
                                                                                 [XSD.Helpers.textElement "Kompaktheit" (XSD.Helpers.renderXsBool (bedarfswerte_easyKompaktheit v))],
                                                                                 [XSD.Helpers.textElement "Deckungsgleichheit" (XSD.Helpers.renderXsBool (bedarfswerte_easyDeckungsgleichheit v))],
                                                                                 [XSD.Helpers.textElement "Fensterflaechenanteil-Nordost-Nord-Nordwest" (bedarfswerte_easyFensterflaechenanteil_Nordost_Nord_Nordwest v)],
                                                                                 [XSD.Helpers.textElement "Fensterflaechenanteil-Gesamt" (bedarfswerte_easyFensterflaechenanteil_Gesamt v)],
                                                                                 [XSD.Helpers.textElement "Dach-transparente-Bauteile-Fensterflaechenanteil" (bedarfswerte_easyDach_transparente_Bauteile_Fensterflaechenanteil v)],
                                                                                 [XSD.Helpers.textElement "Spezielle-Fenstertueren-Flaechenanteil" (bedarfswerte_easySpezielle_Fenstertueren_Flaechenanteil v)],
                                                                                 [XSD.Helpers.textElement "Au\223entueren-Flaechenanteil" (bedarfswerte_easyAußentueren_Flaechenanteil v)],
                                                                                 [XSD.Helpers.textElement "Keine-Anlage-zur-Kuehlung" (XSD.Helpers.renderXsBool (bedarfswerte_easyKeine_Anlage_zur_Kuehlung v))],
                                                                                 [XSD.Helpers.textElement "Anforderung-Waermebruecken-erfuellt" (XSD.Helpers.renderXsBool (bedarfswerte_easyAnforderung_Waermebruecken_erfuellt v))],
                                                                                 [XSD.Helpers.textElement "Gebaeudedichtheit" (XSD.Helpers.renderXsBool (bedarfswerte_easyGebaeudedichtheit v))],
                                                                                 [XSD.Helpers.textElement "Heiz-Warmwassersystem" (bedarfswerte_easyHeiz_Warmwassersystem v)],
                                                                                 [XSD.Helpers.textElement "Lueftungsanlagenanforderungen" (XSD.Helpers.renderXsBool (bedarfswerte_easyLueftungsanlagenanforderungen v))],
                                                                                 [XSD.Helpers.textElement "Waermeschutz-Variante" (bedarfswerte_easyWaermeschutz_Variante v)],
                                                                                 [XSD.Helpers.textElement "Endenergiebedarf" (bedarfswerte_easyEndenergiebedarf v)],
                                                                                 [XSD.Helpers.textElement "Energieeffizienzklasse" (bedarfswerte_easyEnergieeffizienzklasse v)],
                                                                                 [XSD.Helpers.textElement "Primaerenergiebedarf-Ist-Wert" (bedarfswerte_easyPrimaerenergiebedarf_Ist_Wert v)],
                                                                                 [XSD.Helpers.textElement "Primaerenergiebedarf-Anforderungswert" (bedarfswerte_easyPrimaerenergiebedarf_Anforderungswert v)],
                                                                                 [XSD.Helpers.textElement "Energetische-Qualitaet-Ist-Wert" (bedarfswerte_easyEnergetische_Qualitaet_Ist_Wert v)],
                                                                                 [XSD.Helpers.textElement "Energetische-Qualitaet-Anforderungs-Wert" (bedarfswerte_easyEnergetische_Qualitaet_Anforderungs_Wert v)],
                                                                                 [XSD.Helpers.textElement "Sommerlicher-Waermeschutz" (XSD.Helpers.renderXsBool (bedarfswerte_easySommerlicher_Waermeschutz v))],
                                                                                 [XSD.Helpers.textElement "Abminderung-Sonnenschutz" (bedarfswerte_easyAbminderung_Sonnenschutz v)],
                                                                                 maybe [] (\x -> [XSD.Helpers.textElement "Art-der-Nutzung-erneuerbaren-Energie-1" x]) (bedarfswerte_easyArt_der_Nutzung_erneuerbaren_Energie_1 v),
                                                                                 maybe [] (\x -> [XSD.Helpers.textElement "Deckungsanteil-1" x]) (bedarfswerte_easyDeckungsanteil_1 v),
                                                                                 maybe [] (\x -> [XSD.Helpers.textElement "Anteil-der-Pflichterfuellung-1" x]) (bedarfswerte_easyAnteil_der_Pflichterfuellung_1 v),
                                                                                 maybe [] (\x -> [XSD.Helpers.textElement "Art-der-Nutzung-erneuerbaren-Energie-2" x]) (bedarfswerte_easyArt_der_Nutzung_erneuerbaren_Energie_2 v),
                                                                                 maybe [] (\x -> [XSD.Helpers.textElement "Deckungsanteil-2" x]) (bedarfswerte_easyDeckungsanteil_2 v),
                                                                                 maybe [] (\x -> [XSD.Helpers.textElement "Anteil-der-Pflichterfuellung-2" x]) (bedarfswerte_easyAnteil_der_Pflichterfuellung_2 v)])
instance XSD.Helpers.XSDParseable Bedarfswerte_easy
    where {parseXML = parseBedarfswerte_easy;
           renderXML = renderBedarfswerte_easy}
data Bauteil_Opak
    = Bauteil_Opak {bauteil_OpakFlaechenbezeichnung :: T.Text,
                    bauteil_OpakFlaeche :: T.Text,
                    bauteil_OpakU_Wert :: T.Text,
                    bauteil_OpakAusrichtung :: T.Text,
                    bauteil_OpakGrenztAn :: T.Text,
                    bauteil_OpakGlasdach_Lichtband_Lichtkuppel :: Bool,
                    bauteil_OpakVorhangfassade :: Bool}
    deriving (Show, Eq)
parseBauteil_Opak :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation Bauteil_Opak
parseBauteil_Opak el = XSD.Helpers.parseSequenceChildren "Bauteil-Opak" el (((((((Bauteil_Opak <$> XSD.Helpers.seqRequired "Flaechenbezeichnung" Just) <*> XSD.Helpers.seqRequired "Flaeche" Just) <*> XSD.Helpers.seqRequired "U-Wert" Just) <*> XSD.Helpers.seqRequired "Ausrichtung" Just) <*> XSD.Helpers.seqRequired "grenztAn" Just) <*> XSD.Helpers.seqRequired "Glasdach-Lichtband-Lichtkuppel" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Vorhangfassade" XSD.Helpers.parseXsBool)
renderBauteil_Opak :: Bauteil_Opak -> Data.XML.Types.Element
renderBauteil_Opak v = XSD.Helpers.wrapElement "Bauteil-Opak" [XSD.Helpers.textElement "Flaechenbezeichnung" (bauteil_OpakFlaechenbezeichnung v),
                                                               XSD.Helpers.textElement "Flaeche" (bauteil_OpakFlaeche v),
                                                               XSD.Helpers.textElement "U-Wert" (bauteil_OpakU_Wert v),
                                                               XSD.Helpers.textElement "Ausrichtung" (bauteil_OpakAusrichtung v),
                                                               XSD.Helpers.textElement "grenztAn" (bauteil_OpakGrenztAn v),
                                                               XSD.Helpers.textElement "Glasdach-Lichtband-Lichtkuppel" (XSD.Helpers.renderXsBool (bauteil_OpakGlasdach_Lichtband_Lichtkuppel v)),
                                                               XSD.Helpers.textElement "Vorhangfassade" (XSD.Helpers.renderXsBool (bauteil_OpakVorhangfassade v))]
instance XSD.Helpers.XSDParseable Bauteil_Opak
    where {parseXML = parseBauteil_Opak;
           renderXML = renderBauteil_Opak}
data Bauteil_Transparent
    = Bauteil_Transparent {bauteil_TransparentFlaechenbezeichnung :: T.Text,
                           bauteil_TransparentFlaeche :: T.Text,
                           bauteil_TransparentU_Wert :: T.Text,
                           bauteil_TransparentG_Wert :: T.Text,
                           bauteil_TransparentAusrichtung :: T.Text,
                           bauteil_TransparentGlasdach_Lichtband_Lichtkuppel :: Bool,
                           bauteil_TransparentVorhangfassade :: Bool}
    deriving (Show, Eq)
parseBauteil_Transparent :: Data.XML.Types.Element ->
                            XSD.Helpers.Validation Bauteil_Transparent
parseBauteil_Transparent el = XSD.Helpers.parseSequenceChildren "Bauteil-Transparent" el (((((((Bauteil_Transparent <$> XSD.Helpers.seqRequired "Flaechenbezeichnung" Just) <*> XSD.Helpers.seqRequired "Flaeche" Just) <*> XSD.Helpers.seqRequired "U-Wert" Just) <*> XSD.Helpers.seqRequired "g-Wert" Just) <*> XSD.Helpers.seqRequired "Ausrichtung" Just) <*> XSD.Helpers.seqRequired "Glasdach-Lichtband-Lichtkuppel" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Vorhangfassade" XSD.Helpers.parseXsBool)
renderBauteil_Transparent :: Bauteil_Transparent ->
                             Data.XML.Types.Element
renderBauteil_Transparent v = XSD.Helpers.wrapElement "Bauteil-Transparent" [XSD.Helpers.textElement "Flaechenbezeichnung" (bauteil_TransparentFlaechenbezeichnung v),
                                                                             XSD.Helpers.textElement "Flaeche" (bauteil_TransparentFlaeche v),
                                                                             XSD.Helpers.textElement "U-Wert" (bauteil_TransparentU_Wert v),
                                                                             XSD.Helpers.textElement "g-Wert" (bauteil_TransparentG_Wert v),
                                                                             XSD.Helpers.textElement "Ausrichtung" (bauteil_TransparentAusrichtung v),
                                                                             XSD.Helpers.textElement "Glasdach-Lichtband-Lichtkuppel" (XSD.Helpers.renderXsBool (bauteil_TransparentGlasdach_Lichtband_Lichtkuppel v)),
                                                                             XSD.Helpers.textElement "Vorhangfassade" (XSD.Helpers.renderXsBool (bauteil_TransparentVorhangfassade v))]
instance XSD.Helpers.XSDParseable Bauteil_Transparent
    where {parseXML = parseBauteil_Transparent;
           renderXML = renderBauteil_Transparent}
data Bauteil_Dach
    = Bauteil_Dach {bauteil_DachFlaechenbezeichnung :: T.Text,
                    bauteil_DachFlaeche :: T.Text,
                    bauteil_DachU_Wert :: T.Text}
    deriving (Show, Eq)
parseBauteil_Dach :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation Bauteil_Dach
parseBauteil_Dach el = XSD.Helpers.parseSequenceChildren "Bauteil-Dach" el (((Bauteil_Dach <$> XSD.Helpers.seqRequired "Flaechenbezeichnung" Just) <*> XSD.Helpers.seqRequired "Flaeche" Just) <*> XSD.Helpers.seqRequired "U-Wert" Just)
renderBauteil_Dach :: Bauteil_Dach -> Data.XML.Types.Element
renderBauteil_Dach v = XSD.Helpers.wrapElement "Bauteil-Dach" [XSD.Helpers.textElement "Flaechenbezeichnung" (bauteil_DachFlaechenbezeichnung v),
                                                               XSD.Helpers.textElement "Flaeche" (bauteil_DachFlaeche v),
                                                               XSD.Helpers.textElement "U-Wert" (bauteil_DachU_Wert v)]
instance XSD.Helpers.XSDParseable Bauteil_Dach
    where {parseXML = parseBauteil_Dach;
           renderXML = renderBauteil_Dach}
data Heizsystem
    = Heizsystem {heizsystemWaermeerzeuger_Bauweise_18599 :: T.Text,
                  heizsystemNennleistung :: T.Text,
                  heizsystemWaermeerzeuger_Baujahr :: T.Text,
                  heizsystemAnzahl_baugleiche :: T.Text,
                  heizsystemEnergietraeger :: T.Text,
                  heizsystemPrimaerenergiefaktor :: T.Text,
                  heizsystemEmissionsfaktor :: T.Text}
    deriving (Show, Eq)
parseHeizsystem :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation Heizsystem
parseHeizsystem el = XSD.Helpers.parseSequenceChildren "Heizsystem" el (((((((Heizsystem <$> XSD.Helpers.seqRequired "Waermeerzeuger-Bauweise-18599" Just) <*> XSD.Helpers.seqRequired "Nennleistung" Just) <*> XSD.Helpers.seqRequired "Waermeerzeuger-Baujahr" Just) <*> XSD.Helpers.seqRequired "Anzahl-baugleiche" Just) <*> XSD.Helpers.seqRequired "Energietraeger" Just) <*> XSD.Helpers.seqRequired "Primaerenergiefaktor" Just) <*> XSD.Helpers.seqRequired "Emissionsfaktor" Just)
renderHeizsystem :: Heizsystem -> Data.XML.Types.Element
renderHeizsystem v = XSD.Helpers.wrapElement "Heizsystem" [XSD.Helpers.textElement "Waermeerzeuger-Bauweise-18599" (heizsystemWaermeerzeuger_Bauweise_18599 v),
                                                           XSD.Helpers.textElement "Nennleistung" (heizsystemNennleistung v),
                                                           XSD.Helpers.textElement "Waermeerzeuger-Baujahr" (heizsystemWaermeerzeuger_Baujahr v),
                                                           XSD.Helpers.textElement "Anzahl-baugleiche" (heizsystemAnzahl_baugleiche v),
                                                           XSD.Helpers.textElement "Energietraeger" (heizsystemEnergietraeger v),
                                                           XSD.Helpers.textElement "Primaerenergiefaktor" (heizsystemPrimaerenergiefaktor v),
                                                           XSD.Helpers.textElement "Emissionsfaktor" (heizsystemEmissionsfaktor v)]
instance XSD.Helpers.XSDParseable Heizsystem
    where {parseXML = parseHeizsystem; renderXML = renderHeizsystem}
data Warmwasserbereitungssystem
    = Warmwasserbereitungssystem {warmwasserbereitungssystemTrinkwarmwassererzeuger_Bauweise_18599 :: T.Text,
                                  warmwasserbereitungssystemTrinkwarmwassererzeuger_Baujahr :: T.Text,
                                  warmwasserbereitungssystemAnzahl_baugleiche :: T.Text}
    deriving (Show, Eq)
parseWarmwasserbereitungssystem :: Data.XML.Types.Element ->
                                   XSD.Helpers.Validation Warmwasserbereitungssystem
parseWarmwasserbereitungssystem el = XSD.Helpers.parseSequenceChildren "Warmwasserbereitungssystem" el (((Warmwasserbereitungssystem <$> XSD.Helpers.seqRequired "Trinkwarmwassererzeuger-Bauweise-18599" Just) <*> XSD.Helpers.seqRequired "Trinkwarmwassererzeuger-Baujahr" Just) <*> XSD.Helpers.seqRequired "Anzahl-baugleiche" Just)
renderWarmwasserbereitungssystem :: Warmwasserbereitungssystem ->
                                    Data.XML.Types.Element
renderWarmwasserbereitungssystem v = XSD.Helpers.wrapElement "Warmwasserbereitungssystem" [XSD.Helpers.textElement "Trinkwarmwassererzeuger-Bauweise-18599" (warmwasserbereitungssystemTrinkwarmwassererzeuger_Bauweise_18599 v),
                                                                                           XSD.Helpers.textElement "Trinkwarmwassererzeuger-Baujahr" (warmwasserbereitungssystemTrinkwarmwassererzeuger_Baujahr v),
                                                                                           XSD.Helpers.textElement "Anzahl-baugleiche" (warmwasserbereitungssystemAnzahl_baugleiche v)]
instance XSD.Helpers.XSDParseable Warmwasserbereitungssystem
    where {parseXML = parseWarmwasserbereitungssystem;
           renderXML = renderWarmwasserbereitungssystem}
data Energietraeger_Liste
    = Energietraeger_Liste {energietraeger_ListeEnergietraegerbezeichnung :: T.Text,
                            energietraeger_ListePrimaerenergiefaktor :: T.Text,
                            energietraeger_ListeEndenergiebedarf_Heizung_spezifisch :: T.Text,
                            energietraeger_ListeEndenergiebedarf_Kuehlung_Befeuchtung_spezifisch :: T.Text,
                            energietraeger_ListeEndenergiebedarf_Trinkwarmwasser_spezifisch :: T.Text,
                            energietraeger_ListeEndenergiebedarf_Beleuchtung_spezifisch :: T.Text,
                            energietraeger_ListeEndenergiebedarf_Lueftung_spezifisch :: T.Text,
                            energietraeger_ListeEndenergiebedarf_Energietraeger_Gesamtgebaeude_spezifisch :: T.Text}
    deriving (Show, Eq)
parseEnergietraeger_Liste :: Data.XML.Types.Element ->
                             XSD.Helpers.Validation Energietraeger_Liste
parseEnergietraeger_Liste el = XSD.Helpers.parseSequenceChildren "Energietraeger-Liste" el ((((((((Energietraeger_Liste <$> XSD.Helpers.seqRequired "Energietraegerbezeichnung" Just) <*> XSD.Helpers.seqRequired "Primaerenergiefaktor" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Heizung-spezifisch" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Kuehlung-Befeuchtung-spezifisch" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Trinkwarmwasser-spezifisch" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Beleuchtung-spezifisch" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Lueftung-spezifisch" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Energietraeger-Gesamtgebaeude-spezifisch" Just)
renderEnergietraeger_Liste :: Energietraeger_Liste ->
                              Data.XML.Types.Element
renderEnergietraeger_Liste v = XSD.Helpers.wrapElement "Energietraeger-Liste" [XSD.Helpers.textElement "Energietraegerbezeichnung" (energietraeger_ListeEnergietraegerbezeichnung v),
                                                                               XSD.Helpers.textElement "Primaerenergiefaktor" (energietraeger_ListePrimaerenergiefaktor v),
                                                                               XSD.Helpers.textElement "Endenergiebedarf-Heizung-spezifisch" (energietraeger_ListeEndenergiebedarf_Heizung_spezifisch v),
                                                                               XSD.Helpers.textElement "Endenergiebedarf-Kuehlung-Befeuchtung-spezifisch" (energietraeger_ListeEndenergiebedarf_Kuehlung_Befeuchtung_spezifisch v),
                                                                               XSD.Helpers.textElement "Endenergiebedarf-Trinkwarmwasser-spezifisch" (energietraeger_ListeEndenergiebedarf_Trinkwarmwasser_spezifisch v),
                                                                               XSD.Helpers.textElement "Endenergiebedarf-Beleuchtung-spezifisch" (energietraeger_ListeEndenergiebedarf_Beleuchtung_spezifisch v),
                                                                               XSD.Helpers.textElement "Endenergiebedarf-Lueftung-spezifisch" (energietraeger_ListeEndenergiebedarf_Lueftung_spezifisch v),
                                                                               XSD.Helpers.textElement "Endenergiebedarf-Energietraeger-Gesamtgebaeude-spezifisch" (energietraeger_ListeEndenergiebedarf_Energietraeger_Gesamtgebaeude_spezifisch v)]
instance XSD.Helpers.XSDParseable Energietraeger_Liste
    where {parseXML = parseEnergietraeger_Liste;
           renderXML = renderEnergietraeger_Liste}
data Angaben_erneuerbare_Energien_65EE_Regel
    = Angaben_erneuerbare_Energien_65EE_Regel {angaben_erneuerbare_Energien_65EE_RegelWaermeerzeuger_Bauweise_18599 :: T.Text,
                                               angaben_erneuerbare_Energien_65EE_RegelArt_der_Nutzung_erneuerbaren_Energie :: T.Text,
                                               angaben_erneuerbare_Energien_65EE_RegelDeckungsanteil :: T.Text,
                                               angaben_erneuerbare_Energien_65EE_RegelAnteil_der_Pflichterfuellung_Anlage :: T.Text,
                                               angaben_erneuerbare_Energien_65EE_RegelAnteil_der_Pflichterfuellung_Gesamt :: T.Text}
    deriving (Show, Eq)
parseAngaben_erneuerbare_Energien_65EE_Regel :: Data.XML.Types.Element ->
                                                XSD.Helpers.Validation Angaben_erneuerbare_Energien_65EE_Regel
parseAngaben_erneuerbare_Energien_65EE_Regel el = XSD.Helpers.parseSequenceChildren "Angaben-erneuerbare-Energien-65EE-Regel" el (((((Angaben_erneuerbare_Energien_65EE_Regel <$> XSD.Helpers.seqRequired "Waermeerzeuger-Bauweise-18599" Just) <*> XSD.Helpers.seqRequired "Art-der-Nutzung-erneuerbaren-Energie" Just) <*> XSD.Helpers.seqRequired "Deckungsanteil" Just) <*> XSD.Helpers.seqRequired "Anteil-der-Pflichterfuellung-Anlage" Just) <*> XSD.Helpers.seqRequired "Anteil-der-Pflichterfuellung-Gesamt" Just)
renderAngaben_erneuerbare_Energien_65EE_Regel :: Angaben_erneuerbare_Energien_65EE_Regel ->
                                                 Data.XML.Types.Element
renderAngaben_erneuerbare_Energien_65EE_Regel v = XSD.Helpers.wrapElement "Angaben-erneuerbare-Energien-65EE-Regel" [XSD.Helpers.textElement "Waermeerzeuger-Bauweise-18599" (angaben_erneuerbare_Energien_65EE_RegelWaermeerzeuger_Bauweise_18599 v),
                                                                                                                     XSD.Helpers.textElement "Art-der-Nutzung-erneuerbaren-Energie" (angaben_erneuerbare_Energien_65EE_RegelArt_der_Nutzung_erneuerbaren_Energie v),
                                                                                                                     XSD.Helpers.textElement "Deckungsanteil" (angaben_erneuerbare_Energien_65EE_RegelDeckungsanteil v),
                                                                                                                     XSD.Helpers.textElement "Anteil-der-Pflichterfuellung-Anlage" (angaben_erneuerbare_Energien_65EE_RegelAnteil_der_Pflichterfuellung_Anlage v),
                                                                                                                     XSD.Helpers.textElement "Anteil-der-Pflichterfuellung-Gesamt" (angaben_erneuerbare_Energien_65EE_RegelAnteil_der_Pflichterfuellung_Gesamt v)]
instance XSD.Helpers.XSDParseable Angaben_erneuerbare_Energien_65EE_Regel
    where {parseXML = parseAngaben_erneuerbare_Energien_65EE_Regel;
           renderXML = renderAngaben_erneuerbare_Energien_65EE_Regel}
data Angaben_erneuerbare_Energien_keine_65EE_Regel
    = Angaben_erneuerbare_Energien_keine_65EE_Regel {angaben_erneuerbare_Energien_keine_65EE_RegelWaermeerzeuger_Bauweise_18599 :: T.Text,
                                                     angaben_erneuerbare_Energien_keine_65EE_RegelArt_der_Nutzung_erneuerbaren_Energie :: T.Text,
                                                     angaben_erneuerbare_Energien_keine_65EE_RegelAnteil_EE_Anlage :: T.Text}
    deriving (Show, Eq)
parseAngaben_erneuerbare_Energien_keine_65EE_Regel :: Data.XML.Types.Element ->
                                                      XSD.Helpers.Validation Angaben_erneuerbare_Energien_keine_65EE_Regel
parseAngaben_erneuerbare_Energien_keine_65EE_Regel el = XSD.Helpers.parseSequenceChildren "Angaben-erneuerbare-Energien-keine-65EE-Regel" el (((Angaben_erneuerbare_Energien_keine_65EE_Regel <$> XSD.Helpers.seqRequired "Waermeerzeuger-Bauweise-18599" Just) <*> XSD.Helpers.seqRequired "Art-der-Nutzung-erneuerbaren-Energie" Just) <*> XSD.Helpers.seqRequired "Anteil-EE-Anlage" Just)
renderAngaben_erneuerbare_Energien_keine_65EE_Regel :: Angaben_erneuerbare_Energien_keine_65EE_Regel ->
                                                       Data.XML.Types.Element
renderAngaben_erneuerbare_Energien_keine_65EE_Regel v = XSD.Helpers.wrapElement "Angaben-erneuerbare-Energien-keine-65EE-Regel" [XSD.Helpers.textElement "Waermeerzeuger-Bauweise-18599" (angaben_erneuerbare_Energien_keine_65EE_RegelWaermeerzeuger_Bauweise_18599 v),
                                                                                                                                 XSD.Helpers.textElement "Art-der-Nutzung-erneuerbaren-Energie" (angaben_erneuerbare_Energien_keine_65EE_RegelArt_der_Nutzung_erneuerbaren_Energie v),
                                                                                                                                 XSD.Helpers.textElement "Anteil-EE-Anlage" (angaben_erneuerbare_Energien_keine_65EE_RegelAnteil_EE_Anlage v)]
instance XSD.Helpers.XSDParseable Angaben_erneuerbare_Energien_keine_65EE_Regel
    where {parseXML = parseAngaben_erneuerbare_Energien_keine_65EE_Regel;
           renderXML = renderAngaben_erneuerbare_Energien_keine_65EE_Regel}
data Zusaetzliche_Verbrauchsdaten
    = Zusaetzliche_Verbrauchsdaten {zusaetzliche_VerbrauchsdatenFlaechenermittlung_AN_aus_Wohnflaeche :: Bool,
                                    zusaetzliche_VerbrauchsdatenWohnflaeche :: (Maybe T.Text),
                                    zusaetzliche_VerbrauchsdatenKeller_beheizt :: (Maybe T.Text),
                                    zusaetzliche_VerbrauchsdatenEnergietraegers :: [Energietraeger],
                                    zusaetzliche_VerbrauchsdatenLeerstandszuschlag_Heizung :: Leerstandszuschlag_Heizung,
                                    zusaetzliche_VerbrauchsdatenLeerstandszuschlag_Warmwasser :: Leerstandszuschlag_Warmwasser,
                                    zusaetzliche_VerbrauchsdatenWarmwasserzuschlag :: (Maybe Warmwasserzuschlag),
                                    zusaetzliche_VerbrauchsdatenKuehlzuschlag :: (Maybe Kuehlzuschlag),
                                    zusaetzliche_VerbrauchsdatenMittlerer_Endenergieverbrauch :: T.Text,
                                    zusaetzliche_VerbrauchsdatenMittlerer_Primaerenergieverbrauch :: T.Text,
                                    zusaetzliche_VerbrauchsdatenEnergieeffizienzklasse :: T.Text}
    deriving (Show, Eq)
parseZusaetzliche_Verbrauchsdaten :: Data.XML.Types.Element ->
                                     XSD.Helpers.Validation Zusaetzliche_Verbrauchsdaten
parseZusaetzliche_Verbrauchsdaten el = XSD.Helpers.parseSequenceChildren "Zusaetzliche-Verbrauchsdaten" el (((((((((((Zusaetzliche_Verbrauchsdaten <$> XSD.Helpers.seqRequired "Flaechenermittlung-AN-aus-Wohnflaeche" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Wohnflaeche" Just) <*> XSD.Helpers.seqOptional "Keller-beheizt" Just) <*> XSD.Helpers.seqListComplex "Energietraeger" parseEnergietraeger) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-Heizung" parseLeerstandszuschlag_Heizung) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-Warmwasser" parseLeerstandszuschlag_Warmwasser) <*> XSD.Helpers.seqOptionalComplex "Warmwasserzuschlag" parseWarmwasserzuschlag) <*> XSD.Helpers.seqOptionalComplex "Kuehlzuschlag" parseKuehlzuschlag) <*> XSD.Helpers.seqRequired "Mittlerer-Endenergieverbrauch" Just) <*> XSD.Helpers.seqRequired "Mittlerer-Primaerenergieverbrauch" Just) <*> XSD.Helpers.seqRequired "Energieeffizienzklasse" Just)
renderZusaetzliche_Verbrauchsdaten :: Zusaetzliche_Verbrauchsdaten ->
                                      Data.XML.Types.Element
renderZusaetzliche_Verbrauchsdaten v = XSD.Helpers.wrapElement "Zusaetzliche-Verbrauchsdaten" (concat [[XSD.Helpers.textElement "Flaechenermittlung-AN-aus-Wohnflaeche" (XSD.Helpers.renderXsBool (zusaetzliche_VerbrauchsdatenFlaechenermittlung_AN_aus_Wohnflaeche v))],
                                                                                                       maybe [] (\x -> [XSD.Helpers.textElement "Wohnflaeche" x]) (zusaetzliche_VerbrauchsdatenWohnflaeche v),
                                                                                                       maybe [] (\x -> [XSD.Helpers.textElement "Keller-beheizt" x]) (zusaetzliche_VerbrauchsdatenKeller_beheizt v),
                                                                                                       map renderEnergietraeger (zusaetzliche_VerbrauchsdatenEnergietraegers v),
                                                                                                       [renderLeerstandszuschlag_Heizung (zusaetzliche_VerbrauchsdatenLeerstandszuschlag_Heizung v)],
                                                                                                       [renderLeerstandszuschlag_Warmwasser (zusaetzliche_VerbrauchsdatenLeerstandszuschlag_Warmwasser v)],
                                                                                                       maybe [] (\x -> [renderWarmwasserzuschlag x]) (zusaetzliche_VerbrauchsdatenWarmwasserzuschlag v),
                                                                                                       maybe [] (\x -> [renderKuehlzuschlag x]) (zusaetzliche_VerbrauchsdatenKuehlzuschlag v),
                                                                                                       [XSD.Helpers.textElement "Mittlerer-Endenergieverbrauch" (zusaetzliche_VerbrauchsdatenMittlerer_Endenergieverbrauch v)],
                                                                                                       [XSD.Helpers.textElement "Mittlerer-Primaerenergieverbrauch" (zusaetzliche_VerbrauchsdatenMittlerer_Primaerenergieverbrauch v)],
                                                                                                       [XSD.Helpers.textElement "Energieeffizienzklasse" (zusaetzliche_VerbrauchsdatenEnergieeffizienzklasse v)]])
instance XSD.Helpers.XSDParseable Zusaetzliche_Verbrauchsdaten
    where {parseXML = parseZusaetzliche_Verbrauchsdaten;
           renderXML = renderZusaetzliche_Verbrauchsdaten}
data Bedarfswerte_18599
    = Bedarfswerte_18599 {bedarfswerte_18599Wohngebaeude_Anbaugrad :: T.Text,
                          bedarfswerte_18599Bruttovolumen :: T.Text,
                          bedarfswerte_18599Durchschnittliche_Geschosshoehe :: T.Text,
                          bedarfswerte_18599Bauteil_Opaks :: [Bauteil_Opak],
                          bedarfswerte_18599Bauteil_Transparents :: [Bauteil_Transparent],
                          bedarfswerte_18599Bauteil_Dachs :: [Bauteil_Dach],
                          bedarfswerte_18599Waermebrueckenzuschlag :: T.Text,
                          bedarfswerte_18599Transmissionswaermesenken :: T.Text,
                          bedarfswerte_18599Luftdichtheit :: T.Text,
                          bedarfswerte_18599Lueftungswaermesenken :: T.Text,
                          bedarfswerte_18599Waermequellen_durch_solare_Einstrahlung :: T.Text,
                          bedarfswerte_18599Interne_Waermequellen :: T.Text,
                          bedarfswerte_18599Heizsystems :: [Heizsystem],
                          bedarfswerte_18599Pufferspeicher_Nenninhalt :: T.Text,
                          bedarfswerte_18599Auslegungstemperatur :: T.Text,
                          bedarfswerte_18599Heizsystem_innerhalb_Huelle :: Bool,
                          bedarfswerte_18599Warmwasserbereitungssystems :: [Warmwasserbereitungssystem],
                          bedarfswerte_18599Trinkwarmwasserspeicher_Nenninhalt :: T.Text,
                          bedarfswerte_18599Trinkwarmwasserverteilung_Zirkulation :: Bool,
                          bedarfswerte_18599Vereinfachte_Datenaufnahme :: Bool,
                          bedarfswerte_18599Spezifischer_Transmissionswaermetransferkoeffizient_Ist :: T.Text,
                          bedarfswerte_18599Spezifischer_Transmissionswaermetransferkoeffizient_Hoechstwert :: (Maybe T.Text),
                          bedarfswerte_18599Angerechneter_lokaler_erneuerbarer_Strom :: (Maybe T.Text),
                          bedarfswerte_18599Innovationsklausel :: Bool,
                          bedarfswerte_18599Quartiersregelung :: Bool,
                          bedarfswerte_18599Primaerenergiebedarf_Hoechstwert_Bestand :: T.Text,
                          bedarfswerte_18599Endenergiebedarf_Hoechstwert_Bestand :: (Maybe T.Text),
                          bedarfswerte_18599Treibhausgasemissionen_Hoechstwert_Bestand :: (Maybe T.Text),
                          bedarfswerte_18599Primaerenergiebedarf_Hoechstwert_Neubau :: (Maybe T.Text),
                          bedarfswerte_18599Endenergiebedarf_Hoechstwert_Neubau :: (Maybe T.Text),
                          bedarfswerte_18599Treibhausgasemissionen_Hoechstwert_Neubau :: (Maybe T.Text),
                          bedarfswerte_18599Energietraeger_Listes :: [Energietraeger_Liste],
                          bedarfswerte_18599Endenergiebedarf_Waerme_AN :: T.Text,
                          bedarfswerte_18599Endenergiebedarf_Hilfsenergie_AN :: T.Text,
                          bedarfswerte_18599Endenergiebedarf_Gesamt :: T.Text,
                          bedarfswerte_18599Primaerenergiebedarf_AN :: T.Text,
                          bedarfswerte_18599Energieeffizienzklasse :: T.Text,
                          bedarfswerte_18599Anteil_an_Waermeenergiebedarf_Berechnung :: Bool,
                          bedarfswerte_18599Weitere_Eintraege_und_Erlaeuterungen_in_der_Anlage :: Bool,
                          bedarfswerte_18599Angaben_erneuerbare_Energien_65EE_Regels :: [Angaben_erneuerbare_Energien_65EE_Regel],
                          bedarfswerte_18599Angaben_erneuerbare_Energien_keine_65EE_Regels :: [Angaben_erneuerbare_Energien_keine_65EE_Regel],
                          bedarfswerte_18599Spezifischer_Transmissionswaermetransferkoeffizient_verschaerft :: (Maybe T.Text),
                          bedarfswerte_18599Sommerlicher_Waermeschutz :: (Maybe T.Text),
                          bedarfswerte_18599Treibhausgasemissionen_Zusaetzliche_Verbrauchsdaten :: (Maybe T.Text),
                          bedarfswerte_18599Zusaetzliche_Verbrauchsdaten :: (Maybe Zusaetzliche_Verbrauchsdaten)}
    deriving (Show, Eq)
parseBedarfswerte_18599 :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation Bedarfswerte_18599
parseBedarfswerte_18599 el = XSD.Helpers.parseSequenceChildren "Bedarfswerte-18599" el (((((((((((((((((((((((((((((((((((((((((((((Bedarfswerte_18599 <$> XSD.Helpers.seqRequired "Wohngebaeude-Anbaugrad" Just) <*> XSD.Helpers.seqRequired "Bruttovolumen" Just) <*> XSD.Helpers.seqRequired "durchschnittliche-Geschosshoehe" Just) <*> XSD.Helpers.seqListComplex "Bauteil-Opak" parseBauteil_Opak) <*> XSD.Helpers.seqOptionalListComplex "Bauteil-Transparent" parseBauteil_Transparent) <*> XSD.Helpers.seqOptionalListComplex "Bauteil-Dach" parseBauteil_Dach) <*> XSD.Helpers.seqRequired "Waermebrueckenzuschlag" Just) <*> XSD.Helpers.seqRequired "Transmissionswaermesenken" Just) <*> XSD.Helpers.seqRequired "Luftdichtheit" Just) <*> XSD.Helpers.seqRequired "Lueftungswaermesenken" Just) <*> XSD.Helpers.seqRequired "Waermequellen-durch-solare-Einstrahlung" Just) <*> XSD.Helpers.seqRequired "Interne-Waermequellen" Just) <*> XSD.Helpers.seqListComplex "Heizsystem" parseHeizsystem) <*> XSD.Helpers.seqRequired "Pufferspeicher-Nenninhalt" Just) <*> XSD.Helpers.seqRequired "Auslegungstemperatur" Just) <*> XSD.Helpers.seqRequired "Heizsystem-innerhalb-Huelle" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqListComplex "Warmwasserbereitungssystem" parseWarmwasserbereitungssystem) <*> XSD.Helpers.seqRequired "Trinkwarmwasserspeicher-Nenninhalt" Just) <*> XSD.Helpers.seqRequired "Trinkwarmwasserverteilung-Zirkulation" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Vereinfachte-Datenaufnahme" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "spezifischer-Transmissionswaermetransferkoeffizient-Ist" Just) <*> XSD.Helpers.seqOptional "spezifischer-Transmissionswaermetransferkoeffizient-Hoechstwert" Just) <*> XSD.Helpers.seqOptional "angerechneter-lokaler-erneuerbarer-Strom" Just) <*> XSD.Helpers.seqRequired "Innovationsklausel" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Quartiersregelung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Hoechstwert-Bestand" Just) <*> XSD.Helpers.seqOptional "Endenergiebedarf-Hoechstwert-Bestand" Just) <*> XSD.Helpers.seqOptional "Treibhausgasemissionen-Hoechstwert-Bestand" Just) <*> XSD.Helpers.seqOptional "Primaerenergiebedarf-Hoechstwert-Neubau" Just) <*> XSD.Helpers.seqOptional "Endenergiebedarf-Hoechstwert-Neubau" Just) <*> XSD.Helpers.seqOptional "Treibhausgasemissionen-Hoechstwert-Neubau" Just) <*> XSD.Helpers.seqListComplex "Energietraeger-Liste" parseEnergietraeger_Liste) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Waerme-AN" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Hilfsenergie-AN" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Gesamt" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-AN" Just) <*> XSD.Helpers.seqRequired "Energieeffizienzklasse" Just) <*> XSD.Helpers.seqRequired "Anteil-an-Waermeenergiebedarf-Berechnung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Weitere-Eintraege-und-Erlaeuterungen-in-der-Anlage" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptionalListComplex "Angaben-erneuerbare-Energien-65EE-Regel" parseAngaben_erneuerbare_Energien_65EE_Regel) <*> XSD.Helpers.seqOptionalListComplex "Angaben-erneuerbare-Energien-keine-65EE-Regel" parseAngaben_erneuerbare_Energien_keine_65EE_Regel) <*> XSD.Helpers.seqOptional "spezifischer-Transmissionswaermetransferkoeffizient-verschaerft" Just) <*> XSD.Helpers.seqOptional "Sommerlicher-Waermeschutz" Just) <*> XSD.Helpers.seqOptional "Treibhausgasemissionen-Zusaetzliche-Verbrauchsdaten" Just) <*> XSD.Helpers.seqOptionalComplex "Zusaetzliche-Verbrauchsdaten" parseZusaetzliche_Verbrauchsdaten)
renderBedarfswerte_18599 :: Bedarfswerte_18599 ->
                            Data.XML.Types.Element
renderBedarfswerte_18599 v = XSD.Helpers.wrapElement "Bedarfswerte-18599" (concat [[XSD.Helpers.textElement "Wohngebaeude-Anbaugrad" (bedarfswerte_18599Wohngebaeude_Anbaugrad v)],
                                                                                   [XSD.Helpers.textElement "Bruttovolumen" (bedarfswerte_18599Bruttovolumen v)],
                                                                                   [XSD.Helpers.textElement "durchschnittliche-Geschosshoehe" (bedarfswerte_18599Durchschnittliche_Geschosshoehe v)],
                                                                                   map renderBauteil_Opak (bedarfswerte_18599Bauteil_Opaks v),
                                                                                   map renderBauteil_Transparent (bedarfswerte_18599Bauteil_Transparents v),
                                                                                   map renderBauteil_Dach (bedarfswerte_18599Bauteil_Dachs v),
                                                                                   [XSD.Helpers.textElement "Waermebrueckenzuschlag" (bedarfswerte_18599Waermebrueckenzuschlag v)],
                                                                                   [XSD.Helpers.textElement "Transmissionswaermesenken" (bedarfswerte_18599Transmissionswaermesenken v)],
                                                                                   [XSD.Helpers.textElement "Luftdichtheit" (bedarfswerte_18599Luftdichtheit v)],
                                                                                   [XSD.Helpers.textElement "Lueftungswaermesenken" (bedarfswerte_18599Lueftungswaermesenken v)],
                                                                                   [XSD.Helpers.textElement "Waermequellen-durch-solare-Einstrahlung" (bedarfswerte_18599Waermequellen_durch_solare_Einstrahlung v)],
                                                                                   [XSD.Helpers.textElement "Interne-Waermequellen" (bedarfswerte_18599Interne_Waermequellen v)],
                                                                                   map renderHeizsystem (bedarfswerte_18599Heizsystems v),
                                                                                   [XSD.Helpers.textElement "Pufferspeicher-Nenninhalt" (bedarfswerte_18599Pufferspeicher_Nenninhalt v)],
                                                                                   [XSD.Helpers.textElement "Auslegungstemperatur" (bedarfswerte_18599Auslegungstemperatur v)],
                                                                                   [XSD.Helpers.textElement "Heizsystem-innerhalb-Huelle" (XSD.Helpers.renderXsBool (bedarfswerte_18599Heizsystem_innerhalb_Huelle v))],
                                                                                   map renderWarmwasserbereitungssystem (bedarfswerte_18599Warmwasserbereitungssystems v),
                                                                                   [XSD.Helpers.textElement "Trinkwarmwasserspeicher-Nenninhalt" (bedarfswerte_18599Trinkwarmwasserspeicher_Nenninhalt v)],
                                                                                   [XSD.Helpers.textElement "Trinkwarmwasserverteilung-Zirkulation" (XSD.Helpers.renderXsBool (bedarfswerte_18599Trinkwarmwasserverteilung_Zirkulation v))],
                                                                                   [XSD.Helpers.textElement "Vereinfachte-Datenaufnahme" (XSD.Helpers.renderXsBool (bedarfswerte_18599Vereinfachte_Datenaufnahme v))],
                                                                                   [XSD.Helpers.textElement "spezifischer-Transmissionswaermetransferkoeffizient-Ist" (bedarfswerte_18599Spezifischer_Transmissionswaermetransferkoeffizient_Ist v)],
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "spezifischer-Transmissionswaermetransferkoeffizient-Hoechstwert" x]) (bedarfswerte_18599Spezifischer_Transmissionswaermetransferkoeffizient_Hoechstwert v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "angerechneter-lokaler-erneuerbarer-Strom" x]) (bedarfswerte_18599Angerechneter_lokaler_erneuerbarer_Strom v),
                                                                                   [XSD.Helpers.textElement "Innovationsklausel" (XSD.Helpers.renderXsBool (bedarfswerte_18599Innovationsklausel v))],
                                                                                   [XSD.Helpers.textElement "Quartiersregelung" (XSD.Helpers.renderXsBool (bedarfswerte_18599Quartiersregelung v))],
                                                                                   [XSD.Helpers.textElement "Primaerenergiebedarf-Hoechstwert-Bestand" (bedarfswerte_18599Primaerenergiebedarf_Hoechstwert_Bestand v)],
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Endenergiebedarf-Hoechstwert-Bestand" x]) (bedarfswerte_18599Endenergiebedarf_Hoechstwert_Bestand v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Treibhausgasemissionen-Hoechstwert-Bestand" x]) (bedarfswerte_18599Treibhausgasemissionen_Hoechstwert_Bestand v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Primaerenergiebedarf-Hoechstwert-Neubau" x]) (bedarfswerte_18599Primaerenergiebedarf_Hoechstwert_Neubau v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Endenergiebedarf-Hoechstwert-Neubau" x]) (bedarfswerte_18599Endenergiebedarf_Hoechstwert_Neubau v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Treibhausgasemissionen-Hoechstwert-Neubau" x]) (bedarfswerte_18599Treibhausgasemissionen_Hoechstwert_Neubau v),
                                                                                   map renderEnergietraeger_Liste (bedarfswerte_18599Energietraeger_Listes v),
                                                                                   [XSD.Helpers.textElement "Endenergiebedarf-Waerme-AN" (bedarfswerte_18599Endenergiebedarf_Waerme_AN v)],
                                                                                   [XSD.Helpers.textElement "Endenergiebedarf-Hilfsenergie-AN" (bedarfswerte_18599Endenergiebedarf_Hilfsenergie_AN v)],
                                                                                   [XSD.Helpers.textElement "Endenergiebedarf-Gesamt" (bedarfswerte_18599Endenergiebedarf_Gesamt v)],
                                                                                   [XSD.Helpers.textElement "Primaerenergiebedarf-AN" (bedarfswerte_18599Primaerenergiebedarf_AN v)],
                                                                                   [XSD.Helpers.textElement "Energieeffizienzklasse" (bedarfswerte_18599Energieeffizienzklasse v)],
                                                                                   [XSD.Helpers.textElement "Anteil-an-Waermeenergiebedarf-Berechnung" (XSD.Helpers.renderXsBool (bedarfswerte_18599Anteil_an_Waermeenergiebedarf_Berechnung v))],
                                                                                   [XSD.Helpers.textElement "Weitere-Eintraege-und-Erlaeuterungen-in-der-Anlage" (XSD.Helpers.renderXsBool (bedarfswerte_18599Weitere_Eintraege_und_Erlaeuterungen_in_der_Anlage v))],
                                                                                   map renderAngaben_erneuerbare_Energien_65EE_Regel (bedarfswerte_18599Angaben_erneuerbare_Energien_65EE_Regels v),
                                                                                   map renderAngaben_erneuerbare_Energien_keine_65EE_Regel (bedarfswerte_18599Angaben_erneuerbare_Energien_keine_65EE_Regels v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "spezifischer-Transmissionswaermetransferkoeffizient-verschaerft" x]) (bedarfswerte_18599Spezifischer_Transmissionswaermetransferkoeffizient_verschaerft v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Sommerlicher-Waermeschutz" x]) (bedarfswerte_18599Sommerlicher_Waermeschutz v),
                                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Treibhausgasemissionen-Zusaetzliche-Verbrauchsdaten" x]) (bedarfswerte_18599Treibhausgasemissionen_Zusaetzliche_Verbrauchsdaten v),
                                                                                   maybe [] (\x -> [renderZusaetzliche_Verbrauchsdaten x]) (bedarfswerte_18599Zusaetzliche_Verbrauchsdaten v)])
instance XSD.Helpers.XSDParseable Bedarfswerte_18599
    where {parseXML = parseBedarfswerte_18599;
           renderXML = renderBedarfswerte_18599}
data Wohngebaeude
    = Wohngebaeude {wohngebaeudeGebaeudetyp :: T.Text,
                    wohngebaeudeAnzahl_Wohneinheiten :: T.Text,
                    wohngebaeudeGebaeudenutzflaeche :: T.Text,
                    wohngebaeudeVerbrauchswerte :: (Maybe Verbrauchswerte),
                    wohngebaeudeBedarfswerte_easy :: (Maybe Bedarfswerte_easy),
                    wohngebaeudeBedarfswerte_18599 :: (Maybe Bedarfswerte_18599)}
    deriving (Show, Eq)
parseWohngebaeude :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation Wohngebaeude
parseWohngebaeude el = XSD.Helpers.parseSequenceChildren "Wohngebaeude" el ((((((Wohngebaeude <$> XSD.Helpers.seqRequired "Gebaeudetyp" Just) <*> XSD.Helpers.seqRequired "Anzahl-Wohneinheiten" Just) <*> XSD.Helpers.seqRequired "Gebaeudenutzflaeche" Just) <*> XSD.Helpers.seqOptionalComplex "Verbrauchswerte" parseVerbrauchswerte) <*> XSD.Helpers.seqOptionalComplex "Bedarfswerte-easy" parseBedarfswerte_easy) <*> XSD.Helpers.seqOptionalComplex "Bedarfswerte-18599" parseBedarfswerte_18599)
renderWohngebaeude :: Wohngebaeude -> Data.XML.Types.Element
renderWohngebaeude v = XSD.Helpers.wrapElement "Wohngebaeude" (concat [[XSD.Helpers.textElement "Gebaeudetyp" (wohngebaeudeGebaeudetyp v)],
                                                                       [XSD.Helpers.textElement "Anzahl-Wohneinheiten" (wohngebaeudeAnzahl_Wohneinheiten v)],
                                                                       [XSD.Helpers.textElement "Gebaeudenutzflaeche" (wohngebaeudeGebaeudenutzflaeche v)],
                                                                       maybe [] (\x -> [renderVerbrauchswerte x]) (wohngebaeudeVerbrauchswerte v),
                                                                       maybe [] (\x -> [renderBedarfswerte_easy x]) (wohngebaeudeBedarfswerte_easy v),
                                                                       maybe [] (\x -> [renderBedarfswerte_18599 x]) (wohngebaeudeBedarfswerte_18599 v)])
instance XSD.Helpers.XSDParseable Wohngebaeude
    where {parseXML = parseWohngebaeude;
           renderXML = renderWohngebaeude}
data Zeitraum_Strom
    = Zeitraum_Strom {zeitraum_StromStartdatum :: T.Text,
                      zeitraum_StromEnddatum :: T.Text,
                      zeitraum_StromEnergieverbrauch_Strom :: T.Text,
                      zeitraum_StromEnergieverbrauchsanteil_elektrisch_erzeugte_Kaelte :: (Maybe T.Text)}
    deriving (Show, Eq)
parseZeitraum_Strom :: Data.XML.Types.Element ->
                       XSD.Helpers.Validation Zeitraum_Strom
parseZeitraum_Strom el = XSD.Helpers.parseSequenceChildren "Zeitraum-Strom" el ((((Zeitraum_Strom <$> XSD.Helpers.seqRequired "Startdatum" Just) <*> XSD.Helpers.seqRequired "Enddatum" Just) <*> XSD.Helpers.seqRequired "Energieverbrauch-Strom" Just) <*> XSD.Helpers.seqOptional "Energieverbrauchsanteil-elektrisch-erzeugte-Kaelte" Just)
renderZeitraum_Strom :: Zeitraum_Strom -> Data.XML.Types.Element
renderZeitraum_Strom v = XSD.Helpers.wrapElement "Zeitraum-Strom" (concat [[XSD.Helpers.textElement "Startdatum" (zeitraum_StromStartdatum v)],
                                                                           [XSD.Helpers.textElement "Enddatum" (zeitraum_StromEnddatum v)],
                                                                           [XSD.Helpers.textElement "Energieverbrauch-Strom" (zeitraum_StromEnergieverbrauch_Strom v)],
                                                                           maybe [] (\x -> [XSD.Helpers.textElement "Energieverbrauchsanteil-elektrisch-erzeugte-Kaelte" x]) (zeitraum_StromEnergieverbrauchsanteil_elektrisch_erzeugte_Kaelte v)])
instance XSD.Helpers.XSDParseable Zeitraum_Strom
    where {parseXML = parseZeitraum_Strom;
           renderXML = renderZeitraum_Strom}
data Strom_Daten
    = Strom_Daten {strom_DatenStromverbrauch_enthaelt_Zusatzheizung :: Bool,
                   strom_DatenStromverbrauch_enthaelt_Warmwasser :: Bool,
                   strom_DatenStromverbrauch_enthaelt_Lueftung :: Bool,
                   strom_DatenStromverbrauch_enthaelt_Beleuchtung :: Bool,
                   strom_DatenStromverbrauch_enthaelt_Kuehlung :: Bool,
                   strom_DatenStromverbrauch_enthaelt_Sonstiges :: Bool,
                   strom_DatenZeitraum_Stroms :: [Zeitraum_Strom]}
    deriving (Show, Eq)
parseStrom_Daten :: Data.XML.Types.Element ->
                    XSD.Helpers.Validation Strom_Daten
parseStrom_Daten el = XSD.Helpers.parseSequenceChildren "Strom-Daten" el (((((((Strom_Daten <$> XSD.Helpers.seqRequired "Stromverbrauch-enthaelt-Zusatzheizung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Stromverbrauch-enthaelt-Warmwasser" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Stromverbrauch-enthaelt-Lueftung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Stromverbrauch-enthaelt-Beleuchtung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Stromverbrauch-enthaelt-Kuehlung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Stromverbrauch-enthaelt-Sonstiges" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqListComplex "Zeitraum-Strom" parseZeitraum_Strom)
renderStrom_Daten :: Strom_Daten -> Data.XML.Types.Element
renderStrom_Daten v = XSD.Helpers.wrapElement "Strom-Daten" (concat [[XSD.Helpers.textElement "Stromverbrauch-enthaelt-Zusatzheizung" (XSD.Helpers.renderXsBool (strom_DatenStromverbrauch_enthaelt_Zusatzheizung v))],
                                                                     [XSD.Helpers.textElement "Stromverbrauch-enthaelt-Warmwasser" (XSD.Helpers.renderXsBool (strom_DatenStromverbrauch_enthaelt_Warmwasser v))],
                                                                     [XSD.Helpers.textElement "Stromverbrauch-enthaelt-Lueftung" (XSD.Helpers.renderXsBool (strom_DatenStromverbrauch_enthaelt_Lueftung v))],
                                                                     [XSD.Helpers.textElement "Stromverbrauch-enthaelt-Beleuchtung" (XSD.Helpers.renderXsBool (strom_DatenStromverbrauch_enthaelt_Beleuchtung v))],
                                                                     [XSD.Helpers.textElement "Stromverbrauch-enthaelt-Kuehlung" (XSD.Helpers.renderXsBool (strom_DatenStromverbrauch_enthaelt_Kuehlung v))],
                                                                     [XSD.Helpers.textElement "Stromverbrauch-enthaelt-Sonstiges" (XSD.Helpers.renderXsBool (strom_DatenStromverbrauch_enthaelt_Sonstiges v))],
                                                                     map renderZeitraum_Strom (strom_DatenZeitraum_Stroms v)])
instance XSD.Helpers.XSDParseable Strom_Daten
    where {parseXML = parseStrom_Daten; renderXML = renderStrom_Daten}
data Leerstandszuschlag_thermisch_erzeugte_Kaelte
    = Leerstandszuschlag_thermisch_erzeugte_Kaelte {leerstandszuschlag_thermisch_erzeugte_KaelteKein_Leerstand :: (Maybe T.Text),
                                                    leerstandszuschlag_thermisch_erzeugte_KaelteLeerstandszuschlag_nach_Bekanntmachung :: (Maybe Leerstandszuschlag_nach_Bekanntmachung)}
    deriving (Show, Eq)
parseLeerstandszuschlag_thermisch_erzeugte_Kaelte :: Data.XML.Types.Element ->
                                                     XSD.Helpers.Validation Leerstandszuschlag_thermisch_erzeugte_Kaelte
parseLeerstandszuschlag_thermisch_erzeugte_Kaelte el = XSD.Helpers.parseSequenceChildren "Leerstandszuschlag-thermisch-erzeugte-Kaelte" el ((Leerstandszuschlag_thermisch_erzeugte_Kaelte <$> XSD.Helpers.seqOptional "kein-Leerstand" Just) <*> XSD.Helpers.seqOptionalComplex "Leerstandszuschlag-nach-Bekanntmachung" parseLeerstandszuschlag_nach_Bekanntmachung)
renderLeerstandszuschlag_thermisch_erzeugte_Kaelte :: Leerstandszuschlag_thermisch_erzeugte_Kaelte ->
                                                      Data.XML.Types.Element
renderLeerstandszuschlag_thermisch_erzeugte_Kaelte v = XSD.Helpers.wrapElement "Leerstandszuschlag-thermisch-erzeugte-Kaelte" (concat [maybe [] (\x -> [XSD.Helpers.textElement "kein-Leerstand" x]) (leerstandszuschlag_thermisch_erzeugte_KaelteKein_Leerstand v),
                                                                                                                                       maybe [] (\x -> [renderLeerstandszuschlag_nach_Bekanntmachung x]) (leerstandszuschlag_thermisch_erzeugte_KaelteLeerstandszuschlag_nach_Bekanntmachung v)])
instance XSD.Helpers.XSDParseable Leerstandszuschlag_thermisch_erzeugte_Kaelte
    where {parseXML = parseLeerstandszuschlag_thermisch_erzeugte_Kaelte;
           renderXML = renderLeerstandszuschlag_thermisch_erzeugte_Kaelte}
data Leerstandszuschlag_Strom
    = Leerstandszuschlag_Strom {leerstandszuschlag_StromKein_Leerstand :: (Maybe T.Text),
                                leerstandszuschlag_StromLeerstandszuschlag_nach_Bekanntmachung :: (Maybe Leerstandszuschlag_nach_Bekanntmachung)}
    deriving (Show, Eq)
parseLeerstandszuschlag_Strom :: Data.XML.Types.Element ->
                                 XSD.Helpers.Validation Leerstandszuschlag_Strom
parseLeerstandszuschlag_Strom el = XSD.Helpers.parseSequenceChildren "Leerstandszuschlag-Strom" el ((Leerstandszuschlag_Strom <$> XSD.Helpers.seqOptional "kein-Leerstand" Just) <*> XSD.Helpers.seqOptionalComplex "Leerstandszuschlag-nach-Bekanntmachung" parseLeerstandszuschlag_nach_Bekanntmachung)
renderLeerstandszuschlag_Strom :: Leerstandszuschlag_Strom ->
                                  Data.XML.Types.Element
renderLeerstandszuschlag_Strom v = XSD.Helpers.wrapElement "Leerstandszuschlag-Strom" (concat [maybe [] (\x -> [XSD.Helpers.textElement "kein-Leerstand" x]) (leerstandszuschlag_StromKein_Leerstand v),
                                                                                               maybe [] (\x -> [renderLeerstandszuschlag_nach_Bekanntmachung x]) (leerstandszuschlag_StromLeerstandszuschlag_nach_Bekanntmachung v)])
instance XSD.Helpers.XSDParseable Leerstandszuschlag_Strom
    where {parseXML = parseLeerstandszuschlag_Strom;
           renderXML = renderLeerstandszuschlag_Strom}
data Nutzung_Gebaeudekategorie
    = Nutzung_Gebaeudekategorie {nutzung_GebaeudekategorieGebaeudekategorie :: T.Text,
                                 nutzung_GebaeudekategorieFlaechenanteil_Nutzung :: T.Text,
                                 nutzung_GebaeudekategorieVergleichswert_Waerme :: T.Text,
                                 nutzung_GebaeudekategorieVergleichswert_Strom :: T.Text}
    deriving (Show, Eq)
parseNutzung_Gebaeudekategorie :: Data.XML.Types.Element ->
                                  XSD.Helpers.Validation Nutzung_Gebaeudekategorie
parseNutzung_Gebaeudekategorie el = XSD.Helpers.parseSequenceChildren "Nutzung-Gebaeudekategorie" el ((((Nutzung_Gebaeudekategorie <$> XSD.Helpers.seqRequired "Gebaeudekategorie" Just) <*> XSD.Helpers.seqRequired "Flaechenanteil-Nutzung" Just) <*> XSD.Helpers.seqRequired "Vergleichswert-Waerme" Just) <*> XSD.Helpers.seqRequired "Vergleichswert-Strom" Just)
renderNutzung_Gebaeudekategorie :: Nutzung_Gebaeudekategorie ->
                                   Data.XML.Types.Element
renderNutzung_Gebaeudekategorie v = XSD.Helpers.wrapElement "Nutzung-Gebaeudekategorie" [XSD.Helpers.textElement "Gebaeudekategorie" (nutzung_GebaeudekategorieGebaeudekategorie v),
                                                                                         XSD.Helpers.textElement "Flaechenanteil-Nutzung" (nutzung_GebaeudekategorieFlaechenanteil_Nutzung v),
                                                                                         XSD.Helpers.textElement "Vergleichswert-Waerme" (nutzung_GebaeudekategorieVergleichswert_Waerme v),
                                                                                         XSD.Helpers.textElement "Vergleichswert-Strom" (nutzung_GebaeudekategorieVergleichswert_Strom v)]
instance XSD.Helpers.XSDParseable Nutzung_Gebaeudekategorie
    where {parseXML = parseNutzung_Gebaeudekategorie;
           renderXML = renderNutzung_Gebaeudekategorie}
data Verbrauchswerte_NWG
    = Verbrauchswerte_NWG {verbrauchswerte_NWGEnergietraegers :: [Energietraeger],
                           verbrauchswerte_NWGWarmwasser_enthalten :: Bool,
                           verbrauchswerte_NWGKuehlung_enthalten :: Bool,
                           verbrauchswerte_NWGStrom_Daten :: Strom_Daten,
                           verbrauchswerte_NWGLeerstandszuschlag_Heizung :: Leerstandszuschlag_Heizung,
                           verbrauchswerte_NWGLeerstandszuschlag_Warmwasser :: Leerstandszuschlag_Warmwasser,
                           verbrauchswerte_NWGLeerstandszuschlag_thermisch_erzeugte_Kaelte :: Leerstandszuschlag_thermisch_erzeugte_Kaelte,
                           verbrauchswerte_NWGLeerstandszuschlag_Strom :: Leerstandszuschlag_Strom,
                           verbrauchswerte_NWGNutzung_Gebaeudekategories :: [Nutzung_Gebaeudekategorie],
                           verbrauchswerte_NWGEndenergieverbrauch_Waerme :: T.Text,
                           verbrauchswerte_NWGEndenergieverbrauch_Strom :: T.Text,
                           verbrauchswerte_NWGEndenergieverbrauch_Waerme_Vergleichswert :: T.Text,
                           verbrauchswerte_NWGEndenergieverbrauch_Strom_Vergleichswert :: T.Text,
                           verbrauchswerte_NWGPrimaerenergieverbrauch :: T.Text}
    deriving (Show, Eq)
parseVerbrauchswerte_NWG :: Data.XML.Types.Element ->
                            XSD.Helpers.Validation Verbrauchswerte_NWG
parseVerbrauchswerte_NWG el = XSD.Helpers.parseSequenceChildren "Verbrauchswerte-NWG" el ((((((((((((((Verbrauchswerte_NWG <$> XSD.Helpers.seqListComplex "Energietraeger" parseEnergietraeger) <*> XSD.Helpers.seqRequired "Warmwasser-enthalten" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Kuehlung-enthalten" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequiredComplex "Strom-Daten" parseStrom_Daten) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-Heizung" parseLeerstandszuschlag_Heizung) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-Warmwasser" parseLeerstandszuschlag_Warmwasser) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-thermisch-erzeugte-Kaelte" parseLeerstandszuschlag_thermisch_erzeugte_Kaelte) <*> XSD.Helpers.seqRequiredComplex "Leerstandszuschlag-Strom" parseLeerstandszuschlag_Strom) <*> XSD.Helpers.seqListComplex "Nutzung-Gebaeudekategorie" parseNutzung_Gebaeudekategorie) <*> XSD.Helpers.seqRequired "Endenergieverbrauch-Waerme" Just) <*> XSD.Helpers.seqRequired "Endenergieverbrauch-Strom" Just) <*> XSD.Helpers.seqRequired "Endenergieverbrauch-Waerme-Vergleichswert" Just) <*> XSD.Helpers.seqRequired "Endenergieverbrauch-Strom-Vergleichswert" Just) <*> XSD.Helpers.seqRequired "Primaerenergieverbrauch" Just)
renderVerbrauchswerte_NWG :: Verbrauchswerte_NWG ->
                             Data.XML.Types.Element
renderVerbrauchswerte_NWG v = XSD.Helpers.wrapElement "Verbrauchswerte-NWG" (concat [map renderEnergietraeger (verbrauchswerte_NWGEnergietraegers v),
                                                                                     [XSD.Helpers.textElement "Warmwasser-enthalten" (XSD.Helpers.renderXsBool (verbrauchswerte_NWGWarmwasser_enthalten v))],
                                                                                     [XSD.Helpers.textElement "Kuehlung-enthalten" (XSD.Helpers.renderXsBool (verbrauchswerte_NWGKuehlung_enthalten v))],
                                                                                     [renderStrom_Daten (verbrauchswerte_NWGStrom_Daten v)],
                                                                                     [renderLeerstandszuschlag_Heizung (verbrauchswerte_NWGLeerstandszuschlag_Heizung v)],
                                                                                     [renderLeerstandszuschlag_Warmwasser (verbrauchswerte_NWGLeerstandszuschlag_Warmwasser v)],
                                                                                     [renderLeerstandszuschlag_thermisch_erzeugte_Kaelte (verbrauchswerte_NWGLeerstandszuschlag_thermisch_erzeugte_Kaelte v)],
                                                                                     [renderLeerstandszuschlag_Strom (verbrauchswerte_NWGLeerstandszuschlag_Strom v)],
                                                                                     map renderNutzung_Gebaeudekategorie (verbrauchswerte_NWGNutzung_Gebaeudekategories v),
                                                                                     [XSD.Helpers.textElement "Endenergieverbrauch-Waerme" (verbrauchswerte_NWGEndenergieverbrauch_Waerme v)],
                                                                                     [XSD.Helpers.textElement "Endenergieverbrauch-Strom" (verbrauchswerte_NWGEndenergieverbrauch_Strom v)],
                                                                                     [XSD.Helpers.textElement "Endenergieverbrauch-Waerme-Vergleichswert" (verbrauchswerte_NWGEndenergieverbrauch_Waerme_Vergleichswert v)],
                                                                                     [XSD.Helpers.textElement "Endenergieverbrauch-Strom-Vergleichswert" (verbrauchswerte_NWGEndenergieverbrauch_Strom_Vergleichswert v)],
                                                                                     [XSD.Helpers.textElement "Primaerenergieverbrauch" (verbrauchswerte_NWGPrimaerenergieverbrauch v)]])
instance XSD.Helpers.XSDParseable Verbrauchswerte_NWG
    where {parseXML = parseVerbrauchswerte_NWG;
           renderXML = renderVerbrauchswerte_NWG}
data Zone
    = Zone {zoneZonenbezeichnung :: T.Text,
            zoneNutzung :: T.Text,
            zoneAnwenderspezifische_Nutzung_Bezeichnung :: (Maybe T.Text),
            zoneZonenbesonderheiten :: (Maybe T.Text),
            zoneNettogrundflaeche_Zone :: T.Text,
            zoneMittlere_lichte_Raumhoehe :: T.Text,
            zoneSonnenschutz_Systems :: [T.Text],
            zoneBeleuchtungs_Systems :: [T.Text],
            zoneBeleuchtungs_Verteilung :: T.Text,
            zonePraesenzkontrolle_Kunstlicht :: Bool,
            zoneTageslichtabhaengige_Kontrollsysteme :: Bool,
            zoneEndenergiebedarf_Heizung :: T.Text,
            zoneEndenergiebedarf_Kuehlung :: T.Text,
            zoneEndenergiebedarf_Befeuchtung :: T.Text,
            zoneEndenergiebedarf_Trinkwarmwasser :: T.Text,
            zoneEndenergiebedarf_Beleuchtung :: T.Text,
            zoneEndenergiebedarf_Lufttransport :: T.Text,
            zoneEndenergiebedarf_Hilfsenergie :: T.Text}
    deriving (Show, Eq)
parseZone :: Data.XML.Types.Element -> XSD.Helpers.Validation Zone
parseZone el = XSD.Helpers.parseSequenceChildren "Zone" el ((((((((((((((((((Zone <$> XSD.Helpers.seqRequired "Zonenbezeichnung" Just) <*> XSD.Helpers.seqRequired "Nutzung" Just) <*> XSD.Helpers.seqOptional "Anwenderspezifische_Nutzung_Bezeichnung" Just) <*> XSD.Helpers.seqOptional "Zonenbesonderheiten" Just) <*> XSD.Helpers.seqRequired "Nettogrundflaeche-Zone" Just) <*> XSD.Helpers.seqRequired "mittlere-lichte-Raumhoehe" Just) <*> XSD.Helpers.seqList "Sonnenschutz-System" Just) <*> XSD.Helpers.seqList "Beleuchtungs-System" Just) <*> XSD.Helpers.seqRequired "Beleuchtungs-Verteilung" Just) <*> XSD.Helpers.seqRequired "Praesenzkontrolle-Kunstlicht" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Tageslichtabhaengige-Kontrollsysteme" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Heizung" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Kuehlung" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Befeuchtung" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Trinkwarmwasser" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Beleuchtung" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Lufttransport" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Hilfsenergie" Just)
renderZone :: Zone -> Data.XML.Types.Element
renderZone v = XSD.Helpers.wrapElement "Zone" (concat [[XSD.Helpers.textElement "Zonenbezeichnung" (zoneZonenbezeichnung v)],
                                                       [XSD.Helpers.textElement "Nutzung" (zoneNutzung v)],
                                                       maybe [] (\x -> [XSD.Helpers.textElement "Anwenderspezifische_Nutzung_Bezeichnung" x]) (zoneAnwenderspezifische_Nutzung_Bezeichnung v),
                                                       maybe [] (\x -> [XSD.Helpers.textElement "Zonenbesonderheiten" x]) (zoneZonenbesonderheiten v),
                                                       [XSD.Helpers.textElement "Nettogrundflaeche-Zone" (zoneNettogrundflaeche_Zone v)],
                                                       [XSD.Helpers.textElement "mittlere-lichte-Raumhoehe" (zoneMittlere_lichte_Raumhoehe v)],
                                                       map (\x -> XSD.Helpers.textElement "Sonnenschutz-System" x) (zoneSonnenschutz_Systems v),
                                                       map (\x -> XSD.Helpers.textElement "Beleuchtungs-System" x) (zoneBeleuchtungs_Systems v),
                                                       [XSD.Helpers.textElement "Beleuchtungs-Verteilung" (zoneBeleuchtungs_Verteilung v)],
                                                       [XSD.Helpers.textElement "Praesenzkontrolle-Kunstlicht" (XSD.Helpers.renderXsBool (zonePraesenzkontrolle_Kunstlicht v))],
                                                       [XSD.Helpers.textElement "Tageslichtabhaengige-Kontrollsysteme" (XSD.Helpers.renderXsBool (zoneTageslichtabhaengige_Kontrollsysteme v))],
                                                       [XSD.Helpers.textElement "Endenergiebedarf-Heizung" (zoneEndenergiebedarf_Heizung v)],
                                                       [XSD.Helpers.textElement "Endenergiebedarf-Kuehlung" (zoneEndenergiebedarf_Kuehlung v)],
                                                       [XSD.Helpers.textElement "Endenergiebedarf-Befeuchtung" (zoneEndenergiebedarf_Befeuchtung v)],
                                                       [XSD.Helpers.textElement "Endenergiebedarf-Trinkwarmwasser" (zoneEndenergiebedarf_Trinkwarmwasser v)],
                                                       [XSD.Helpers.textElement "Endenergiebedarf-Beleuchtung" (zoneEndenergiebedarf_Beleuchtung v)],
                                                       [XSD.Helpers.textElement "Endenergiebedarf-Lufttransport" (zoneEndenergiebedarf_Lufttransport v)],
                                                       [XSD.Helpers.textElement "Endenergiebedarf-Hilfsenergie" (zoneEndenergiebedarf_Hilfsenergie v)]])
instance XSD.Helpers.XSDParseable Zone
    where {parseXML = parseZone; renderXML = renderZone}
data Kaelteanlage
    = Kaelteanlage {kaelteanlageKaelteerzeuger_Bauweise :: T.Text,
                    kaelteanlageKaelteerzeuger_Regelung :: T.Text,
                    kaelteanlageRueckkuehlung_Bauweise :: T.Text,
                    kaelteanlageKaelteverteilung_Primaerkreis_Temperatur :: T.Text,
                    kaelteanlageNennkaelteleistung :: T.Text,
                    kaelteanlageKaelteerzeuger_Baujahr :: T.Text,
                    kaelteanlageAnzahl_baugleiche :: T.Text,
                    kaelteanlageEnergietraeger :: T.Text,
                    kaelteanlagePrimaerenergiefaktor :: T.Text}
    deriving (Show, Eq)
parseKaelteanlage :: Data.XML.Types.Element ->
                     XSD.Helpers.Validation Kaelteanlage
parseKaelteanlage el = XSD.Helpers.parseSequenceChildren "Kaelteanlage" el (((((((((Kaelteanlage <$> XSD.Helpers.seqRequired "Kaelteerzeuger-Bauweise" Just) <*> XSD.Helpers.seqRequired "Kaelteerzeuger-Regelung" Just) <*> XSD.Helpers.seqRequired "Rueckkuehlung-Bauweise" Just) <*> XSD.Helpers.seqRequired "Kaelteverteilung-Primaerkreis-Temperatur" Just) <*> XSD.Helpers.seqRequired "Nennkaelteleistung" Just) <*> XSD.Helpers.seqRequired "Kaelteerzeuger-Baujahr" Just) <*> XSD.Helpers.seqRequired "Anzahl-baugleiche" Just) <*> XSD.Helpers.seqRequired "Energietraeger" Just) <*> XSD.Helpers.seqRequired "Primaerenergiefaktor" Just)
renderKaelteanlage :: Kaelteanlage -> Data.XML.Types.Element
renderKaelteanlage v = XSD.Helpers.wrapElement "Kaelteanlage" [XSD.Helpers.textElement "Kaelteerzeuger-Bauweise" (kaelteanlageKaelteerzeuger_Bauweise v),
                                                               XSD.Helpers.textElement "Kaelteerzeuger-Regelung" (kaelteanlageKaelteerzeuger_Regelung v),
                                                               XSD.Helpers.textElement "Rueckkuehlung-Bauweise" (kaelteanlageRueckkuehlung_Bauweise v),
                                                               XSD.Helpers.textElement "Kaelteverteilung-Primaerkreis-Temperatur" (kaelteanlageKaelteverteilung_Primaerkreis_Temperatur v),
                                                               XSD.Helpers.textElement "Nennkaelteleistung" (kaelteanlageNennkaelteleistung v),
                                                               XSD.Helpers.textElement "Kaelteerzeuger-Baujahr" (kaelteanlageKaelteerzeuger_Baujahr v),
                                                               XSD.Helpers.textElement "Anzahl-baugleiche" (kaelteanlageAnzahl_baugleiche v),
                                                               XSD.Helpers.textElement "Energietraeger" (kaelteanlageEnergietraeger v),
                                                               XSD.Helpers.textElement "Primaerenergiefaktor" (kaelteanlagePrimaerenergiefaktor v)]
instance XSD.Helpers.XSDParseable Kaelteanlage
    where {parseXML = parseKaelteanlage;
           renderXML = renderKaelteanlage}
data RLT_System
    = RLT_System {rLT_SystemFunktion_Zuluft :: Bool,
                  rLT_SystemFunktion_Abluft :: Bool,
                  rLT_SystemWRG_Rueckwaermzahl :: (Maybe T.Text),
                  rLT_SystemFunktion_Heizregister :: Bool,
                  rLT_SystemFunktion_Kuehlregister :: Bool,
                  rLT_SystemFunktion_Dampfbefeuchter :: Bool,
                  rLT_SystemFunktion_Wasserbefeuchter :: Bool,
                  rLT_SystemEnergietraeger_Befeuchtung :: (Maybe T.Text),
                  rLT_SystemAnzahl_baugleiche :: T.Text}
    deriving (Show, Eq)
parseRLT_System :: Data.XML.Types.Element ->
                   XSD.Helpers.Validation RLT_System
parseRLT_System el = XSD.Helpers.parseSequenceChildren "RLT-System" el (((((((((RLT_System <$> XSD.Helpers.seqRequired "Funktion-Zuluft" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Funktion-Abluft" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "WRG-Rueckwaermzahl" Just) <*> XSD.Helpers.seqRequired "Funktion-Heizregister" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Funktion-Kuehlregister" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Funktion-Dampfbefeuchter" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Funktion-Wasserbefeuchter" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Energietraeger-Befeuchtung" Just) <*> XSD.Helpers.seqRequired "Anzahl-baugleiche" Just)
renderRLT_System :: RLT_System -> Data.XML.Types.Element
renderRLT_System v = XSD.Helpers.wrapElement "RLT-System" (concat [[XSD.Helpers.textElement "Funktion-Zuluft" (XSD.Helpers.renderXsBool (rLT_SystemFunktion_Zuluft v))],
                                                                   [XSD.Helpers.textElement "Funktion-Abluft" (XSD.Helpers.renderXsBool (rLT_SystemFunktion_Abluft v))],
                                                                   maybe [] (\x -> [XSD.Helpers.textElement "WRG-Rueckwaermzahl" x]) (rLT_SystemWRG_Rueckwaermzahl v),
                                                                   [XSD.Helpers.textElement "Funktion-Heizregister" (XSD.Helpers.renderXsBool (rLT_SystemFunktion_Heizregister v))],
                                                                   [XSD.Helpers.textElement "Funktion-Kuehlregister" (XSD.Helpers.renderXsBool (rLT_SystemFunktion_Kuehlregister v))],
                                                                   [XSD.Helpers.textElement "Funktion-Dampfbefeuchter" (XSD.Helpers.renderXsBool (rLT_SystemFunktion_Dampfbefeuchter v))],
                                                                   [XSD.Helpers.textElement "Funktion-Wasserbefeuchter" (XSD.Helpers.renderXsBool (rLT_SystemFunktion_Wasserbefeuchter v))],
                                                                   maybe [] (\x -> [XSD.Helpers.textElement "Energietraeger-Befeuchtung" x]) (rLT_SystemEnergietraeger_Befeuchtung v),
                                                                   [XSD.Helpers.textElement "Anzahl-baugleiche" (rLT_SystemAnzahl_baugleiche v)]])
instance XSD.Helpers.XSDParseable RLT_System
    where {parseXML = parseRLT_System; renderXML = renderRLT_System}
data Bedarfswerte_NWG
    = Bedarfswerte_NWG {bedarfswerte_NWGBruttovolumen :: T.Text,
                        bedarfswerte_NWGBauteil_Opaks :: [Bauteil_Opak],
                        bedarfswerte_NWGBauteil_Transparents :: [Bauteil_Transparent],
                        bedarfswerte_NWGBauteil_Dachs :: [Bauteil_Dach],
                        bedarfswerte_NWGWaermebrueckenzuschlag :: T.Text,
                        bedarfswerte_NWGMittlere_Waermedurchgangskoeffizienten :: (Maybe T.Text),
                        bedarfswerte_NWGTransmissionswaermesenken :: T.Text,
                        bedarfswerte_NWGLuftdichtheit :: T.Text,
                        bedarfswerte_NWGZones :: [Zone],
                        bedarfswerte_NWGHeizsystems :: [Heizsystem],
                        bedarfswerte_NWGPufferspeicher_Nenninhalt :: T.Text,
                        bedarfswerte_NWGAuslegungstemperatur :: T.Text,
                        bedarfswerte_NWGHeizsystem_innerhalb_Huelle :: Bool,
                        bedarfswerte_NWGWarmwasserbereitungssystems :: [Warmwasserbereitungssystem],
                        bedarfswerte_NWGTrinkwarmwasserspeicher_Nenninhalt :: T.Text,
                        bedarfswerte_NWGTrinkwarmwasserverteilung_Zirkulation :: Bool,
                        bedarfswerte_NWGKaelteanlages :: [Kaelteanlage],
                        bedarfswerte_NWGDeckungsanteil_RLT_Kuehlung :: T.Text,
                        bedarfswerte_NWGDeckungsanteil_Direkte_Raumkuehlung :: T.Text,
                        bedarfswerte_NWGRLT_Systems :: [RLT_System],
                        bedarfswerte_NWGAutomatisierungsgrad :: T.Text,
                        bedarfswerte_NWGAutomatisierungsgrad_Technisches_Gebaeudemanagement :: T.Text,
                        bedarfswerte_NWGAngerechneter_lokaler_erneuerbarer_Strom :: (Maybe T.Text),
                        bedarfswerte_NWGInnovationsklausel :: Bool,
                        bedarfswerte_NWGQuartiersregelung :: Bool,
                        bedarfswerte_NWGPrimaerenergiebedarf_Hoechstwert_Bestand :: T.Text,
                        bedarfswerte_NWGEndenergiebedarf_Hoechstwert_Bestand :: (Maybe T.Text),
                        bedarfswerte_NWGTreibhausgasemissionen_Hoechstwert_Bestand :: (Maybe T.Text),
                        bedarfswerte_NWGPrimaerenergiebedarf_Hoechstwert_Neubau :: (Maybe T.Text),
                        bedarfswerte_NWGEndenergiebedarf_Hoechstwert_Neubau :: (Maybe T.Text),
                        bedarfswerte_NWGTreibhausgasemissionen_Hoechstwert_Neubau :: (Maybe T.Text),
                        bedarfswerte_NWGEnergietraeger_Listes :: [Energietraeger_Liste],
                        bedarfswerte_NWGEndenergiebedarf_Waerme_NGF :: T.Text,
                        bedarfswerte_NWGEndenergiebedarf_Strom_NGF :: T.Text,
                        bedarfswerte_NWGEndenergiebedarf_Gesamt_NGF :: T.Text,
                        bedarfswerte_NWGPrimaerenergiebedarf_NGF :: T.Text,
                        bedarfswerte_NWGEin_Zonen_Modell :: Bool,
                        bedarfswerte_NWGVereinfachte_Datenaufnahme :: Bool,
                        bedarfswerte_NWGVereinfachungen_18599_1_D :: Bool,
                        bedarfswerte_NWGAnteil_an_Waermeenergiebedarf_Berechnung :: Bool,
                        bedarfswerte_NWGWeitere_Eintraege_und_Erlaeuterungen_in_der_Anlage :: Bool,
                        bedarfswerte_NWGAngaben_erneuerbare_Energien_65EE_Regels :: [Angaben_erneuerbare_Energien_65EE_Regel],
                        bedarfswerte_NWGAngaben_erneuerbare_Energien_keine_65EE_Regels :: [Angaben_erneuerbare_Energien_keine_65EE_Regel],
                        bedarfswerte_NWGSommerlicher_Waermeschutz :: (Maybe T.Text),
                        bedarfswerte_NWGTreibhausgasemissionen_Zusaetzliche_Verbrauchsdaten :: (Maybe T.Text),
                        bedarfswerte_NWGZusaetzliche_Verbrauchsdaten :: (Maybe Zusaetzliche_Verbrauchsdaten)}
    deriving (Show, Eq)
parseBedarfswerte_NWG :: Data.XML.Types.Element ->
                         XSD.Helpers.Validation Bedarfswerte_NWG
parseBedarfswerte_NWG el = XSD.Helpers.parseSequenceChildren "Bedarfswerte-NWG" el ((((((((((((((((((((((((((((((((((((((((((((((Bedarfswerte_NWG <$> XSD.Helpers.seqRequired "Bruttovolumen" Just) <*> XSD.Helpers.seqListComplex "Bauteil-Opak" parseBauteil_Opak) <*> XSD.Helpers.seqOptionalListComplex "Bauteil-Transparent" parseBauteil_Transparent) <*> XSD.Helpers.seqOptionalListComplex "Bauteil-Dach" parseBauteil_Dach) <*> XSD.Helpers.seqRequired "Waermebrueckenzuschlag" Just) <*> XSD.Helpers.seqOptional "mittlere-Waermedurchgangskoeffizienten" Just) <*> XSD.Helpers.seqRequired "Transmissionswaermesenken" Just) <*> XSD.Helpers.seqRequired "Luftdichtheit" Just) <*> XSD.Helpers.seqListComplex "Zone" parseZone) <*> XSD.Helpers.seqListComplex "Heizsystem" parseHeizsystem) <*> XSD.Helpers.seqRequired "Pufferspeicher-Nenninhalt" Just) <*> XSD.Helpers.seqRequired "Auslegungstemperatur" Just) <*> XSD.Helpers.seqRequired "Heizsystem-innerhalb-Huelle" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptionalListComplex "Warmwasserbereitungssystem" parseWarmwasserbereitungssystem) <*> XSD.Helpers.seqRequired "Trinkwarmwasserspeicher-Nenninhalt" Just) <*> XSD.Helpers.seqRequired "Trinkwarmwasserverteilung-Zirkulation" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptionalListComplex "Kaelteanlage" parseKaelteanlage) <*> XSD.Helpers.seqRequired "Deckungsanteil-RLT-Kuehlung" Just) <*> XSD.Helpers.seqRequired "Deckungsanteil-Direkte-Raumkuehlung" Just) <*> XSD.Helpers.seqOptionalListComplex "RLT-System" parseRLT_System) <*> XSD.Helpers.seqRequired "Automatisierungsgrad" Just) <*> XSD.Helpers.seqRequired "Automatisierungsgrad-Technisches-Gebaeudemanagement" Just) <*> XSD.Helpers.seqOptional "angerechneter-lokaler-erneuerbarer-Strom" Just) <*> XSD.Helpers.seqRequired "Innovationsklausel" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Quartiersregelung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-Hoechstwert-Bestand" Just) <*> XSD.Helpers.seqOptional "Endenergiebedarf-Hoechstwert-Bestand" Just) <*> XSD.Helpers.seqOptional "Treibhausgasemissionen-Hoechstwert-Bestand" Just) <*> XSD.Helpers.seqOptional "Primaerenergiebedarf-Hoechstwert-Neubau" Just) <*> XSD.Helpers.seqOptional "Endenergiebedarf-Hoechstwert-Neubau" Just) <*> XSD.Helpers.seqOptional "Treibhausgasemissionen-Hoechstwert-Neubau" Just) <*> XSD.Helpers.seqListComplex "Energietraeger-Liste" parseEnergietraeger_Liste) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Waerme-NGF" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Strom-NGF" Just) <*> XSD.Helpers.seqRequired "Endenergiebedarf-Gesamt-NGF" Just) <*> XSD.Helpers.seqRequired "Primaerenergiebedarf-NGF" Just) <*> XSD.Helpers.seqRequired "Ein-Zonen-Modell" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Vereinfachte-Datenaufnahme" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Vereinfachungen-18599-1-D" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Anteil-an-Waermeenergiebedarf-Berechnung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Weitere-Eintraege-und-Erlaeuterungen-in-der-Anlage" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptionalListComplex "Angaben-erneuerbare-Energien-65EE-Regel" parseAngaben_erneuerbare_Energien_65EE_Regel) <*> XSD.Helpers.seqOptionalListComplex "Angaben-erneuerbare-Energien-keine-65EE-Regel" parseAngaben_erneuerbare_Energien_keine_65EE_Regel) <*> XSD.Helpers.seqOptional "Sommerlicher-Waermeschutz" Just) <*> XSD.Helpers.seqOptional "Treibhausgasemissionen-Zusaetzliche-Verbrauchsdaten" Just) <*> XSD.Helpers.seqOptionalComplex "Zusaetzliche-Verbrauchsdaten" parseZusaetzliche_Verbrauchsdaten)
renderBedarfswerte_NWG :: Bedarfswerte_NWG ->
                          Data.XML.Types.Element
renderBedarfswerte_NWG v = XSD.Helpers.wrapElement "Bedarfswerte-NWG" (concat [[XSD.Helpers.textElement "Bruttovolumen" (bedarfswerte_NWGBruttovolumen v)],
                                                                               map renderBauteil_Opak (bedarfswerte_NWGBauteil_Opaks v),
                                                                               map renderBauteil_Transparent (bedarfswerte_NWGBauteil_Transparents v),
                                                                               map renderBauteil_Dach (bedarfswerte_NWGBauteil_Dachs v),
                                                                               [XSD.Helpers.textElement "Waermebrueckenzuschlag" (bedarfswerte_NWGWaermebrueckenzuschlag v)],
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "mittlere-Waermedurchgangskoeffizienten" x]) (bedarfswerte_NWGMittlere_Waermedurchgangskoeffizienten v),
                                                                               [XSD.Helpers.textElement "Transmissionswaermesenken" (bedarfswerte_NWGTransmissionswaermesenken v)],
                                                                               [XSD.Helpers.textElement "Luftdichtheit" (bedarfswerte_NWGLuftdichtheit v)],
                                                                               map renderZone (bedarfswerte_NWGZones v),
                                                                               map renderHeizsystem (bedarfswerte_NWGHeizsystems v),
                                                                               [XSD.Helpers.textElement "Pufferspeicher-Nenninhalt" (bedarfswerte_NWGPufferspeicher_Nenninhalt v)],
                                                                               [XSD.Helpers.textElement "Auslegungstemperatur" (bedarfswerte_NWGAuslegungstemperatur v)],
                                                                               [XSD.Helpers.textElement "Heizsystem-innerhalb-Huelle" (XSD.Helpers.renderXsBool (bedarfswerte_NWGHeizsystem_innerhalb_Huelle v))],
                                                                               map renderWarmwasserbereitungssystem (bedarfswerte_NWGWarmwasserbereitungssystems v),
                                                                               [XSD.Helpers.textElement "Trinkwarmwasserspeicher-Nenninhalt" (bedarfswerte_NWGTrinkwarmwasserspeicher_Nenninhalt v)],
                                                                               [XSD.Helpers.textElement "Trinkwarmwasserverteilung-Zirkulation" (XSD.Helpers.renderXsBool (bedarfswerte_NWGTrinkwarmwasserverteilung_Zirkulation v))],
                                                                               map renderKaelteanlage (bedarfswerte_NWGKaelteanlages v),
                                                                               [XSD.Helpers.textElement "Deckungsanteil-RLT-Kuehlung" (bedarfswerte_NWGDeckungsanteil_RLT_Kuehlung v)],
                                                                               [XSD.Helpers.textElement "Deckungsanteil-Direkte-Raumkuehlung" (bedarfswerte_NWGDeckungsanteil_Direkte_Raumkuehlung v)],
                                                                               map renderRLT_System (bedarfswerte_NWGRLT_Systems v),
                                                                               [XSD.Helpers.textElement "Automatisierungsgrad" (bedarfswerte_NWGAutomatisierungsgrad v)],
                                                                               [XSD.Helpers.textElement "Automatisierungsgrad-Technisches-Gebaeudemanagement" (bedarfswerte_NWGAutomatisierungsgrad_Technisches_Gebaeudemanagement v)],
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "angerechneter-lokaler-erneuerbarer-Strom" x]) (bedarfswerte_NWGAngerechneter_lokaler_erneuerbarer_Strom v),
                                                                               [XSD.Helpers.textElement "Innovationsklausel" (XSD.Helpers.renderXsBool (bedarfswerte_NWGInnovationsklausel v))],
                                                                               [XSD.Helpers.textElement "Quartiersregelung" (XSD.Helpers.renderXsBool (bedarfswerte_NWGQuartiersregelung v))],
                                                                               [XSD.Helpers.textElement "Primaerenergiebedarf-Hoechstwert-Bestand" (bedarfswerte_NWGPrimaerenergiebedarf_Hoechstwert_Bestand v)],
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Endenergiebedarf-Hoechstwert-Bestand" x]) (bedarfswerte_NWGEndenergiebedarf_Hoechstwert_Bestand v),
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Treibhausgasemissionen-Hoechstwert-Bestand" x]) (bedarfswerte_NWGTreibhausgasemissionen_Hoechstwert_Bestand v),
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Primaerenergiebedarf-Hoechstwert-Neubau" x]) (bedarfswerte_NWGPrimaerenergiebedarf_Hoechstwert_Neubau v),
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Endenergiebedarf-Hoechstwert-Neubau" x]) (bedarfswerte_NWGEndenergiebedarf_Hoechstwert_Neubau v),
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Treibhausgasemissionen-Hoechstwert-Neubau" x]) (bedarfswerte_NWGTreibhausgasemissionen_Hoechstwert_Neubau v),
                                                                               map renderEnergietraeger_Liste (bedarfswerte_NWGEnergietraeger_Listes v),
                                                                               [XSD.Helpers.textElement "Endenergiebedarf-Waerme-NGF" (bedarfswerte_NWGEndenergiebedarf_Waerme_NGF v)],
                                                                               [XSD.Helpers.textElement "Endenergiebedarf-Strom-NGF" (bedarfswerte_NWGEndenergiebedarf_Strom_NGF v)],
                                                                               [XSD.Helpers.textElement "Endenergiebedarf-Gesamt-NGF" (bedarfswerte_NWGEndenergiebedarf_Gesamt_NGF v)],
                                                                               [XSD.Helpers.textElement "Primaerenergiebedarf-NGF" (bedarfswerte_NWGPrimaerenergiebedarf_NGF v)],
                                                                               [XSD.Helpers.textElement "Ein-Zonen-Modell" (XSD.Helpers.renderXsBool (bedarfswerte_NWGEin_Zonen_Modell v))],
                                                                               [XSD.Helpers.textElement "Vereinfachte-Datenaufnahme" (XSD.Helpers.renderXsBool (bedarfswerte_NWGVereinfachte_Datenaufnahme v))],
                                                                               [XSD.Helpers.textElement "Vereinfachungen-18599-1-D" (XSD.Helpers.renderXsBool (bedarfswerte_NWGVereinfachungen_18599_1_D v))],
                                                                               [XSD.Helpers.textElement "Anteil-an-Waermeenergiebedarf-Berechnung" (XSD.Helpers.renderXsBool (bedarfswerte_NWGAnteil_an_Waermeenergiebedarf_Berechnung v))],
                                                                               [XSD.Helpers.textElement "Weitere-Eintraege-und-Erlaeuterungen-in-der-Anlage" (XSD.Helpers.renderXsBool (bedarfswerte_NWGWeitere_Eintraege_und_Erlaeuterungen_in_der_Anlage v))],
                                                                               map renderAngaben_erneuerbare_Energien_65EE_Regel (bedarfswerte_NWGAngaben_erneuerbare_Energien_65EE_Regels v),
                                                                               map renderAngaben_erneuerbare_Energien_keine_65EE_Regel (bedarfswerte_NWGAngaben_erneuerbare_Energien_keine_65EE_Regels v),
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Sommerlicher-Waermeschutz" x]) (bedarfswerte_NWGSommerlicher_Waermeschutz v),
                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Treibhausgasemissionen-Zusaetzliche-Verbrauchsdaten" x]) (bedarfswerte_NWGTreibhausgasemissionen_Zusaetzliche_Verbrauchsdaten v),
                                                                               maybe [] (\x -> [renderZusaetzliche_Verbrauchsdaten x]) (bedarfswerte_NWGZusaetzliche_Verbrauchsdaten v)])
instance XSD.Helpers.XSDParseable Bedarfswerte_NWG
    where {parseXML = parseBedarfswerte_NWG;
           renderXML = renderBedarfswerte_NWG}
data Nichtwohngebaeude
    = Nichtwohngebaeude {nichtwohngebaeudeHauptnutzung_Gebaeudekategorie :: T.Text,
                         nichtwohngebaeudeHauptnutzung_Gebaeudekategorie_Sonstiges_Beschreibung :: (Maybe T.Text),
                         nichtwohngebaeudeNettogrundflaeche :: T.Text,
                         nichtwohngebaeudeVerbrauchswerte_NWG :: (Maybe Verbrauchswerte_NWG),
                         nichtwohngebaeudeBedarfswerte_NWG :: (Maybe Bedarfswerte_NWG)}
    deriving (Show, Eq)
parseNichtwohngebaeude :: Data.XML.Types.Element ->
                          XSD.Helpers.Validation Nichtwohngebaeude
parseNichtwohngebaeude el = XSD.Helpers.parseSequenceChildren "Nichtwohngebaeude" el (((((Nichtwohngebaeude <$> XSD.Helpers.seqRequired "Hauptnutzung-Gebaeudekategorie" Just) <*> XSD.Helpers.seqOptional "Hauptnutzung-Gebaeudekategorie-Sonstiges-Beschreibung" Just) <*> XSD.Helpers.seqRequired "Nettogrundflaeche" Just) <*> XSD.Helpers.seqOptionalComplex "Verbrauchswerte-NWG" parseVerbrauchswerte_NWG) <*> XSD.Helpers.seqOptionalComplex "Bedarfswerte-NWG" parseBedarfswerte_NWG)
renderNichtwohngebaeude :: Nichtwohngebaeude ->
                           Data.XML.Types.Element
renderNichtwohngebaeude v = XSD.Helpers.wrapElement "Nichtwohngebaeude" (concat [[XSD.Helpers.textElement "Hauptnutzung-Gebaeudekategorie" (nichtwohngebaeudeHauptnutzung_Gebaeudekategorie v)],
                                                                                 maybe [] (\x -> [XSD.Helpers.textElement "Hauptnutzung-Gebaeudekategorie-Sonstiges-Beschreibung" x]) (nichtwohngebaeudeHauptnutzung_Gebaeudekategorie_Sonstiges_Beschreibung v),
                                                                                 [XSD.Helpers.textElement "Nettogrundflaeche" (nichtwohngebaeudeNettogrundflaeche v)],
                                                                                 maybe [] (\x -> [renderVerbrauchswerte_NWG x]) (nichtwohngebaeudeVerbrauchswerte_NWG v),
                                                                                 maybe [] (\x -> [renderBedarfswerte_NWG x]) (nichtwohngebaeudeBedarfswerte_NWG v)])
instance XSD.Helpers.XSDParseable Nichtwohngebaeude
    where {parseXML = parseNichtwohngebaeude;
           renderXML = renderNichtwohngebaeude}
data Modernisierungsempfehlungen
    = Modernisierungsempfehlungen {modernisierungsempfehlungenNummer :: T.Text,
                                   modernisierungsempfehlungenBauteil_Anlagenteil :: T.Text,
                                   modernisierungsempfehlungenMassnahmenbeschreibung :: T.Text,
                                   modernisierungsempfehlungenModernisierungskombination :: T.Text,
                                   modernisierungsempfehlungenAmortisation :: (Maybe T.Text),
                                   modernisierungsempfehlungenSpezifische_Kosten :: (Maybe T.Text)}
    deriving (Show, Eq)
parseModernisierungsempfehlungen :: Data.XML.Types.Element ->
                                    XSD.Helpers.Validation Modernisierungsempfehlungen
parseModernisierungsempfehlungen el = XSD.Helpers.parseSequenceChildren "Modernisierungsempfehlungen" el ((((((Modernisierungsempfehlungen <$> XSD.Helpers.seqRequired "Nummer" Just) <*> XSD.Helpers.seqRequired "Bauteil-Anlagenteil" Just) <*> XSD.Helpers.seqRequired "Massnahmenbeschreibung" Just) <*> XSD.Helpers.seqRequired "Modernisierungskombination" Just) <*> XSD.Helpers.seqOptional "Amortisation" Just) <*> XSD.Helpers.seqOptional "spezifische-Kosten" Just)
renderModernisierungsempfehlungen :: Modernisierungsempfehlungen ->
                                     Data.XML.Types.Element
renderModernisierungsempfehlungen v = XSD.Helpers.wrapElement "Modernisierungsempfehlungen" (concat [[XSD.Helpers.textElement "Nummer" (modernisierungsempfehlungenNummer v)],
                                                                                                     [XSD.Helpers.textElement "Bauteil-Anlagenteil" (modernisierungsempfehlungenBauteil_Anlagenteil v)],
                                                                                                     [XSD.Helpers.textElement "Massnahmenbeschreibung" (modernisierungsempfehlungenMassnahmenbeschreibung v)],
                                                                                                     [XSD.Helpers.textElement "Modernisierungskombination" (modernisierungsempfehlungenModernisierungskombination v)],
                                                                                                     maybe [] (\x -> [XSD.Helpers.textElement "Amortisation" x]) (modernisierungsempfehlungenAmortisation v),
                                                                                                     maybe [] (\x -> [XSD.Helpers.textElement "spezifische-Kosten" x]) (modernisierungsempfehlungenSpezifische_Kosten v)])
instance XSD.Helpers.XSDParseable Modernisierungsempfehlungen
    where {parseXML = parseModernisierungsempfehlungen;
           renderXML = renderModernisierungsempfehlungen}
data Energieausweis_Daten
    = Energieausweis_Daten {energieausweis_DatenGesetzesgrundlage :: T.Text,
                            energieausweis_DatenRechtsstand :: T.Text,
                            energieausweis_DatenRechtsstand_Grund :: T.Text,
                            energieausweis_DatenRegistriernummer :: T.Text,
                            energieausweis_DatenAusstellungsdatum :: T.Text,
                            energieausweis_DatenBundesland :: T.Text,
                            energieausweis_DatenPostleitzahl :: T.Text,
                            energieausweis_DatenGebaeudeteil :: T.Text,
                            energieausweis_DatenBaujahr_Gebaeude :: T.Text,
                            energieausweis_DatenAltersklasse_Gebaeude :: T.Text,
                            energieausweis_DatenBaujahr_Waermeerzeuger :: T.Text,
                            energieausweis_DatenAltersklasse_Waermeerzeuger :: T.Text,
                            energieausweis_DatenWesentliche_Energietraeger_Heizung :: T.Text,
                            energieausweis_DatenWesentliche_Energietraeger_Warmwasser :: T.Text,
                            energieausweis_DatenErneuerbare_Art :: T.Text,
                            energieausweis_DatenErneuerbare_Verwendung :: T.Text,
                            energieausweis_DatenLueftungsart_Fensterlueftung :: Bool,
                            energieausweis_DatenLueftungsart_Schachtlueftung :: Bool,
                            energieausweis_DatenLueftungsart_Anlage_o_WRG :: Bool,
                            energieausweis_DatenLueftungsart_Anlage_m_WRG :: Bool,
                            energieausweis_DatenKuehlungsart_passive_Kuehlung :: Bool,
                            energieausweis_DatenKuehlungsart_Strom :: Bool,
                            energieausweis_DatenKuehlungsart_Waerme :: Bool,
                            energieausweis_DatenKuehlungsart_gelieferte_Kaelte :: Bool,
                            energieausweis_DatenKeine_inspektionspflichtige_Anlage :: (Maybe Bool),
                            energieausweis_DatenAnzahl_Klimanlagen :: (Maybe T.Text),
                            energieausweis_DatenAnlage_groesser_12kW_ohneGA :: (Maybe Bool),
                            energieausweis_DatenAnlage_groesser_12kW_mitGA :: (Maybe Bool),
                            energieausweis_DatenAnlage_groesser_70kW :: (Maybe Bool),
                            energieausweis_DatenFaelligkeitsdatum_Inspektion :: (Maybe T.Text),
                            energieausweis_DatenNutzung_zur_Erfuellung_von_EE_neue_Anlage :: Bool,
                            energieausweis_DatenEE_Angabe_Warmwasser :: Bool,
                            energieausweis_DatenEE_Angabe_Heizung :: Bool,
                            energieausweis_DatenKeine_Pauschale_Erfuellungsoptionen_Anlagentyp :: (Maybe Bool),
                            energieausweis_DatenHausuebergabestation :: (Maybe Bool),
                            energieausweis_DatenWaermepumpe :: (Maybe Bool),
                            energieausweis_DatenStromdirektheizung :: (Maybe Bool),
                            energieausweis_DatenSolarthermische_Anlage :: (Maybe Bool),
                            energieausweis_DatenHeizungsanlage_Biomasse_Wasserstoff_Wasserstoffderivale :: (Maybe Bool),
                            energieausweis_DatenWaermepumpen_Hybridheizung :: (Maybe Bool),
                            energieausweis_DatenSolarthermie_Hybridheizung :: (Maybe Bool),
                            energieausweis_DatenDezentral_elektrische_Warmwasserbereitung :: (Maybe Bool),
                            energieausweis_DatenNutzung_bei_Bestandsanlagen :: Bool,
                            energieausweis_DatenTreibhausgasemissionen :: T.Text,
                            energieausweis_DatenAusstellungsanlass :: T.Text,
                            energieausweis_DatenDatenerhebung_Aussteller :: Bool,
                            energieausweis_DatenDatenerhebung_Eigentuemer :: Bool,
                            energieausweis_DatenWohngebaeude :: (Maybe Wohngebaeude),
                            energieausweis_DatenNichtwohngebaeude :: (Maybe Nichtwohngebaeude),
                            energieausweis_DatenEmpfehlungen_moeglich :: Bool,
                            energieausweis_DatenKeine_Modernisierung_Erweiterung_Vorhaben :: (Maybe Bool),
                            energieausweis_DatenModernisierung_Erweiterung_anzeigepflichtiges_Vorhaben :: (Maybe Bool),
                            energieausweis_DatenModernisierung_Erweiterung_genehmigungspflichtiges_Vorhaben :: (Maybe Bool),
                            energieausweis_DatenModernisierungsempfehlungens :: [Modernisierungsempfehlungen],
                            energieausweis_DatenSoftwarehersteller_Programm_Version :: (Maybe T.Text)}
    deriving (Show, Eq)
parseEnergieausweis_Daten :: Data.XML.Types.Element ->
                             XSD.Helpers.Validation Energieausweis_Daten
parseEnergieausweis_Daten el = XSD.Helpers.parseSequenceChildren "Energieausweis-Daten" el (((((((((((((((((((((((((((((((((((((((((((((((((((((((Energieausweis_Daten <$> XSD.Helpers.seqLift (XSD.Helpers.getAttr "Gesetzesgrundlage" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "Rechtsstand" el)) <*> XSD.Helpers.seqLift (XSD.Helpers.getAttr "Rechtsstand-Grund" el)) <*> XSD.Helpers.seqRequired "Registriernummer" Just) <*> XSD.Helpers.seqRequired "Ausstellungsdatum" Just) <*> XSD.Helpers.seqRequired "Bundesland" Just) <*> XSD.Helpers.seqRequired "Postleitzahl" Just) <*> XSD.Helpers.seqRequired "Gebaeudeteil" Just) <*> XSD.Helpers.seqRequired "Baujahr-Gebaeude" Just) <*> XSD.Helpers.seqRequired "Altersklasse-Gebaeude" Just) <*> XSD.Helpers.seqRequired "Baujahr-Waermeerzeuger" Just) <*> XSD.Helpers.seqRequired "Altersklasse-Waermeerzeuger" Just) <*> XSD.Helpers.seqRequired "wesentliche-Energietraeger-Heizung" Just) <*> XSD.Helpers.seqRequired "wesentliche-Energietraeger-Warmwasser" Just) <*> XSD.Helpers.seqRequired "Erneuerbare-Art" Just) <*> XSD.Helpers.seqRequired "Erneuerbare-Verwendung" Just) <*> XSD.Helpers.seqRequired "Lueftungsart-Fensterlueftung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Lueftungsart-Schachtlueftung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Lueftungsart-Anlage-o-WRG" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Lueftungsart-Anlage-m-WRG" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Kuehlungsart-passive-Kuehlung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Kuehlungsart-Strom" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Kuehlungsart-Waerme" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Kuehlungsart-gelieferte-Kaelte" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Keine-inspektionspflichtige-Anlage" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Anzahl-Klimanlagen" Just) <*> XSD.Helpers.seqOptional "Anlage-groesser-12kW-ohneGA" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Anlage-groesser-12kW-mitGA" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Anlage-groesser-70kW" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Faelligkeitsdatum-Inspektion" Just) <*> XSD.Helpers.seqRequired "Nutzung-zur-Erfuellung-von-EE-neue-Anlage" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "EE-Angabe-Warmwasser" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "EE-Angabe-Heizung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Keine-Pauschale-Erfuellungsoptionen-Anlagentyp" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Hausuebergabestation" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Waermepumpe" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Stromdirektheizung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Solarthermische-Anlage" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Heizungsanlage-Biomasse-Wasserstoff-Wasserstoffderivale" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Waermepumpen-Hybridheizung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Solarthermie-Hybridheizung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Dezentral-elektrische-Warmwasserbereitung" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Nutzung-bei-Bestandsanlagen" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Treibhausgasemissionen" Just) <*> XSD.Helpers.seqRequired "Ausstellungsanlass" Just) <*> XSD.Helpers.seqRequired "Datenerhebung-Aussteller" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqRequired "Datenerhebung-Eigentuemer" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptionalComplex "Wohngebaeude" parseWohngebaeude) <*> XSD.Helpers.seqOptionalComplex "Nichtwohngebaeude" parseNichtwohngebaeude) <*> XSD.Helpers.seqRequired "Empfehlungen-moeglich" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Keine-Modernisierung-Erweiterung-Vorhaben" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Modernisierung-Erweiterung-anzeigepflichtiges-Vorhaben" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptional "Modernisierung-Erweiterung-genehmigungspflichtiges-Vorhaben" XSD.Helpers.parseXsBool) <*> XSD.Helpers.seqOptionalListComplex "Modernisierungsempfehlungen" parseModernisierungsempfehlungen) <*> XSD.Helpers.seqOptional "Softwarehersteller-Programm-Version" Just)
renderEnergieausweis_Daten :: Energieausweis_Daten ->
                              Data.XML.Types.Element
renderEnergieausweis_Daten v = XSD.Helpers.wrapElementAttrs "Energieausweis-Daten" [XSD.Helpers.mkAttr "Gesetzesgrundlage" (energieausweis_DatenGesetzesgrundlage v),
                                                                                    XSD.Helpers.mkAttr "Rechtsstand" (energieausweis_DatenRechtsstand v),
                                                                                    XSD.Helpers.mkAttr "Rechtsstand-Grund" (energieausweis_DatenRechtsstand_Grund v)] (concat [[XSD.Helpers.textElement "Registriernummer" (energieausweis_DatenRegistriernummer v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Ausstellungsdatum" (energieausweis_DatenAusstellungsdatum v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Bundesland" (energieausweis_DatenBundesland v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Postleitzahl" (energieausweis_DatenPostleitzahl v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Gebaeudeteil" (energieausweis_DatenGebaeudeteil v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Baujahr-Gebaeude" (energieausweis_DatenBaujahr_Gebaeude v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Altersklasse-Gebaeude" (energieausweis_DatenAltersklasse_Gebaeude v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Baujahr-Waermeerzeuger" (energieausweis_DatenBaujahr_Waermeerzeuger v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Altersklasse-Waermeerzeuger" (energieausweis_DatenAltersklasse_Waermeerzeuger v)],
                                                                                                                                                                               [XSD.Helpers.textElement "wesentliche-Energietraeger-Heizung" (energieausweis_DatenWesentliche_Energietraeger_Heizung v)],
                                                                                                                                                                               [XSD.Helpers.textElement "wesentliche-Energietraeger-Warmwasser" (energieausweis_DatenWesentliche_Energietraeger_Warmwasser v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Erneuerbare-Art" (energieausweis_DatenErneuerbare_Art v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Erneuerbare-Verwendung" (energieausweis_DatenErneuerbare_Verwendung v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Lueftungsart-Fensterlueftung" (XSD.Helpers.renderXsBool (energieausweis_DatenLueftungsart_Fensterlueftung v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Lueftungsart-Schachtlueftung" (XSD.Helpers.renderXsBool (energieausweis_DatenLueftungsart_Schachtlueftung v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Lueftungsart-Anlage-o-WRG" (XSD.Helpers.renderXsBool (energieausweis_DatenLueftungsart_Anlage_o_WRG v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Lueftungsart-Anlage-m-WRG" (XSD.Helpers.renderXsBool (energieausweis_DatenLueftungsart_Anlage_m_WRG v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Kuehlungsart-passive-Kuehlung" (XSD.Helpers.renderXsBool (energieausweis_DatenKuehlungsart_passive_Kuehlung v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Kuehlungsart-Strom" (XSD.Helpers.renderXsBool (energieausweis_DatenKuehlungsart_Strom v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Kuehlungsart-Waerme" (XSD.Helpers.renderXsBool (energieausweis_DatenKuehlungsart_Waerme v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Kuehlungsart-gelieferte-Kaelte" (XSD.Helpers.renderXsBool (energieausweis_DatenKuehlungsart_gelieferte_Kaelte v))],
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Keine-inspektionspflichtige-Anlage" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenKeine_inspektionspflichtige_Anlage v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Anzahl-Klimanlagen" x]) (energieausweis_DatenAnzahl_Klimanlagen v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Anlage-groesser-12kW-ohneGA" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenAnlage_groesser_12kW_ohneGA v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Anlage-groesser-12kW-mitGA" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenAnlage_groesser_12kW_mitGA v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Anlage-groesser-70kW" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenAnlage_groesser_70kW v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Faelligkeitsdatum-Inspektion" x]) (energieausweis_DatenFaelligkeitsdatum_Inspektion v),
                                                                                                                                                                               [XSD.Helpers.textElement "Nutzung-zur-Erfuellung-von-EE-neue-Anlage" (XSD.Helpers.renderXsBool (energieausweis_DatenNutzung_zur_Erfuellung_von_EE_neue_Anlage v))],
                                                                                                                                                                               [XSD.Helpers.textElement "EE-Angabe-Warmwasser" (XSD.Helpers.renderXsBool (energieausweis_DatenEE_Angabe_Warmwasser v))],
                                                                                                                                                                               [XSD.Helpers.textElement "EE-Angabe-Heizung" (XSD.Helpers.renderXsBool (energieausweis_DatenEE_Angabe_Heizung v))],
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Keine-Pauschale-Erfuellungsoptionen-Anlagentyp" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenKeine_Pauschale_Erfuellungsoptionen_Anlagentyp v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Hausuebergabestation" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenHausuebergabestation v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Waermepumpe" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenWaermepumpe v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Stromdirektheizung" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenStromdirektheizung v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Solarthermische-Anlage" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenSolarthermische_Anlage v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Heizungsanlage-Biomasse-Wasserstoff-Wasserstoffderivale" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenHeizungsanlage_Biomasse_Wasserstoff_Wasserstoffderivale v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Waermepumpen-Hybridheizung" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenWaermepumpen_Hybridheizung v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Solarthermie-Hybridheizung" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenSolarthermie_Hybridheizung v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Dezentral-elektrische-Warmwasserbereitung" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenDezentral_elektrische_Warmwasserbereitung v),
                                                                                                                                                                               [XSD.Helpers.textElement "Nutzung-bei-Bestandsanlagen" (XSD.Helpers.renderXsBool (energieausweis_DatenNutzung_bei_Bestandsanlagen v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Treibhausgasemissionen" (energieausweis_DatenTreibhausgasemissionen v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Ausstellungsanlass" (energieausweis_DatenAusstellungsanlass v)],
                                                                                                                                                                               [XSD.Helpers.textElement "Datenerhebung-Aussteller" (XSD.Helpers.renderXsBool (energieausweis_DatenDatenerhebung_Aussteller v))],
                                                                                                                                                                               [XSD.Helpers.textElement "Datenerhebung-Eigentuemer" (XSD.Helpers.renderXsBool (energieausweis_DatenDatenerhebung_Eigentuemer v))],
                                                                                                                                                                               maybe [] (\x -> [renderWohngebaeude x]) (energieausweis_DatenWohngebaeude v),
                                                                                                                                                                               maybe [] (\x -> [renderNichtwohngebaeude x]) (energieausweis_DatenNichtwohngebaeude v),
                                                                                                                                                                               [XSD.Helpers.textElement "Empfehlungen-moeglich" (XSD.Helpers.renderXsBool (energieausweis_DatenEmpfehlungen_moeglich v))],
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Keine-Modernisierung-Erweiterung-Vorhaben" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenKeine_Modernisierung_Erweiterung_Vorhaben v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Modernisierung-Erweiterung-anzeigepflichtiges-Vorhaben" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenModernisierung_Erweiterung_anzeigepflichtiges_Vorhaben v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Modernisierung-Erweiterung-genehmigungspflichtiges-Vorhaben" (XSD.Helpers.renderXsBool x)]) (energieausweis_DatenModernisierung_Erweiterung_genehmigungspflichtiges_Vorhaben v),
                                                                                                                                                                               map renderModernisierungsempfehlungen (energieausweis_DatenModernisierungsempfehlungens v),
                                                                                                                                                                               maybe [] (\x -> [XSD.Helpers.textElement "Softwarehersteller-Programm-Version" x]) (energieausweis_DatenSoftwarehersteller_Programm_Version v)])
instance XSD.Helpers.XSDParseable Energieausweis_Daten
    where {parseXML = parseEnergieausweis_Daten;
           renderXML = renderEnergieausweis_Daten}
data GEG_Energieausweis
    = GEG_Energieausweis {gEG_EnergieausweisGebaeudebezogene_Daten :: (Maybe Gebaeudebezogene_Daten),
                          gEG_EnergieausweisEnergieausweis_Daten :: Energieausweis_Daten}
    deriving (Show, Eq)
parseGEG_Energieausweis :: Data.XML.Types.Element ->
                           XSD.Helpers.Validation GEG_Energieausweis
parseGEG_Energieausweis el = XSD.Helpers.parseSequenceChildren "GEG-Energieausweis" el ((GEG_Energieausweis <$> XSD.Helpers.seqOptionalComplex "Gebaeudebezogene-Daten" parseGebaeudebezogene_Daten) <*> XSD.Helpers.seqRequiredComplex "Energieausweis-Daten" parseEnergieausweis_Daten)
renderGEG_Energieausweis :: GEG_Energieausweis ->
                            Data.XML.Types.Element
renderGEG_Energieausweis v = XSD.Helpers.wrapElement "GEG-Energieausweis" (concat [maybe [] (\x -> [renderGebaeudebezogene_Daten x]) (gEG_EnergieausweisGebaeudebezogene_Daten v),
                                                                                   [renderEnergieausweis_Daten (gEG_EnergieausweisEnergieausweis_Daten v)]])
instance XSD.Helpers.XSDParseable GEG_Energieausweis
    where {parseXML = parseGEG_Energieausweis;
           renderXML = renderGEG_Energieausweis}
