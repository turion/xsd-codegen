{-# LANGUAGE OverloadedStrings #-}

-- | Generate golden @.expected@ and @.error.txt@ files for all
-- XSD test schemas in @test\/schemas\/@.
--
-- Run with:
--
-- @
-- cabal run xsd-golden
-- @
--
-- When adding new test XML files, re-run this executable to
-- (re)generate the corresponding golden files.
module Main where

import qualified Data.XML.Types
import XSD.Helpers (Validation(..))
import XSD.Testing (writeGoldenFiles, writeGoldenFilesMulti)
import System.FilePath ((</>))

import qualified Generated.Address
import qualified Generated.Book
import qualified Generated.Config
import qualified Generated.Coordinates
import qualified Generated.Employee
import qualified Generated.Invoice
import qualified Generated.Library
import qualified Generated.Measurement
import qualified Generated.Messages
import qualified Generated.Product
import qualified Generated.Sensor
import qualified Generated.Shapes
import qualified Generated.Simple
import qualified Generated.Student
import qualified Generated.Vehicles
import qualified Generated.Weather
import qualified Generated.Energy
import qualified Generated.Choicelist
import qualified Generated.Ext_restrict
import qualified Generated.Extension_attrs
import qualified Generated.Restriction_attrs
import qualified Generated.Top_level_type

-- | Helper: wrap a 'Show'-able parser into a type-erased one.
showP :: (Show a) => (el -> Validation a) -> el -> Validation String
showP p el = show <$> p el

main :: IO ()
main = do
  let base = "test" </> "schemas"
  run base "address"     (showP Generated.Address.parseAddress)
  run base "book"        (showP Generated.Book.parseBook)
  run base "config"      (showP Generated.Config.parseConfig)
  run base "coordinates" (showP Generated.Coordinates.parseCoordinates)
  run base "employee"    (showP Generated.Employee.parseEmployee)
  run base "invoice"     (showP Generated.Invoice.parseInvoice)
  run base "measurement" (showP Generated.Measurement.parseMeasurement)
  run base "product"     (showP Generated.Product.parseProduct)
  run base "sensor"      (showP Generated.Sensor.parseSensor)
  run base "simple"      (showP Generated.Simple.parsePerson)
  run base "student"     (showP Generated.Student.parseStudent)
  run base "weather"     (showP Generated.Weather.parseWeather)
  run base "energy"      (showP Generated.Energy.parseGEG_Energieausweis)
  run base "choicelist"   (showP Generated.Choicelist.parseContainer)
  run base "ext_restrict"     (showP Generated.Ext_restrict.parseWidget)
  run base "extension_attrs"   (showP Generated.Extension_attrs.parseItem)
  run base "restriction_attrs" (showP Generated.Restriction_attrs.parseItem)
  run base "top_level_type"    (showP Generated.Top_level_type.parseItem)
  -- Multi-root: use per-element parsers so golden files match individual tests
  runMulti base "shapes"
    [ ("circle",    showP Generated.Shapes.parseCircle)
    , ("rectangle", showP Generated.Shapes.parseRectangle)
    , ("triangle",  showP Generated.Shapes.parseTriangle)
    ]
  runMulti base "messages"
    [ ("email", showP Generated.Messages.parseEmail)
    , ("sms",   showP Generated.Messages.parseSms)
    ]
  runMulti base "vehicles"
    [ ("car",     showP Generated.Vehicles.parseCar)
    , ("bicycle", showP Generated.Vehicles.parseBicycle)
    , ("truck",   showP Generated.Vehicles.parseTruck)
    ]
  runMulti base "library"
    [ ("book", showP Generated.Library.parseBook)
    , ("dvd",  showP Generated.Library.parseDvd)
    ]

run :: FilePath -> String -> (Data.XML.Types.Element -> Validation String) -> IO ()
run base name parser = do
  putStrLn $ "=== " ++ name ++ " ==="
  writeGoldenFiles parser (base </> name)

runMulti :: FilePath -> String -> [(String, Data.XML.Types.Element -> Validation String)] -> IO ()
runMulti base name parsers = do
  putStrLn $ "=== " ++ name ++ " ==="
  writeGoldenFilesMulti parsers (base </> name)
