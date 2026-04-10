{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Reusable testing utilities for XSD-generated parsers.
--
-- This module provides:
--
-- * Golden file generation ('writeGoldenFiles') for creating
--   @.expected@ and @.error.txt@ reference files.
-- * XML file discovery ('discoverXmlFiles') and parsing ('parseXmlFile').
-- * Golden-file test builders ('checkExpectedValue', 'checkExpectedErrors')
--   that can be used directly in any @tasty@ test suite.
-- * Template Haskell helper 'schemaTestCasesQ' for zero-maintenance test lists.
--
-- = Typical workflow
--
-- 1. Generate Haskell code from your XSD schema with @xsd-to-hs@.
-- 2. Write a small golden-file generator that calls 'writeGoldenFiles'
--    with your generated parser.
-- 3. Run the generator once to create reference files.
-- 4. Use 'checkExpectedValue' and 'checkExpectedErrors' in your test
--    suite to assert that parser output matches the golden files.
module XSD.Testing
  ( -- * XML file helpers
    parseXmlFile
  , discoverXmlFiles
    -- * Golden file generation
  , writeGoldenFiles
  , writeGoldenFilesMulti
    -- * Golden file checking (for use in test suites)
  , checkExpectedValue
  , checkExpectedErrors
  , expectedPath
  , errorPath
    -- * Template Haskell: automatic test case discovery
  , schemaTestCasesQ
  ) where

import qualified Data.List as List
import qualified Data.XML.Types
import qualified Text.XML as XML
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>), dropExtension, takeFileName)
import XSD.Helpers (Validation(..), XSDParseable(..))

import Language.Haskell.TH
import Data.Char (toLower)

-- | Parse an XML file and extract the root as a @Data.XML.Types.Element@.
parseXmlFile :: FilePath -> IO Data.XML.Types.Element
parseXmlFile path = do
  doc <- XML.readFile XML.def path
  pure $ XML.toXMLElement $ XML.documentRoot doc

-- | Discover XML files in a folder whose names start with the given prefix.
-- Returns sorted absolute paths.
discoverXmlFiles :: FilePath -> String -> IO [FilePath]
discoverXmlFiles folder prefix = do
  files <- listDirectory folder
  let matching = List.sort
        $ filter (\f -> prefix `List.isPrefixOf` f && ".xml" `List.isSuffixOf` f) files
  pure $ (folder </>) <$> matching

-- | The path where the expected value golden file lives for a given XML path.
-- @valid_basic.xml@ → @valid_basic.expected@
expectedPath :: FilePath -> FilePath
expectedPath xmlPath = dropExtension xmlPath ++ ".expected"

-- | The path where the error golden file lives for a given XML path.
-- @invalid_swapped.xml@ → @invalid_swapped.error.txt@
errorPath :: FilePath -> FilePath
errorPath xmlPath = dropExtension xmlPath ++ ".error.txt"

-- =========================================================
--  Golden file generation
-- =========================================================

-- | Scan a directory for @.xml@ files and run the given parser on each.
--
-- * For files where the parser succeeds, write @\<basename\>.expected@
--   containing @show value@.
-- * For files where the parser fails, write @\<basename\>.error.txt@
--   containing the error messages (one per line).
--
-- Existing golden files are overwritten.
--
-- === Example
--
-- @
-- import XSD.Helpers (Validation(..), XSDParseable(..))
-- import XSD.Testing (writeGoldenFiles)
-- import Generated.Simple (parsePerson)
--
-- main :: IO ()
-- main = writeGoldenFiles
--          (\\el -> show \<$\> parsePerson el)
--          "test\/schemas\/simple"
-- @
writeGoldenFiles
  :: (Data.XML.Types.Element -> Validation String)
     -- ^ Type-erased parser.  Typically @(\\el -> show \<$\> parseFoo el)@.
  -> FilePath
     -- ^ Directory containing @.xml@ files (and the schema).
  -> IO ()
writeGoldenFiles parser dir = do
  xmlFiles <- discoverAllXmlFiles dir
  mapM_ (processFile parser) xmlFiles

-- | Like 'writeGoldenFiles' but for schemas with multiple root elements.
-- Each XML file is matched to a parser by filename prefix.
--
-- === Example
--
-- @
-- writeGoldenFilesMulti
--   [ ("circle",    \\el -> show \<$\> parseCircle el)
--   , ("rectangle", \\el -> show \<$\> parseRectangle el)
--   , ("triangle",  \\el -> show \<$\> parseTriangle el)
--   ]
--   "test\/schemas\/shapes"
-- @
--
-- A file named @valid_circle.xml@ or @invalid_circle_missing_color.xml@
-- will be processed with @parseCircle@.  Files whose name (after stripping
-- the @valid_@ / @invalid_@ prefix) does not start with any of the
-- supplied root names are silently skipped.
writeGoldenFilesMulti
  :: [(String, Data.XML.Types.Element -> Validation String)]
     -- ^ List of @(rootName, parser)@ pairs.
  -> FilePath
     -- ^ Directory containing @.xml@ files.
  -> IO ()
writeGoldenFilesMulti parsers dir = do
  xmlFiles <- discoverAllXmlFiles dir
  mapM_ processOne xmlFiles
  where
    processOne xmlPath = case selectParser xmlPath of
      Nothing -> putStrLn $ "  skipped " ++ xmlPath ++ " (no matching parser)"
      Just p  -> processFile p xmlPath

    -- Strip the valid_/invalid_ prefix and match the root name.
    selectParser xmlPath =
      let base = takeFileName (dropExtension xmlPath)
          stripped
            | "valid_"   `List.isPrefixOf` base = drop 6 base  -- len "valid_"
            | "invalid_" `List.isPrefixOf` base = drop 8 base  -- len "invalid_"
            | otherwise = base
      in  List.lookup
            True
            [ (rootName `List.isPrefixOf` stripped, parser)
            | (rootName, parser) <- parsers
            ]

-- | Like 'discoverXmlFiles' but returns all @.xml@ files in the directory.
discoverAllXmlFiles :: FilePath -> IO [FilePath]
discoverAllXmlFiles folder = do
  files <- listDirectory folder
  let xmls = List.sort $ filter (".xml" `List.isSuffixOf`) files
  pure $ (folder </>) <$> xmls

processFile
  :: (Data.XML.Types.Element -> Validation String)
  -> FilePath
  -> IO ()
processFile parser xmlPath = do
  el <- parseXmlFile xmlPath
  case parser el of
    Success showVal -> do
      writeFile (expectedPath xmlPath) showVal
      putStrLn $ "  wrote " ++ expectedPath xmlPath
    Failure errs -> do
      writeFile (errorPath xmlPath) (unlines errs)
      putStrLn $ "  wrote " ++ errorPath xmlPath

-- =========================================================
--  Golden file checking
-- =========================================================

-- | Compare a parsed value's 'show' representation against the
-- @.expected@ golden file next to the XML file.
-- If the golden file does not yet exist the check is skipped.
--
-- Returns 'Nothing' on success (or missing file), @Just msg@ on mismatch.
checkExpectedValue :: FilePath -> String -> IO (Maybe String)
checkExpectedValue xmlPath showVal = do
  let path = expectedPath xmlPath
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      expected <- readFile path
      let expected' = rstrip expected
      if showVal == expected'
        then pure Nothing
        else pure $ Just $
          "Value mismatch for " ++ xmlPath
          ++ "\n  expected: " ++ expected'
          ++ "\n  actual:   " ++ showVal

-- | Compare error messages against the @.error.txt@ golden file next
-- to the XML file.
-- If the golden file does not yet exist the check is skipped.
--
-- Returns 'Nothing' on success (or missing file), @Just msg@ on mismatch.
checkExpectedErrors :: FilePath -> [String] -> IO (Maybe String)
checkExpectedErrors xmlPath errs = do
  let path = errorPath xmlPath
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      expected <- readFile path
      let actual = unlines errs
      if actual == expected
        then pure Nothing
        else pure $ Just $
          "Error mismatch for " ++ xmlPath
          ++ "\n  expected: " ++ show expected
          ++ "\n  actual:   " ++ show actual

-- | Strip trailing whitespace/newlines.
rstrip :: String -> String
rstrip = reverse . dropWhile (`elem` (" \t\n\r" :: String)) . reverse

-- =========================================================
--  Template Haskell: automatic test case discovery
-- =========================================================

-- | Produce at compile time the list of all @(generatorName, schemaName, parser)@
-- triples by inspecting every @XSDParseable Root@ instance in scope.
--
-- Each generated module in @Generated.\<Generator\>.\<Schema\>@ that has
-- content exports @instance XSDParseable Root@.  This splice discovers all
-- such instances and builds the corresponding parser expressions, giving a
-- fully automatic matrix of @(generator, schema)@ pairs.
--
-- The resulting expression has type
-- @[(String, String, Data.XML.Types.Element -> Validation String)]@.
--
-- Usage in @SpecCommon.hs@:
--
-- @
-- allSchemaTestCases :: [(String, String, Data.XML.Types.Element -> Validation String)]
-- allSchemaTestCases = $(schemaTestCasesQ)
-- @
schemaTestCasesQ :: Q Exp
schemaTestCasesQ = do
  -- Find every instance of XSDParseable in scope.
  instances <- reifyInstances ''XSDParseable [WildCardT]
  -- Keep only instances whose Root type lives in a Generated.*.* module.
  let triples = [ (gen, schema, modStr)
                | InstanceD _ _ (AppT _ (ConT rootName)) _ <- instances
                , let fullName = nameBase rootName  -- "Root"
                , fullName == "Root"
                , Just modStr <- [nameModule rootName]
                -- modStr is e.g. "Generated.Bootstrap.Shapes"
                , Just (gen, schema) <- [parseGenSchema modStr]
                ]
  -- Sort for deterministic output.
  let sorted = List.sortOn (\(g, s, _) -> (g, s)) triples
  -- Build the list expression: [ (gen, schema, \el -> fmap show (Mod.parseXML el)) ]
  listE [ tupE [ stringE gen
               , stringE (map toLower schema)
               , [| \el -> fmap show ($(varE (mkName (modStr ++ ".parseXML"))) el) |]
               ]
        | (gen, schema, modStr) <- sorted
        ]
  where
    -- Parse "Generated.Bootstrap.Shapes" into Just ("Bootstrap", "Shapes").
    -- Returns Nothing for anything not matching that 3-segment pattern.
    parseGenSchema :: String -> Maybe (String, String)
    parseGenSchema s =
      case splitDots s of
        ["Generated", gen, schema] -> Just (gen, schema)
        _                          -> Nothing

    splitDots :: String -> [String]
    splitDots [] = []
    splitDots s  =
      let (w, rest) = break (== '.') s
      in w : case rest of
               []     -> []
               (_:rs) -> splitDots rs
