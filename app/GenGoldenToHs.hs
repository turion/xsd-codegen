{-# LANGUAGE OverloadedStrings #-}

-- | Regenerate all golden Haskell files from their corresponding
-- @test\/schemas\/*\/schema.xsd@ files.
--
-- Writes three variants per schema:
--
--   * @test\/Generated\/Bootstrap\/<Name>.hs@  — via BootstrapSchema + GenerateBootstrap
--   * @test\/Generated\/Generate1\/<Name>.hs@  — via GeneratedXSDSchema  + Generate1
--   * @test\/Generated\/Generate2\/<Name>.hs@  — via GeneratedXSDSchema2 + Generate2
--
-- Also regenerates:
--
--   * @src\/XSD\/GeneratedXSDSchema.hs@   — via BootstrapSchema + GenerateBootstrap
--   * @src\/XSD\/GeneratedXSDSchema2.hs@  — via GeneratedXSDSchema  + Generate1
--
-- Run with:
--
-- @
-- cabal run xsd-golden-to-hs
-- @
module Main where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Text.XML as XML
import qualified XSD.BootstrapSchema as B
import XSD.GenerateBootstrap (generateHaskellCode)
import qualified XSD.GeneratedXSDSchema as G1
import qualified XSD.GeneratedXSDSchema2 as G2
import qualified XSD.Generate1
import qualified XSD.Generate2
import qualified XSD.Helpers
import XSD.Generate.Helpers (xmlConduitToDataXml, capitalize)
import Language.Haskell.TH.Syntax (runQ)
import Control.Monad (filterM)
import System.FilePath ((</>))
import System.Directory (listDirectory, doesFileExist, createDirectoryIfMissing)

main :: IO ()
main = do
  -- Regenerate src/XSD/GeneratedXSDSchema.hs via BootstrapSchema + GenerateBootstrap
  processBootstrap "XMLSchema.xsd" "src" "XSD.GeneratedXSDSchema" "XSD/GeneratedXSDSchema.hs"
  -- Regenerate src/XSD/GeneratedXSDSchema2.hs via GeneratedXSDSchema + Generate1.
  -- This must succeed; if it fails the build is broken.
  processG1Strict "XMLSchema.xsd" "src" "XSD.GeneratedXSDSchema2" "XSD/GeneratedXSDSchema2.hs"

  -- Create output directories
  let genBase = "test" </> "Generated"
  mapM_ (createDirectoryIfMissing True . (genBase </>)) ["Bootstrap", "Generate1", "Generate2"]

  -- Discover all schemas
  let schemasBase = "test" </> "schemas"
  schemas <- discoverSchemas schemasBase

  -- Write all three variants for each schema
  mapM_ (processAllGenerators schemasBase genBase) schemas

-- | Discover all subdirectories of the schemas folder that contain a schema.xsd.
discoverSchemas :: FilePath -> IO [(FilePath, String)]
discoverSchemas schemasBase = do
  entries <- listDirectory schemasBase
  let toEntry dir = (dir, capitalize dir)
  fmap (map toEntry) $ filterM (\d -> doesFileExist (schemasBase </> d </> "schema.xsd")) entries

-- | Write Bootstrap, Generate1, and Generate2 variants for one schema.
processAllGenerators :: FilePath -> FilePath -> (FilePath, String) -> IO ()
processAllGenerators schemasBase genBase (schemaDir, modBase) = do
  let xsdFile = schemasBase </> schemaDir </> "schema.xsd"
      outFile  = modBase ++ ".hs"
  processBootstrap xsdFile (genBase </> "Bootstrap")  ("Generated.Bootstrap."  ++ modBase) outFile
  processG1        xsdFile (genBase </> "Generate1")  ("Generated.Generate1."  ++ modBase) outFile
  processG2        xsdFile (genBase </> "Generate2")  ("Generated.Generate2."  ++ modBase) outFile

-- | Regenerate via BootstrapSchema + GenerateBootstrap.
processBootstrap :: FilePath -> FilePath -> String -> FilePath -> IO ()
processBootstrap inp outDir modName outFile = do
  let out = outDir </> outFile
  content <- TIO.readFile inp
  case B.parseSchema content of
    Left err -> putStrLn $ "Bootstrap schema parse error in " ++ inp ++ ": " ++ err
    Right bSchema -> do
      code <- runQ (generateHaskellCode modName bSchema)
      TIO.writeFile out code
      putStrLn $ inp ++ " -> " ++ out

-- | Minimal module stub written when a generator cannot process a schema.
moduleStub :: String -> T.Text
moduleStub modName =
  "-- This module could not be generated from the schema.\n"
  <> "module " <> T.pack modName <> " where\n"

-- | Like 'processG1' but aborts with an error instead of writing a stub.
-- Used for library files that must always be generated successfully.
processG1Strict :: FilePath -> FilePath -> String -> FilePath -> IO ()
processG1Strict inp outDir modName outFile = do
  let out = outDir </> outFile
  content <- TIO.readFile inp
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> error $ "XML parse error in " ++ inp ++ ": " ++ show err
    Right doc -> do
      let rootElem = xmlConduitToDataXml (XML.documentRoot doc)
      case G1.parseSchema rootElem of
        XSD.Helpers.Failure errs ->
          error $ "G1 schema parse error in " ++ inp ++ ":\n"
               ++ unlines (map ("  " ++) errs)
        XSD.Helpers.Success gSchema -> do
          code <- runQ (XSD.Generate1.generateHaskellCode modName gSchema)
          TIO.writeFile out code
          putStrLn $ inp ++ " -> " ++ out

-- | Regenerate via GeneratedXSDSchema + Generate1.
processG1 :: FilePath -> FilePath -> String -> FilePath -> IO ()
processG1 inp outDir modName outFile = do
  let out = outDir </> outFile
  content <- TIO.readFile inp
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> do
      putStrLn $ "XML parse error in " ++ inp ++ ": " ++ show err
      TIO.writeFile out (moduleStub modName)
    Right doc -> do
      let rootElem = xmlConduitToDataXml (XML.documentRoot doc)
      case G1.parseSchema rootElem of
        XSD.Helpers.Failure errs -> do
          putStrLn $ "G1 schema parse error in " ++ inp ++ ":"
          mapM_ (putStrLn . ("  " ++)) errs
          TIO.writeFile out (moduleStub modName)
        XSD.Helpers.Success gSchema -> do
          code <- runQ (XSD.Generate1.generateHaskellCode modName gSchema)
          TIO.writeFile out code
          putStrLn $ inp ++ " -> " ++ out

-- | Regenerate via GeneratedXSDSchema2 + Generate2.
processG2 :: FilePath -> FilePath -> String -> FilePath -> IO ()
processG2 inp outDir modName outFile = do
  let out = outDir </> outFile
  content <- TIO.readFile inp
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> do
      putStrLn $ "XML parse error in " ++ inp ++ ": " ++ show err
      TIO.writeFile out (moduleStub modName)
    Right doc -> do
      let rootElem = xmlConduitToDataXml (XML.documentRoot doc)
      case G2.parseSchema rootElem of
        XSD.Helpers.Failure errs -> do
          putStrLn $ "G2 schema parse error in " ++ inp ++ ":"
          mapM_ (putStrLn . ("  " ++)) errs
          TIO.writeFile out (moduleStub modName)
        XSD.Helpers.Success gSchema -> do
          code <- runQ (XSD.Generate2.generateHaskellCode modName gSchema)
          TIO.writeFile out code
          putStrLn $ inp ++ " -> " ++ out
