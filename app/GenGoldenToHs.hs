{-# LANGUAGE OverloadedStrings #-}

-- | Regenerate all @test\/Generated\/*.hs@ golden Haskell files from
-- their corresponding @test\/schemas\/*\/schema.xsd@ files.
--
-- Run with:
--
-- @
-- cabal run xsd-golden-to-hs
-- @
--
-- Re-run this after changing @GenerateBootstrap@, @Generate1@, or any
-- schema in @test\/schemas\/@, then commit the updated golden files.
module Main where

import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Text.XML as XML
import qualified XSD.BootstrapSchema as B
import XSD.GenerateBootstrap (generateHaskellCode)
import qualified XSD.GeneratedXSDSchema as G
import qualified XSD.Generate1 as G1
import qualified XSD.Helpers
import XSD.Generate.Helpers (xmlConduitToDataXml, capitalize)
import Language.Haskell.TH.Syntax (runQ)
import Control.Monad (filterM)
import System.FilePath ((</>))
import System.Directory (listDirectory, doesFileExist)

main :: IO ()
main = do
  -- Regenerate src/XSD/GeneratedXSDSchema.hs via BootstrapSchema + GenerateBootstrap
  processBootstrap "XMLSchema.xsd" "src" "XSD.GeneratedXSDSchema" "XSD/GeneratedXSDSchema.hs"
  -- Regenerate src/XSD/GeneratedXSDSchema2.hs via GeneratedXSDSchema + Generate1
  processG1 "XMLSchema.xsd" "src" "XSD.GeneratedXSDSchema2" "XSD/GeneratedXSDSchema2.hs"
  -- Discover and regenerate test/Generated/*.hs via GeneratedXSDSchema + Generate1
  let schemasBase = "test" </> "schemas"
      generatedBase = "test" </> "Generated"
  schemas <- discoverSchemas schemasBase
  mapM_ (processG1Schema schemasBase generatedBase) schemas

-- | Discover all subdirectories of the schemas folder that contain a schema.xsd.
-- Returns entries of (dirName, moduleName, outputFile).
discoverSchemas :: FilePath -> IO [(FilePath, String, FilePath)]
discoverSchemas schemasBase = do
  entries <- listDirectory schemasBase
  let toEntry dir =
        let modBase = capitalize dir
            modName = "Generated." ++ modBase
            outFile = modBase ++ ".hs"
        in (dir, modName, outFile)
  fmap (map toEntry) $ filterM (\d -> doesFileExist (schemasBase </> d </> "schema.xsd")) entries

-- | Regenerate via BootstrapSchema + GenerateBootstrap (for GeneratedXSDSchema.hs)
processBootstrap :: FilePath -> FilePath -> String -> FilePath -> IO ()
processBootstrap inp srcDir modName outFile = do
  let out = srcDir </> outFile
  content <- TIO.readFile inp
  case B.parseSchema content of
    Left err -> putStrLn $ "Bootstrap schema parse error in " ++ inp ++ ": " ++ err
    Right bSchema -> do
      code <- runQ (generateHaskellCode modName bSchema)
      TIO.writeFile out code
      putStrLn $ inp ++ " -> " ++ out

-- | Regenerate via GeneratedXSDSchema + Generate1 (for GeneratedXSDSchema2.hs or any single schema)
processG1 :: FilePath -> FilePath -> String -> FilePath -> IO ()
processG1 inp srcDir modName outFile = do
  let out = srcDir </> outFile
  content <- TIO.readFile inp
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> putStrLn $ "XML parse error in " ++ inp ++ ": " ++ show err
    Right doc -> do
      let rootElem = xmlConduitToDataXml (XML.documentRoot doc)
      case G.parseSchema rootElem of
        XSD.Helpers.Failure errs -> do
          putStrLn $ "Schema parse error in " ++ inp ++ ":"
          mapM_ (putStrLn . ("  " ++)) errs
        XSD.Helpers.Success gSchema -> do
          code <- runQ (G1.generateHaskellCode modName gSchema)
          TIO.writeFile out code
          putStrLn $ inp ++ " -> " ++ out

-- | Regenerate a test/Generated/*.hs file via GeneratedXSDSchema + Generate1
processG1Schema :: FilePath -> FilePath -> (FilePath, String, FilePath) -> IO ()
processG1Schema schemasBase generatedBase (schemaDir, modName, outFile) =
  processG1 (schemasBase </> schemaDir </> "schema.xsd") generatedBase modName outFile
