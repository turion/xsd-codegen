{-# LANGUAGE OverloadedStrings #-}

-- | Uses GeneratedXSDSchema2 to parse the XSD,
-- converts to BootstrapSchema via Generate2, then generates code.
module Main where

import Options.Applicative
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Text.XML as XML
import qualified XSD.GeneratedXSDSchema2 as G
import qualified XSD.Helpers
import XSD.Generate2 (generateHaskellCode)
import XSD.Generate.Helpers (xmlConduitToDataXml, expandInputs, deriveOutputPath, filePathToModuleName)
import Language.Haskell.TH.Syntax (runQ)
import System.FilePath ((</>), takeExtension)
import Control.Monad (forM_)

data Options = Options
  { inputFiles :: [FilePath]
  , outputPath :: FilePath
  }

options :: Parser Options
options = Options
  <$> some (strArgument
      ( metavar "INPUT..."
     <> help "Input XSD file(s), or directories containing schema.xsd" ))
  <*> strOption
      ( long "output"
     <> short 'o'
     <> metavar "PATH"
     <> help "Output file or directory."
     <> value ""
     <> showDefault )

main :: IO ()
main = do
  opts <- execParser $ info (options <**> helper)
    ( fullDesc
   <> progDesc "Generate Haskell code from XSD schema (using GeneratedXSDSchema2)"
   <> header "xsd-to-hs2 - XSD to Haskell converter (self-hosting, round 2)" )

  expanded <- expandInputs (inputFiles opts)

  case expanded of
    [single] | not (null (outputPath opts))
             , takeExtension (outputPath opts) == ".hs" -> do
        processOne single (outputPath opts)
    _ -> do
        let outDir = if null (outputPath opts) then "." else outputPath opts
        forM_ expanded $ \inp -> do
          let outFile = deriveOutputPath outDir inp
          processOne inp outFile

-- | Process a single schema file using GeneratedXSDSchema2 to parse
processOne :: FilePath -> FilePath -> IO ()
processOne inp out = do
  content <- TIO.readFile inp
  let modName = filePathToModuleName out
  -- Parse using xml-conduit to get the raw XML
  case XML.parseText XML.def (TL.fromStrict content) of
    Left err -> putStrLn $ "XML parse error in " ++ inp ++ ": " ++ show err
    Right doc -> do
      -- Convert xml-conduit Document to Data.XML.Types.Element
      let rootElem = xmlConduitToDataXml (XML.documentRoot doc)
      -- Parse using GeneratedXSDSchema2
      case G.parseSchema rootElem of
        XSD.Helpers.Failure errs -> do
          putStrLn $ "Schema parse error in " ++ inp ++ ":"
          mapM_ (putStrLn . ("  " ++)) errs
        XSD.Helpers.Success gSchema -> do
          -- Generate code (Generate2 converts to BootstrapSchema internally)
          code <- runQ (generateHaskellCode modName gSchema)
          if out == "-" || out == "/dev/stdout"
            then TIO.putStr code
            else do
              TIO.writeFile out code
              putStrLn $ inp ++ " -> " ++ out
