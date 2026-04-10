{-# LANGUAGE OverloadedStrings #-}

module Main where

import Options.Applicative
import qualified Data.Text.IO as TIO
import XSD.BootstrapSchema (parseSchema)
import XSD.GenerateBootstrap (generateHaskellCode)
import XSD.Generate.Helpers (expandInputs, deriveOutputPath, filePathToModuleName)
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
     <> help "Output file or directory. When a directory, output filenames are derived from input paths."
     <> value ""
     <> showDefault )

main :: IO ()
main = do
  opts <- execParser $ info (options <**> helper)
    ( fullDesc
   <> progDesc "Generate Haskell code from XSD schema"
   <> header "xsd-to-hs-bootstrap - XSD to Haskell converter (bootstrap)" )

  -- Expand inputs: directories become dir/schema.xsd
  expanded <- expandInputs (inputFiles opts)

  case expanded of
    -- Single input, explicit output file (backwards compatible)
    [single] | not (null (outputPath opts))
             , takeExtension (outputPath opts) == ".hs" -> do
        processOne single (outputPath opts)

    -- Multiple inputs or directory output
    _ -> do
        let outDir = if null (outputPath opts) then "." else outputPath opts
        forM_ expanded $ \inp -> do
          let outFile = deriveOutputPath outDir inp
          processOne inp outFile

-- | Process a single schema file
processOne :: FilePath -> FilePath -> IO ()
processOne inp out = do
  content <- TIO.readFile inp
  let modName = filePathToModuleName out
  case parseSchema content of
    Left err -> putStrLn $ "Error parsing " ++ inp ++ ": " ++ err
    Right schema -> do
      code <- runQ (generateHaskellCode modName schema)
      if out == "-" || out == "/dev/stdout"
        then TIO.putStr code
        else do
          TIO.writeFile out code
          putStrLn $ inp ++ " -> " ++ out
