{-# LANGUAGE OverloadedStrings #-}

module Main where

import Options.Applicative
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import XSD.Parse (parseSchema)
import XSD.Generate (generateHaskellCode)

data Options = Options
  { inputFile :: FilePath
  , outputFile :: FilePath
  }

options :: Parser Options
options = Options
  <$> strOption
      ( long "input"
     <> short 'i'
     <> metavar "FILE"
     <> help "Input XSD file" )
  <*> strOption
      ( long "output"
     <> short 'o'
     <> metavar "FILE"
     <> help "Output Haskell file" )

main :: IO ()
main = do
  opts <- execParser $ info (options <**> helper)
    ( fullDesc
   <> progDesc "Generate Haskell code from XSD schema"
   <> header "xsd-to-hs - XSD to Haskell converter" )
  content <- TIO.readFile (inputFile opts)
  case parseSchema content of
    Left err -> error $ "Parse error: " ++ err
    Right schema -> do
      let code = generateHaskellCode schema
      TIO.writeFile "src/XSD/GeneratedSchema.hs" code
      putStrLn $ "Generated Haskell code written to src/XSD/GeneratedSchema.hs"