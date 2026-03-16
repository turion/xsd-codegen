{-# LANGUAGE OverloadedStrings #-}

module Main where

import Options.Applicative
import qualified Data.Text.IO as TIO
import XSD.Parse (parseSchema)
import XSD.Generate (generateHaskellCode)
import Language.Haskell.TH.Syntax (runQ)
import Data.Char (isAlphaNum, isAsciiUpper)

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
  let modName = filePathToModuleName (outputFile opts)
  case parseSchema content of
    Left err -> error $ "Parse error: " ++ err
    Right schema -> do
      code <- runQ (generateHaskellCode modName schema)
      TIO.writeFile (outputFile opts) code
      putStrLn $ "Generated Haskell code written to " ++ outputFile opts

-- | Convert a file path like "src/XSD/GeneratedSchema.hs" to a module name like "XSD.GeneratedSchema"
filePathToModuleName :: FilePath -> String
filePathToModuleName path =
  let -- Remove .hs extension
      noExt = case reverse path of
        's':'h':'.':rest -> reverse rest
        _ -> path
      -- Replace '/' with '.'
      dotted = map (\c -> if c == '/' then '.' else c) noExt
      -- Split on dots and take only segments that look like module components (start with uppercase)
      segments = splitOn '.' dotted
      moduleSegments = filter isModuleSegment segments
  in case moduleSegments of
       [] -> "Main"
       _  -> concatWith "." moduleSegments
  where
    isModuleSegment [] = False
    isModuleSegment (c:_) = isAlphaNum c && isAsciiUpper c
    splitOn _ [] = []
    splitOn sep s = let (w, rest) = break (== sep) s
                    in w : case rest of
                             [] -> []
                             (_:rs) -> splitOn sep rs
    concatWith _ [x] = x
    concatWith sep (x:xs) = x ++ sep ++ concatWith sep xs
    concatWith _ [] = ""