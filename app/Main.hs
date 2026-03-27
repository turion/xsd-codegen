{-# LANGUAGE OverloadedStrings #-}

module Main where

import Options.Applicative
import qualified Data.Text.IO as TIO
import XSD.BootstrapSchema (parseSchema)
import XSD.GenerateBootstrap (generateHaskellCode)
import Language.Haskell.TH.Syntax (runQ)
import Data.Char (isAlphaNum, isAsciiUpper, toUpper)
import System.FilePath (takeDirectory, takeBaseName, (</>), takeExtension)
import System.Directory (doesDirectoryExist)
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

-- | Expand input arguments: directories become dir/schema.xsd
expandInputs :: [FilePath] -> IO [FilePath]
expandInputs = fmap concat . mapM expandOne
  where
    expandOne path = do
      isDir <- doesDirectoryExist path
      if isDir
        then return [path </> "schema.xsd"]
        else return [path]

-- | Derive output .hs file path from output directory and input schema path.
-- e.g. deriveOutputPath "test/Generated" "test/schemas/energy/schema.xsd"
--      == "test/Generated/Energy.hs"
deriveOutputPath :: FilePath -> FilePath -> FilePath
deriveOutputPath outDir inp =
  let dirName = takeBaseName (takeDirectory inp)  -- "energy"
      modName = capitalize dirName                -- "Energy"
  in outDir </> modName ++ ".hs"
  where
    capitalize [] = []
    capitalize (c:cs) = toUpper c : cs

-- | Convert a file path like "test/Generated/Energy.hs" to a module name like "Generated.Energy"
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
