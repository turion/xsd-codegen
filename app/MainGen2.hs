{-# LANGUAGE OverloadedStrings #-}

-- | Uses GeneratedXSDSchema2 to parse the XSD,
-- converts to BootstrapSchema via Generate2, then generates code.
module Main where

import Options.Applicative
import qualified Data.Text.IO as TIO
import qualified Data.Text.Lazy as TL
import qualified Text.XML as XML
import qualified Data.XML.Types as XT
import qualified Data.Map.Strict
import qualified XSD.GeneratedXSDSchema2 as G
import qualified XSD.Helpers
import XSD.Generate2 (generateHaskellCode)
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

-- | Convert xml-conduit Element to Data.XML.Types.Element
xmlConduitToDataXml :: XML.Element -> XT.Element
xmlConduitToDataXml el = XT.Element
  { XT.elementName = xmlConduitName (XML.elementName el)
  , XT.elementAttributes = [ (xmlConduitName n, [XT.ContentText v])
                            | (n, v) <- Data.Map.Strict.toList (XML.elementAttributes el)
                            ]
  , XT.elementNodes = map convertNode (XML.elementNodes el)
  }
  where
    xmlConduitName (XML.Name ln ns pref) = XT.Name ln ns pref
    convertNode (XML.NodeElement e) = XT.NodeElement (xmlConduitToDataXml e)
    convertNode (XML.NodeContent t) = XT.NodeContent (XT.ContentText t)
    convertNode (XML.NodeComment _) = XT.NodeContent (XT.ContentText "")
    convertNode (XML.NodeInstruction pi) = XT.NodeInstruction pi

-- =========================================================
--  Path helpers
-- =========================================================

expandInputs :: [FilePath] -> IO [FilePath]
expandInputs = fmap concat . mapM expandOne
  where
    expandOne path = do
      isDir <- doesDirectoryExist path
      if isDir
        then return [path </> "schema.xsd"]
        else return [path]

deriveOutputPath :: FilePath -> FilePath -> FilePath
deriveOutputPath outDir inp =
  let dirName = takeBaseName (takeDirectory inp)
      modName = capitalize dirName
  in outDir </> modName ++ ".hs"
  where
    capitalize [] = []
    capitalize (c:cs) = toUpper c : cs

filePathToModuleName :: FilePath -> String
filePathToModuleName path =
  let noExt = case reverse path of
        's':'h':'.':rest -> reverse rest
        _ -> path
      dotted = map (\c -> if c == '/' then '.' else c) noExt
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
