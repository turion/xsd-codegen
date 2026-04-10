{-# LANGUAGE OverloadedStrings #-}

-- | Shared flat-IR data types for XSD code generators.
--
-- 'FlatElement', 'FlatChild', and 'FlatAttr' form the intermediate
-- representation that all Generate* modules produce and that
-- "XSD.GenerateBootstrap" consumes for Template Haskell emission.
module XSD.Generate.Helpers
  ( FlatElement (..)
  , FlatChild (..)
  , FlatAttr (..)
  , collectAllFlat
    -- * App / CLI helpers
  , capitalize
  , xmlConduitToDataXml
  , expandInputs
  , deriveOutputPath
  , filePathToModuleName
  ) where

import Data.Text (Text)
import qualified Data.Map.Strict
import qualified Text.XML as XML
import qualified Data.XML.Types as XT
import Data.Char (isAlphaNum, isAsciiUpper, toUpper)
import System.FilePath (takeDirectory, takeBaseName, (</>))
import System.Directory (doesDirectoryExist)

-- =========================================================
--  Flat intermediate representation
-- =========================================================

-- | A flat element with all references resolved.
data FlatElement = FlatElement
  { flatElemName      :: Text
  , flatElemXmlName   :: Text
  , flatElemAttrs     :: [FlatAttr]
  , flatElemChildren  :: [FlatChild]
  , flatElemIsSimple  :: Bool
  , flatElemMinOccurs :: Maybe Text
  , flatElemMaxOccurs :: Maybe Text
  }
  deriving (Show, Eq)

data FlatAttr = FlatAttr
  { flatAttrName     :: Text
  , flatAttrType     :: Maybe Text
  , flatAttrRequired :: Bool
  }
  deriving (Show, Eq)

data FlatChild = FlatChild
  { flatChildName     :: Text
  , flatChildXmlName  :: Text
  , flatChildType     :: Maybe Text
  , flatChildComplex  :: Maybe FlatElement
  , flatChildOptional :: Bool
  , flatChildIsList   :: Bool
  }
  deriving (Show, Eq)

-- =========================================================
--  Utility
-- =========================================================

-- | Collect a 'FlatElement' and all its recursive complex-child
-- descendants, leaves first.
collectAllFlat :: FlatElement -> [FlatElement]
collectAllFlat fe =
  let childFlats = [ cf | child <- flatElemChildren fe, Just cf <- [flatChildComplex child] ]
  in concatMap collectAllFlat childFlats ++ [fe]

-- =========================================================
--  App / CLI helpers
-- =========================================================

-- | Capitalise the first character of a string.
capitalize :: String -> String
capitalize []     = []
capitalize (c:cs) = toUpper c : cs

-- | Convert an xml-conduit 'XML.Element' to a 'XT.Element' as expected
-- by the generated schema parsers.
xmlConduitToDataXml :: XML.Element -> XT.Element
xmlConduitToDataXml el = XT.Element
  { XT.elementName       = xmlConduitName (XML.elementName el)
  , XT.elementAttributes = [ (xmlConduitName n, [XT.ContentText v])
                            | (n, v) <- Data.Map.Strict.toList (XML.elementAttributes el)
                            ]
  , XT.elementNodes      = map convertNode (XML.elementNodes el)
  }
  where
    xmlConduitName (XML.Name ln ns pref) = XT.Name ln ns pref
    convertNode (XML.NodeElement e)      = XT.NodeElement (xmlConduitToDataXml e)
    convertNode (XML.NodeContent t)      = XT.NodeContent (XT.ContentText t)
    convertNode (XML.NodeComment _)      = XT.NodeContent (XT.ContentText "")
    convertNode (XML.NodeInstruction i)  = XT.NodeInstruction i

-- | Expand input arguments: directories become @dir\/schema.xsd@.
expandInputs :: [FilePath] -> IO [FilePath]
expandInputs = fmap concat . mapM expandOne
  where
    expandOne path = do
      isDir <- doesDirectoryExist path
      return [if isDir then path </> "schema.xsd" else path]

-- | Derive output @.hs@ file path from an output directory and input schema path.
--
-- >>> deriveOutputPath "test/Generated" "test/schemas/energy/schema.xsd"
-- "test/Generated/Energy.hs"
deriveOutputPath :: FilePath -> FilePath -> FilePath
deriveOutputPath outDir inp =
  outDir </> capitalize (takeBaseName (takeDirectory inp)) ++ ".hs"

-- | Convert a file path like @"test\/Generated\/Energy.hs"@ to a module
-- name like @"Generated.Energy"@.
filePathToModuleName :: FilePath -> String
filePathToModuleName path =
  let noExt    = case reverse path of { 's':'h':'.':rest -> reverse rest; _ -> path }
      dotted   = map (\c -> if c == '/' then '.' else c) noExt
      segments = splitOn '.' dotted
      mods     = filter isModSeg segments
  in case mods of { [] -> "Main"; _ -> concatWith "." mods }
  where
    isModSeg []    = False
    isModSeg (c:_) = isAlphaNum c && isAsciiUpper c
    splitOn _ []   = []
    splitOn sep s  = let (w, rest) = break (== sep) s
                     in w : case rest of { [] -> []; (_:rs) -> splitOn sep rs }
    concatWith _ [x]    = x
    concatWith sep (x:xs) = x ++ sep ++ concatWith sep xs
    concatWith _ []     = ""
