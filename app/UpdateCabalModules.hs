{-# LANGUAGE OverloadedStrings #-}

-- | Scan @test\/Generated\/*\/@ directories and rewrite the
-- @other-modules@ sections for the three test suites in
-- @xsd-parser.cabal@.
--
-- Run with:
--
-- @
-- cabal run xsd-update-cabal
-- @
--
-- This is the companion to @xsd-golden-to-hs@: after adding a new XSD
-- schema and regenerating the golden files, run this to keep the cabal
-- file in sync without any manual editing.
module Main where

import Control.Monad (forM)
import Data.List (intercalate, isPrefixOf, sort)
import Data.Maybe (mapMaybe)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeExtension, dropExtension)

-- =========================================================
--  Entry point
-- =========================================================

main :: IO ()
main = do
  -- Discover every Generated.<Gen>.<Schema> module from the file system.
  mods <- discoverGeneratedModules "test/Generated"
  putStrLn $ "Discovered " ++ show (length mods) ++ " generated modules."

  cabal <- readFile "xsd-parser.cabal"
  let updated = updateCabal cabal mods
  writeFile "xsd-parser.cabal" updated
  putStrLn "Updated xsd-parser.cabal"

-- =========================================================
--  Module discovery
-- =========================================================

-- | Walk @test\/Generated\/*\/@ and collect module names like
-- @Generated.Bootstrap.Address@.
discoverGeneratedModules :: FilePath -> IO [String]
discoverGeneratedModules base = do
  gens <- listSubDirs base
  fmap (sort . concat) $ forM gens $ \gen -> do
    let genDir = base </> gen
    files <- listDirectory genDir
    pure [ "Generated." ++ gen ++ "." ++ dropExtension f
         | f <- sort files
         , takeExtension f == ".hs"
         ]

listSubDirs :: FilePath -> IO [FilePath]
listSubDirs dir = do
  entries <- listDirectory dir
  filterM (doesDirectoryExist . (dir </>)) entries
  where
    filterM p xs = fmap (map fst . filter snd) $
                   mapM (\x -> (,) x <$> p x) xs

-- =========================================================
--  Cabal file rewriting
-- =========================================================

-- | Replace the @other-modules@ block in each of the three test suites
-- with the freshly-discovered module list.
updateCabal :: String -> [String] -> String
updateCabal cabal mods =
    foldr rewriteSuite cabal suiteNames
  where
    suiteNames =
      [ "xsd-codegen-codegen-test"
      , "xsd-codegen-xml-test"
      , "xsd-codegen-agreement-test"
      ]
    rewriteSuite suite src =
      replaceBetweenMarkers
        ("-- BEGIN generated-modules:" ++ suite)
        ("-- END generated-modules:" ++ suite)
        (renderModules mods)
        src

-- | Render a module list as cabal @other-modules@ lines, indented
-- to match the surrounding stanza.
renderModules :: [String] -> String
renderModules [] = ""
renderModules (m:ms) =
     "                    , " ++ m ++ "\n"
  ++ concatMap (\x -> "                    , " ++ x ++ "\n") ms

-- | Replace the content between two marker comment lines.
-- If the markers are not found the source is returned unchanged and a
-- warning is printed (pure function — caller prints warnings separately).
replaceBetweenMarkers :: String -> String -> String -> String -> String
replaceBetweenMarkers begin end replacement src =
  let ls    = lines src
      (pre, rest)  = break (\l -> trim l == begin) ls
      (_, post)    = break (\l -> trim l == end) rest
  in case post of
       [] -> src   -- marker not found; leave file unchanged
       (_endLine:after) ->
         unlines pre
         ++ "                    " ++ begin ++ "\n"
         ++ replacement
         ++ "                    " ++ end ++ "\n"
         ++ unlines after
  where
    trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
