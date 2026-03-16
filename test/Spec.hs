{-# LANGUAGE OverloadedStrings #-}

module Main where

import Test.Hspec
import XSD.Parse (parseSchema)
import XSD.Generate (generateHaskellCode)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.IO (readFile)

main :: IO ()
main = hspec $ do
  describe "XSD Parser" $ do
    it "parses the XMLSchema.xsd.xsd file" $ do
      content <- TIO.readFile "XMLSchema.xsd.xsd"
      case parseSchema content of
        Left err -> expectationFailure $ "Failed to parse: " ++ err
        Right schema -> schema `shouldSatisfy` (const True)  -- Just check it parses

    it "generates the same code as the executable" $ do
      content <- TIO.readFile "XMLSchema.xsd.xsd"
      generated <- TIO.readFile "src/XSD/GeneratedSchema.hs"
      case parseSchema content of
        Left err -> expectationFailure $ "Failed to parse: " ++ err
        Right schema -> generateHaskellCode schema `shouldBe` generated