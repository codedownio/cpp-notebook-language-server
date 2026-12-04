{-# LANGUAGE OverloadedStrings #-}

module Test.Transformer.Example2 where

import Data.String.Interpolate
import qualified Data.Text as T
import Language.LSP.Notebook.DeclarationSifter
import Language.LSP.Protocol.Types (Position(..))
import Language.LSP.Transformer
import Test.Sandwich
import TestLib.LSP


testCode :: T.Text
testCode = [__i|\#include <cmath>
                double result = sqrt(16.0)
               |]

expectedFinalOutput :: T.Text
expectedFinalOutput = [__i|\#include <cmath>
                           void __notebook_exec() {
                             double result = sqrt(16.0)
                           }
                          |]

spec :: TopSpec
spec = describe "Example2" $ do
  it "produces expected output" $ do
    let inputDoc = listToDoc (T.splitOn "\n" testCode)
    (outputDoc, _ :: DeclarationSifter, _) <- project (DeclarationSifterParams "cpp-cell-parser" "__notebook_exec") inputDoc
    T.intercalate "\n" (docToList outputDoc) `shouldBe` expectedFinalOutput

  describe "position transformations" $ do
    it "transforms sqrt" $ do
      transformRoundTripCode testCode (Position 1 16) (Position 2 18)

main :: IO ()
main = runSandwichWithCommandLineArgs defaultOptions spec
