{-# LANGUAGE OverloadedStrings #-}

module Test.Transformer.Example5 where

import Data.String.Interpolate
import qualified Data.Text as T
import Language.LSP.Notebook.DeclarationSifter
import Language.LSP.Protocol.Types (Position(..))
import Language.LSP.Transformer
import Test.Sandwich
import TestLib.LSP


testCode :: T.Text
testCode = [__i|auto inc = [](int x) { return x + 1; };
                template<typename T>
                T twice(T x) { return x * 2; }
                template<typename T>
                struct Box { T value; };
                Box<int> b{inc(twice(2))};
               |]

expectedFinalOutput :: T.Text
expectedFinalOutput = [__i|template<typename T>
                           struct Box { T value; };
                           template<typename T>
                           T twice(T x) { return x * 2; }
                           void __notebook_exec() {
                             auto inc = [](int x) { return x + 1; };
                             Box<int> b{inc(twice(2))};
                           }
                          |]

spec :: TopSpec
spec = describe "Example5" $ do
  it "sifts templates but not lambdas" $ do
    let inputDoc = listToDoc (T.splitOn "\n" testCode)
    (outputDoc, _ :: DeclarationSifter, _) <- project (DeclarationSifterParams "cpp-cell-parser" "__notebook_exec") inputDoc
    T.intercalate "\n" (docToList outputDoc) `shouldBe` expectedFinalOutput

  describe "position transformations" $ do
    it "transforms twice" $ do
      transformRoundTripCode testCode (Position 2 2) (Position 3 2)

    it "transforms b" $ do
      transformRoundTripCode testCode (Position 5 9) (Position 6 11)

main :: IO ()
main = runSandwichWithCommandLineArgs defaultOptions spec
