module Main (main) where

import qualified CliSpec
import qualified CompilerSpec
import Test.Hspec (hspec)

main :: IO ()
main = hspec $ do
    CompilerSpec.spec
    CliSpec.spec
