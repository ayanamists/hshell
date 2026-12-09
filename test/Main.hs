module Main (main) where

import ShellSpec qualified
import Test.Hspec (hspec)

main :: IO ()
main = hspec ShellSpec.spec
