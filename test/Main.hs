module Main (main) where

import Test.Tasty

import Haskript.Test.Unit

main :: IO ()
main = defaultMain unitTests
