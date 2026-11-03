module Haskript.Test.Unit (unitTests) where

import Data.Text
import Test.Tasty
import Test.Tasty.HUnit

import Haskript

evalsTo :: Text -> Int -> Assertion
evalsTo script expected = do
    result <- eval script
    result @?= Right expected

unitTests :: TestTree
unitTests = testGroup "Unit Tests"
    [ testCase "Identity function"
        $ "(\\x -> x) 2" `evalsTo` 2
    , testCase "Constant function"
        $ "(\\x y -> x) 2 3" `evalsTo` 2
    , testCase "Flipped constant function"
        $ "(\\x y -> y) 2 3" `evalsTo` 3
    , testCase "Higher-order function"
        $ "(\\f x -> f x) (\\x -> 3) 2" `evalsTo` 3
    , testCase "Variable shadowing"
        $ "(\\x -> (\\x -> x) 3) 2" `evalsTo` 3
    , testCase "Nested application"
        $ "(\\x -> 5) ((\\x -> 3) 2)" `evalsTo` 5
    ]
