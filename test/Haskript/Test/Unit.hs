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
    , testCase "Shadowing"
        $ "(\\x -> (\\x -> x) 3) 2" `evalsTo` 3
    , testCase "Nested application"
        $ "(\\x -> 5) ((\\x -> 3) 2)" `evalsTo` 5
    , testCase "(Let) Identity function"
        $ "let i x = x in i 2" `evalsTo` 2
    , testCase "(Let) Constant function"
        $ "let c x y = x in c 2 3" `evalsTo` 2
    , testCase "(Let) Higher-order function"
        $ "let h f x = f x in h (\\x -> 3) 2" `evalsTo` 3
    , testCase "(Let) Compose function"
        $ "let c f g x = f (g x) in c (\\x -> 5) (\\x -> 3) 2" `evalsTo` 5
    , testCase "(Let) Shadowing"
        $ "let x = 2 in let x = 3 in x" `evalsTo` 3
    , testCase "(Let) Binding and body as applications"
        $ "let x = (\\x -> 3) 2 in (\\x -> 5) x" `evalsTo` 5
    , testCase "(Let) Nested binding"
        $ "let x = (let y = 2 in (\\x -> 3) y) in (\\x -> 5) x" `evalsTo` 5
    , testCase "(Case) Empty list"
        $ "case [] { [] -> (\\x -> x) 2 ; [x] -> x }" `evalsTo` 2
    , testCase "(Case) First element of list"
        $ "case [3] { [] -> 2 ; [x] -> (\\x -> x) x }" `evalsTo` 3
    , testCase "(Let-Case) First element of list"
        $ "let f xs = case xs { [] -> 5 ; [x] -> x } in f [2,3]" `evalsTo` 2
    , testCase "(Let-Case) Free variable"
        $ "let f xs y = case xs { [] -> y ; [x] -> x } in f [] 2" `evalsTo` 2
    , testCase "(Recursion) List length"
        $ "let len xs = case xs { [] -> 0 ; y : ys -> 1 + len ys } \
        \   in len [2,3,5]" `evalsTo` 3
    , testCase "(Recursion) List sum"
        $ "let sum xs = case xs { [] -> 0 ; y : ys -> y + sum ys } \
        \   in sum [2,3,5,7]" `evalsTo` 17
    , testCase "(Recursion) Fold Right"
        $ "let foldr f acc xs = case xs { [] -> acc ; y : ys -> f y (foldr f acc ys) } \
        \   in foldr (\\x acc -> x + acc) 0 [2,3,5,7]" `evalsTo` 17
    ]
