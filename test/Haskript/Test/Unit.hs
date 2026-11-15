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
        $ "(_ x = x) 2" `evalsTo` 2
    , testCase "Constant function"
        $ "(_ x y = x) 2 3" `evalsTo` 2
    , testCase "Flipped constant function"
        $ "(_ x y = y) 2 3" `evalsTo` 3
    , testCase "Higher-order function"
        $ "(_ f x = f x) (_ x = 3) 2" `evalsTo` 3
    , testCase "Shadowing"
        $ "(_ x = (_ x = x) 3) 2" `evalsTo` 3
    , testCase "Nested application"
        $ "(_ x = 5) ((_ x = 3) 2)" `evalsTo` 5
    , testCase "(Let) Identity function"
        $ "i x = x ; i 2" `evalsTo` 2
    , testCase "(Let) Constant function"
        $ "c x y = x ; c 2 3" `evalsTo` 2
    , testCase "(Let) Higher-order function"
        $ "h f x = f x ; h (_ x = 3) 2" `evalsTo` 3
    , testCase "(Let) Compose function"
        $ "c f g x = f (g x) ; c (_ x = 5) (_ x = 3) 2" `evalsTo` 5
    , testCase "(Let) Shadowing"
        $ "x = 2 ; x = 3 ; x" `evalsTo` 3
    , testCase "(Let) Binding and body as applications"
        $ "x = (_ x = 3) 2 ; (_ x = 5) x" `evalsTo` 5
    , testCase "(Let) Nested binding"
        $ "x = (y = 2 ; (_ x = 3) y) ; (_ x = 5) x" `evalsTo` 5
    , testCase "(Case) Empty list"
        $ "case [] { [] = (_ x = x) 2 | [x] = x }" `evalsTo` 2
    , testCase "(Case) First element of list"
        $ "case [3] { [] = 2 | [x] = (_ x = x) x }" `evalsTo` 3
    , testCase "(Let-Case) First element of list"
        $ "f xs = case xs { [] = 5 | [x] = x }; \
        \  f [2,3]" `evalsTo` 2
    , testCase "(Let-Case) Free variable"
        $ "f xs y = case xs { [] = y | [x] = x }; \
        \  f [] 2" `evalsTo` 2
    , testCase "(Recursion) List length"
        $ "len xs = case xs { [] = 0 | y : ys = 1 + len ys }; \
        \  len [2,3,5]" `evalsTo` 3
    , testCase "(Recursion) List sum"
        $ "sum xs = case xs { [] = 0 | y : ys = y + sum ys }; \
        \  sum [2,3,5,7]" `evalsTo` 17
    , testCase "(Recursion) Fold Right"
        $ "foldr f acc xs = case xs { [] = acc | y : ys = f y (foldr f acc ys) }; \
        \  foldr (_ x acc = x + acc) 0 [2,3,5,7]" `evalsTo` 17
    ]
