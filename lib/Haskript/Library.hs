module Haskript.Library
    ( Lib
    , stdLib
    ) where

import GHC.Exts
import GHCi.RemoteTypes
import GHCi.ResolvedBCO

type Lib = [(String, ResolvedBCOPtr)]

castBCO :: a -> ResolvedBCOPtr
castBCO x = ResolvedBCOStaticPtr $ toRemotePtr $ Ptr (unsafeCoerce# x :: Addr#)

stdLib :: Lib
stdLib =
    [ ("0-", castBCO (negate :: Int -> Int       ))
    , ("+" , castBCO ((+)    :: Int -> Int -> Int))
    , ("-" , castBCO ((-)    :: Int -> Int -> Int))
    , ("*" , castBCO ((*)    :: Int -> Int -> Int))
    , ("/" , castBCO (div    :: Int -> Int -> Int))
    , ("[]", castBCO ([]     :: [a])              )
    , (":" , castBCO ((:)    :: a -> [a] -> [a])  )
    ]
