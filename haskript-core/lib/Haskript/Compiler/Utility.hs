module Haskript.Compiler.Utility
    ( intEC
    ) where

import Data.Bits
import GHC.Exts

wordBytes :: Int
wordBytes = finiteBitSize (0 :: Word) `div` 8

entryCode :: a -> Word
entryCode x =
    case unpackClosure# x of
        (# ptr#, _, _ #) ->
            let offset = fromIntegral (2 * wordBytes)
             in W# (unsafeCoerce# ptr# :: Word#) + offset

intEC :: Word
intEC = entryCode (0 :: Int)
