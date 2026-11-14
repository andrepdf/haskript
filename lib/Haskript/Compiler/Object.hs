module Haskript.Compiler.Object
    ( makeBCO
    , evalBCOs
    ) where

import Data.Array.Base
import Data.Foldable
import Data.Sequence (Seq)
import GHC.Data.SizedSeq
import GHC.Exts hiding (toList)
import GHCi.CreateBCO
import GHCi.RemoteTypes
import GHCi.ResolvedBCO

import Haskript.Compiler.Bytecode

makeBCOByteArray :: (Foldable t, IArray UArray a) => t a -> BCOByteArray a
makeBCOByteArray xs = mkBCOByteArray $ listArray (0, length xs - 1) (toList xs)

makeBCO
    :: Int
    -> [Instr]
    -> [Word]
    -> Seq Word
    -> SizedSeq ResolvedBCOPtr
    -> ResolvedBCO
makeBCO arity instrs bitmap lits ptrs =
    ResolvedBCO
        { resolvedBCOIsLE   = isLittleEndian
        , resolvedBCOArity  = arity
        , resolvedBCOInstrs = makeBCOByteArray (assemble instrs)
        , resolvedBCOBitmap = makeBCOByteArray bitmap
        , resolvedBCOLits   = makeBCOByteArray lits
        , resolvedBCOPtrs   = ptrs
        }

evalBCOs :: [ResolvedBCO] -> IO a
evalBCOs bcos =
    createBCOs bcos >>= \case
        []       -> error "main not found"
        href : _ -> do
            hval <- localRef href
            pure (unsafeCoerce# hval :: a)
