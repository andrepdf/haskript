module Haskript.Compiler (compile, evalBCO) where

import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State
import GHCi.ResolvedBCO

import Haskript.Syntax
import Haskript.Compiler.Bytecode
import Haskript.Compiler.Monad
import Haskript.Compiler.Object
import Haskript.Compiler.Utility

compExpr :: Expr -> CompM [Instr]
compExpr = \case
    LitE val -> do
        litIdx <- insertLit (fromIntegral val)
        conIdx <- insertLit intEC
        pure [PushU litIdx 1, Pack conIdx 1]
    VarE key ->
        lookupSymbol key >>= \case
            LocalS off  -> pure [PushL off]
            GlobalS idx -> pure [PushG idx]
    LamE key body -> do
        lamPtr <- toBCOPtr 1 $ withLocalS key (compExpr body)
        lamIdx <- insertPtr lamPtr
        pure [PushG lamIdx]
    AppE lhs rhs -> do
        rhsCode <- compExpr rhs
        lhsCode <- addScope 2 (compExpr lhs)
        pure $ rhsCode ++ [ApplyP] ++ lhsCode

toBCO :: Int -> CompM [Instr] -> CompM ResolvedBCO
toBCO arity comp = do
    local_ <- ask
    global <- get
    case runCompM local_ global comp of
        Left err                -> throwError err
        Right (instrs, global') ->
            let instrs' =
                    if arity == 0
                        then instrs ++ [Enter]
                        else instrs ++ [Slide 1 1, Enter]
                bitmap = [] -- TODO
                lits = globalLits global'
                ptrs = globalPtrs global'
             in pure $ makeBCO arity instrs' bitmap lits ptrs

toBCOPtr :: Int -> CompM [Instr] -> CompM ResolvedBCOPtr
toBCOPtr arity comp = fmap ResolvedBCOPtrBCO (toBCO arity comp)

compile :: Expr -> Either String ResolvedBCO
compile expr =
    case runCompM emptyLocal emptyGlobal $ toBCO 0 (compExpr expr) of
        Left err       -> Left err
        Right (bco, _) -> Right bco
