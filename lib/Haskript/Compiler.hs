module Haskript.Compiler (compile, evalBCO) where

import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State
import Data.Foldable
import Data.Word
import GHCi.ResolvedBCO

import Haskript.Syntax
import Haskript.Compiler.Bytecode
import Haskript.Compiler.Monad
import Haskript.Compiler.Object
import Haskript.Compiler.Utility

pushVar :: String -> Word16 -> CompM [Instr]
pushVar key offset = addScope offset $ compExpr (VarE key)

pushVars :: [String] -> CompM [Instr]
pushVars fvs = concat <$> traverse (uncurry pushVar) (zip fvs [1..])

needsWrap :: Expr -> Bool
needsWrap = \case
    AppE _ _ -> True
    _        -> False

wrapExpr :: Expr -> CompM [Instr]
wrapExpr expr = do
    let fvsSet = exprFVs expr
        fvsLen = fromIntegral (length fvsSet)
        fvs = toList fvsSet
    fvsCode <- pushVars fvs
    bcoPtr <- toBCOPtr 0 $ foldr withLocalS (compExpr expr) fvs
    bcoIdx <- insertPtr bcoPtr
    pure $ [AllocAP fvsLen]
        ++ fvsCode
        ++ [PushG bcoIdx, MakeAP (fvsLen + 1) fvsLen]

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
        let fvsSet = exprFVs (LamE key body)
            fvsLen = fromIntegral (length fvsSet)
            fvs = toList fvsSet
        if null fvs
            then do
                lamPtr <- toBCOPtr 1 $ withLocalS key (compExpr body)
                lamIdx <- insertPtr lamPtr
                pure [PushG lamIdx]
            else do
                fvsCode <- pushVars fvs
                lamPtr <- toBCOPtr (fromIntegral fvsLen + 1)
                         $ foldr withLocalS (compExpr body) (key : fvs)
                lamIdx <- insertPtr lamPtr
                pure $ [AllocPAP 1 fvsLen]
                    ++ fvsCode
                    ++ [PushG lamIdx, MakePAP (fvsLen + 1) fvsLen]
    AppE lhs rhs -> do
        rhsCode <- if needsWrap rhs then wrapExpr rhs else compExpr rhs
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
                        else
                            let keep = fromIntegral (stackFinalWords instrs)
                                delete = fromIntegral arity
                             in instrs ++ [Slide keep delete, Enter]
                bitmap = [0] -- TODO
                lits = globalLits global'
                ptrs = globalPtrs global'
             in pure (makeBCO arity instrs' bitmap lits ptrs)

toBCOPtr :: Int -> CompM [Instr] -> CompM ResolvedBCOPtr
toBCOPtr arity comp = ResolvedBCOPtrBCO <$> toBCO arity comp

compile :: Expr -> Either String ResolvedBCO
compile expr =
    case runCompM emptyLocal emptyGlobal $ toBCO 0 (compExpr expr) of
        Left err       -> Left err
        Right (bco, _) -> Right bco
