module Haskript.Compiler (compile, evalBCO) where

import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State
import Data.Word
import GHC.Data.SizedSeq
import GHC.Exts
import GHCi.ResolvedBCO

import Haskript.Compiler.Bytecode
import Haskript.Compiler.Monad
import Haskript.Compiler.Object
import Haskript.Compiler.Utility
import Haskript.Library
import Haskript.Syntax

pushVar :: String -> Word16 -> CompM [Instr]
pushVar key offset = addScope offset $ compExpr (VarE key)

pushVars :: [String] -> CompM [Instr]
pushVars fvs = concat <$> traverse (uncurry pushVar) (zip fvs [1..])

needsWrap :: Expr -> Bool
needsWrap = \case
    AppE _ _   -> True
    LetE _ _ _ -> True
    _          -> False

wrapExpr :: Expr -> CompM [Instr]
wrapExpr expr = do
    let fvsSet = exprFVs expr
        fvsLen = fromIntegral (length fvsSet)
        fvs = toList fvsSet
    fvsCode <- pushVars fvs
    bcoPtr <- toBCOPtr (fromIntegral fvsLen)
            $ foldr withLocalS (compExpr expr) fvs
    bcoIdx <- insertPtr bcoPtr
    pure $ [AllocAP fvsLen]
        ++ fvsCode
        ++ [PushG bcoIdx, MakeAP (fvsLen + 1) fvsLen]

compExpr :: Expr -> CompM [Instr]
compExpr = \case
    LitE val -> do
        conIdx <- insertLit intEC
        litIdx <- insertLit (fromIntegral val)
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
                -- no free variables: compile BCO directly
                bcoPtr <- toBCOPtr 1 $ withLocalS key (compExpr body)
                bcoIdx <- insertPtr bcoPtr
                pure [PushG bcoIdx]
            else do
                -- has free variables: capture and push them into a PAP
                fvsCode <- pushVars fvs
                bcoPtr <- toBCOPtr (fromIntegral fvsLen + 1)
                         $ foldr withLocalS (compExpr body) (key : fvs)
                bcoIdx <- insertPtr bcoPtr
                pure $ [AllocPAP 1 fvsLen]
                    ++ fvsCode
                    ++ [PushG bcoIdx, MakePAP (fvsLen + 1) fvsLen]
    AppE lhs rhs -> do
        -- ensure correct aplication order by wrapping rhs
        rhsCode <- if needsWrap rhs then wrapExpr rhs else compExpr rhs
        lhsCode <- addScope 2 (compExpr lhs)
        pure $ rhsCode ++ [ApplyP] ++ lhsCode
    LetE key bind body -> do
        -- ensure the compiled bind generates only 1 stack word
        bindCode <- if needsWrap bind then wrapExpr bind else compExpr bind
        case bindCode of
            [PushG bcoIdx] -> do
                bodyCode <- withGlobalS key bcoIdx (compExpr body)
                pure bodyCode
            _ -> do
                bodyCode <- withLocalS key (compExpr body)
                let keep = fromIntegral (stackFinalWords bodyCode)
                pure $ bindCode ++ bodyCode ++ [Slide keep 1]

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

compile :: Lib -> Expr -> Either String ResolvedBCO
compile lib expr =
    let (keys, ptrs) = unzip lib
        symbols = map GlobalS [0..]
        local_ = emptyLocal { localSymbolTable = fromList (zip keys symbols) }
        global = emptyGlobal { globalPtrs = emptySS `addListToSS` ptrs }
     in case runCompM local_ global $ toBCO 0 (compExpr expr) of
        Left err       -> Left err
        Right (bco, _) -> Right bco
