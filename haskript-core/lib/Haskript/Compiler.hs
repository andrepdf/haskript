module Haskript.Compiler
    ( compile
    , evalBCOs
    ) where

import Control.Monad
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

compVar :: String -> Word16 -> CompM [Instr]
compVar key offset = addScope offset $ compExpr (VarE key)

compVars :: [String] -> [Word16] -> CompM [Instr]
compVars fvs offsets = concat <$> traverse (uncurry compVar) (zip fvs offsets)

compAlt :: Word16 -> Alt -> CompM [Instr]
compAlt fvsLen (patt, expr) = do
    case patt of
        LitP _ -> undefined -- TODO
        VarP key -> do
            altCode <- withLocalS key 0 (compExpr expr)
            let keep = fromIntegral (stackFinalWords altCode)
            pure (altCode ++ [Slide keep (fvsLen + 1)])
        ConP _ patts -> do
            let count = fromIntegral (length patts)
                fvs = concatMap (toList . pattFVs) patts
            altCode <- foldl (flip withNewLocalS) (compExpr expr) fvs
            let keep = fromIntegral (stackFinalWords altCode)
            pure $ [Unpack count] ++ altCode ++ [Slide keep (fvsLen + count + 1)]
        WildP -> do
            altCode <- compExpr expr
            let keep = fromIntegral (stackFinalWords altCode)
            pure $ altCode ++ [Slide keep (fvsLen + 1)]

foldAlts :: [[Instr]] -> [Instr]
foldAlts alts =
    -- instructions always start with two `Slide` instructions followed by
    -- one `TestLT` instruction (6 + 3 initial word offset)
    [Slide 0 1, Slide 1 2] ++ go 1 9 alts
    where
        go :: Word16 -> Word16 -> [[Instr]] -> [Instr]
        go tag off = \case
            []         -> []
            [alt]      -> alt
            alt : rest ->
                let count = wordCount alt
                    off' = off + count + 1
                 in [TestLT tag off']
                 ++ alt
                 ++ [Enter]
                 ++ go (tag + 1) off' rest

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
    fvsCode <- compVars fvs [1..]
    bcoPtr <- toBCOPtr (fromIntegral fvsLen)
            $ foldr withNewLocalS (compExpr expr) fvs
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
                bcoPtr <- toBCOPtr 1 $ withNewLocalS key (compExpr body)
                bcoIdx <- insertPtr bcoPtr
                pure [PushG bcoIdx]
            else do
                -- has free variables: capture and push them into a PAP
                fvsCode <- compVars fvs [1..]
                bcoPtr <- toBCOPtr (fromIntegral fvsLen + 1)
                         $ foldr withNewLocalS (compExpr body) (key : fvs)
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
        let fvsSet = exprFVs bind
        if key `elem` fvsSet
            then do
                bindPtr <- reserveBCO
                bindIdx <- insertPtr bindPtr
                bindBCO <- toBCO 0 $ withGlobalS key bindIdx (compExpr bind)
                insertBCO bindBCO
                bodyCode <- withGlobalS key bindIdx (compExpr body)
                pure bodyCode
            else do
                -- ensure the compiled bind generates only 1 stack word
                bindCode <- if needsWrap bind then wrapExpr bind else compExpr bind
                case bindCode of
                    [PushG bcoIdx] -> do
                        bodyCode <- withGlobalS key bcoIdx (compExpr body)
                        pure bodyCode
                    _ -> do
                        bodyCode <- withNewLocalS key (compExpr body)
                        let keep = fromIntegral (stackFinalWords bodyCode)
                        pure $ bindCode ++ bodyCode ++ [Slide keep 1]
    CaseE scr alts -> do
        let fvsSet = mconcat (map altFVs alts)
        fvs <- filterM (fmap isLocalS . lookupSymbol) (toList fvsSet)
        let fvsLen = fromIntegral (length fvs)
        fvsCode <- compVars fvs [0..]
        bcoPtr <- foldr (uncurry withLocalS)
                  (toBCOPtr 0 (foldAlts <$> traverse (compAlt fvsLen) alts))
                $ zip fvs (reverse [1..fvsLen])
        bcoIdx <- insertPtr bcoPtr
        -- ensure the compiled scrutinee generates only 1 stack word
        scrCode <- addScope (fvsLen + 2)
                 $ if needsWrap scr then wrapExpr scr else compExpr scr
        pure $ fvsCode ++ [PushAlts bcoIdx] ++ scrCode

toBCO :: Int -> CompM [Instr] -> CompM ResolvedBCO
toBCO arity comp = do
    local' <- ask
    global <- get
    case runCompM local' global comp of
        Left err                -> throwError err
        Right (instrs, global') -> do
            put global'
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

compile :: Lib -> Expr -> Either String [ResolvedBCO]
compile lib expr =
    let (keys, ptrs) = unzip lib
        symbols = map GlobalS [0..]
        local' = emptyLocal { localSymbolTable = fromList (zip keys symbols) }
        global = emptyGlobal { globalPtrs = emptySS `addListToSS` ptrs }
     in case runCompM local' global $ toBCO 0 (compExpr expr) of
        Left err             -> Left err
        Right (bco, global') -> Right $ bco : toList (globalBCOs global')
