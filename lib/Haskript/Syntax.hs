module Haskript.Syntax
    ( Patt(..)
    , pattFVs
    , Expr(..)
    , exprFVs
    , Alt
    , altFVs
    ) where

import Data.Set (Set)

import Data.Set qualified as Set

data Patt
    = LitP  !Int
    | VarP  !String
    | ConP  !String ![Patt]
    | WildP
    deriving (Eq, Show)

pattFVs :: Patt -> Set String
pattFVs = \case
    LitP _       -> Set.empty
    VarP key     -> Set.singleton key
    ConP _ patts -> Set.unions (map pattFVs patts)
    WildP        -> Set.empty

data Expr
    = LitE  !Int
    | VarE  !String
    | LamE  !String !Expr
    | AppE  !Expr   !Expr
    | LetE  !String !Expr  !Expr
    | CaseE !Expr   ![Alt]
    deriving (Eq, Show)

exprFVs :: Expr -> Set String
exprFVs = \case
    LitE _             -> Set.empty
    VarE key           -> Set.singleton key
    LamE key body      -> Set.delete key (exprFVs body)
    AppE lhs rhs       -> exprFVs lhs `Set.union` exprFVs rhs
    LetE key bind body -> exprFVs bind `Set.union` Set.delete key (exprFVs body)
    CaseE scr alts     -> exprFVs scr `Set.union` Set.unions (map altFVs alts)

type Alt = (Patt, Expr)

altFVs :: Alt -> Set String
altFVs (patt, expr) = exprFVs expr `Set.difference` pattFVs patt
