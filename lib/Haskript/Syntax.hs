module Haskript.Syntax
    ( Expr(..)
    , exprFVs
    ) where

import Data.Set (Set)

import Data.Set qualified as Set

data Expr
    = LitE !Int
    | VarE !String
    | LamE !String !Expr
    | AppE !Expr   !Expr
    | LetE !String !Expr !Expr
    deriving (Eq, Show)

exprFVs :: Expr -> Set String
exprFVs = \case
    LitE _             -> Set.empty
    VarE key           -> Set.singleton key
    LamE key body      -> Set.delete key (exprFVs body)
    AppE lhs rhs       -> exprFVs lhs `Set.union` exprFVs rhs
    LetE key bind body -> exprFVs bind `Set.union` Set.delete key (exprFVs body)
