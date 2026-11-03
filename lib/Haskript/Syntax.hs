module Haskript.Syntax
    ( Expr(..)
    ) where

data Expr
    = LitE !Int
    | VarE !String
    | LamE !String !Expr
    | AppE !Expr   !Expr
    deriving (Eq, Show)
