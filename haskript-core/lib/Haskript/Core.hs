module Haskript.Core
    ( HValue
    , eval
    ) where

import GHCi.CreateBCO (createBCOs)
import GHCi.RemoteTypes (HValue, localRef)

import Haskript.Compiler (compile)
import Haskript.Library (stdLib)
import Haskript.Syntax

eval :: Expr -> IO HValue
eval expr =
    case compile stdLib expr of
        Left err -> error err
        Right bcos ->
            createBCOs bcos >>= \case
                []       -> error "main not found"
                href : _ -> localRef href
