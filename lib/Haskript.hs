module Haskript (eval) where

import Data.Text (Text)

import Haskript.Parser
import Haskript.Compiler

eval :: Text -> IO (Either String a)
eval text =
    case parse text of
        Left err   -> pure (Left err)
        Right expr ->
            case compile expr of
                Left err  -> pure (Left err)
                Right bco -> Right <$> evalBCO bco
