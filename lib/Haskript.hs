module Haskript (eval) where

import Data.Text (Text)

import Haskript.Compiler
import Haskript.Library
import Haskript.Parser

eval :: Text -> IO (Either String a)
eval text =
    case parse text of
        Left err   -> pure (Left err)
        Right expr ->
            case compile stdLib expr of
                Left err   -> pure (Left err)
                Right bcos -> Right <$> evalBCOs bcos
