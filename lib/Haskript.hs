module Haskript (eval) where

import Data.Text (Text)
import GHC.Exts (unsafeCoerce#)

import Haskript.Core qualified as C
import Haskript.Parser (parse)

eval :: Text -> IO a
eval text =
    case parse text of
        Left err   -> error err
        Right expr -> do
            hval <- C.eval expr
            pure (unsafeCoerce# hval)
