module Haskript.Parser (parse) where

import Data.Text (Text)
import Text.Megaparsec hiding (parse)

import Haskript.Parser.Lexer
import Haskript.Syntax

litE :: Parser Expr
litE = LitE <$> decimal

varE :: Parser Expr
varE = VarE <$> identifier

lamE :: Parser Expr
lamE = do
    reservedOp "\\"
    keys <- some identifier
    reservedOp "->"
    body <- pExpr
    pure (foldr LamE body keys)

atom :: Parser Expr
atom = choice [litE, varE, lamE, parens pExpr]

pExpr :: Parser Expr
pExpr = foldl1 AppE <$> some atom

parse :: Text -> Either String Expr
parse text =
    case runParser (space *> pExpr <* eof) "" text of
        Left err   -> Left (errorBundlePretty err)
        Right expr -> Right expr
