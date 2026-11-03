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
    body <- expression
    pure (foldr LamE body keys)

letE :: Parser Expr
letE = do
    reservedId "let"
    key : keys <- some identifier
    reservedOp "="
    bind <- expression
    reservedId "in"
    body <- expression
    pure $ LetE key (foldr LamE bind keys) body

atom :: Parser Expr
atom = choice [litE, varE, lamE, letE, parens expression]

expression :: Parser Expr
expression = foldl1 AppE <$> some atom

parse :: Text -> Either String Expr
parse text =
    case runParser (space *> expression <* eof) "" text of
        Left err   -> Left (errorBundlePretty err)
        Right expr -> Right expr
