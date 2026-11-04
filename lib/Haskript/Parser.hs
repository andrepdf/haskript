module Haskript.Parser (parse) where

import Control.Monad.Combinators.Expr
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

listE :: Parser Expr
listE = do
    reservedOp "["
    exprs <- expression `sepBy` reservedOp ","
    reservedOp "]"
    pure $ foldr (AppE . AppE (VarE ":")) (VarE "[]") exprs

atom :: Parser Expr
atom = choice [litE, varE, lamE, letE, listE, parens expression]

term :: Parser Expr
term = foldl1 AppE <$> some atom

prefix :: Text -> String -> Operator Parser Expr
prefix op key = Prefix $ reservedOp op >> pure (AppE (VarE key))

infixL :: Text -> String -> Operator Parser Expr
infixL op key = InfixL $ reservedOp op >> pure (AppE . AppE (VarE key))

infixR :: Text -> String -> Operator Parser Expr
infixR op key = InfixR $ reservedOp op >> pure (AppE . AppE (VarE key))

table :: [[Operator Parser Expr]]
table = [ [ prefix "-" "0-" ]
        , [ infixL "*" "*"
          , infixL "/" "/" ]
        , [ infixL "+" "+"
          , infixL "-" "-" ]
        , [ infixR ":" ":" ]
        ]

expression :: Parser Expr
expression = makeExprParser term table

parse :: Text -> Either String Expr
parse text =
    case runParser (space *> expression <* eof) "" text of
        Left err   -> Left (errorBundlePretty err)
        Right expr -> Right expr
