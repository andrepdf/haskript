module Haskript.Parser (parse) where

import Control.Monad.Combinators.Expr
import Data.Text (Text)
import Text.Megaparsec hiding (parse)

import Haskript.Parser.Lexer
import Haskript.Syntax

litP :: Parser Patt
litP = LitP <$> decimal

varP :: Parser Patt
varP = VarP <$> identifier

conP :: Parser Patt
conP = do
    con <- identifier
    patts <- many pattern
    pure (ConP con patts)

wildP :: Parser Patt
wildP = WildP <$ reservedId "_"

listP :: Parser Patt
listP = do
    reservedOp "["
    patts <- pattern `sepBy` reservedOp ","
    reservedOp "]"
    pure $ foldr (\x acc -> ConP ":" [x, acc]) (VarP "[]") patts

consP :: Parser Patt
consP = try $ do
    lhs <- patternAtom
    reservedOp ":"
    rhs <- pattern
    pure (ConP ":" [lhs, rhs])

patternAtom :: Parser Patt
patternAtom = choice [litP, varP, conP, wildP, listP, parens pattern]

pattern :: Parser Patt
pattern = choice [consP, patternAtom]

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
    reservedId "in" <|> reservedOp ";"
    body <- expression
    pure $ LetE key (foldr LamE bind keys) body

caseE :: Parser Expr
caseE = do
    reservedId "case"
    scr <- expression
    alts <- braces (alternative `sepEndBy1` reservedOp ";")
    pure (CaseE scr alts)

listE :: Parser Expr
listE = do
    reservedOp "["
    exprs <- expression `sepBy` reservedOp ","
    reservedOp "]"
    pure $ foldr (AppE . AppE (VarE ":")) (VarE "[]") exprs

alternative :: Parser Alt
alternative = do
    patt <- pattern
    reservedOp "->"
    expr <- expression
    pure (patt, expr)

atom :: Parser Expr
atom = choice [litE, varE, lamE, letE, caseE, listE, parens expression]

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
