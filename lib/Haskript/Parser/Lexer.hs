module Haskript.Parser.Lexer
    ( Parser
    , space
    , parens
    , braces
    , decimal
    , identifier
    , reservedId
    , operator
    , reservedOp
    ) where

import Data.Text (Text)
import Data.Void
import Text.Megaparsec

import Text.Megaparsec.Char qualified as C
import Text.Megaparsec.Char.Lexer qualified as L

type Parser = Parsec Void Text

lineComment :: Parser ()
lineComment = L.skipLineComment "--"

blockComment :: Parser ()
blockComment = L.skipBlockComment "{-" "-}"

space :: Parser ()
space = L.space C.space1 lineComment blockComment

lexeme :: Parser a -> Parser a
lexeme = L.lexeme space

parens :: Parser a -> Parser a
parens = lexeme (C.char '(') `between` lexeme (C.char ')')

braces :: Parser a -> Parser a
braces = lexeme (C.char '{') `between` lexeme (C.char '}')

decimal :: Parser Int
decimal = lexeme (read <$> some C.digitChar)

identifier :: Parser String
identifier = try . lexeme $ do
    x <- C.letterChar
    xs <- many (C.alphaNumChar <|> C.char '_')
    if x : xs `elem` reservedIds
        then empty
        else pure (x : xs)

reservedId :: Text -> Parser ()
reservedId key = lexeme $ do
    _ <- C.string key
    notFollowedBy (C.alphaNumChar <|> C.char '_')
    pure ()

reservedIds :: [String]
reservedIds = ["let", "in", "case"]

opChar :: Parser Char
opChar = oneOf (":!#$%&*+./<=>?@\\^|-~" :: String)

operator :: Parser String
operator = lexeme (some opChar)

reservedOp :: Text -> Parser ()
reservedOp op = lexeme $ do
    _ <- C.string op
    notFollowedBy opChar
    pure ()
