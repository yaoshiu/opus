{-# LANGUAGE OverloadedStrings #-}

module Parser (expr, single) where

import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import Data.Void (Void)
import SExpr (SExpr (..), mkSym)
import Text.Megaparsec (MonadParsec (..), Parsec, between, eof, manyTill, notFollowedBy, satisfy, takeWhile1P, try, (<|>))
import Text.Megaparsec.Char (char, space1, string)
import qualified Text.Megaparsec.Char.Lexer as L

type Parser = Parsec Void Text

symQuote :: SExpr
symQuote = mkSym "$quote"
{-# NOINLINE symQuote #-}

sc :: Parser ()
sc =
  L.space
    space1
    (L.skipLineComment ";")
    (L.skipBlockComment "#|" "|#")

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: Text -> Parser Text
symbol = L.symbol sc

number :: Parser SExpr
number = lexeme (try floatLit <|> intLit)
  where
    floatLit = do
      d <- L.signed (pure ()) L.float
      notFollowedBy (satisfy isSymbolChar)
      pure (SFloat d)
    intLit = do
      n <- L.signed (pure ()) L.decimal
      notFollowedBy (satisfy isSymbolChar)
      if n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int)
        then pure $ SInt (fromInteger n)
        else pure $ SNum n

symbolP :: Parser SExpr
symbolP = lexeme . try $ do
  s <- symbolName
  if s == "."
    then fail "`.` cannot be a symbol"
    else pure (mkSym s)

symbolName :: Parser Text
symbolName = takeWhile1P (Just "symbol") isSymbolChar

isSymbolChar :: Char -> Bool
isSymbolChar c =
  isAlphaNum c
    || not (c `elem` ("'\",[]{}()#`;," :: String)) && not (isSpace c)

quoted :: Parser SExpr
quoted = do
  _ <- lexeme (char '\'')
  e <- expr
  pure $ SPair symQuote $ SPair e SNil

characterP :: Parser SExpr
characterP = lexeme $ do
  _ <- char '#'
  c <- specialChar <|> L.charLiteral
  pure (SChar c)
  where
    specialChar :: Parser Char
    -- #\w is an alias for space, since #\ (space after backslash) is ambiguous
    specialChar = try (string "\\w" >> pure ' ')

stringP :: Parser SExpr
stringP = lexeme $ do
  _ <- char '"'
  chars <- manyTill L.charLiteral (char '"')
  let str = foldr (SPair . SChar) SNil chars
  pure $ SPair symQuote $ SPair str SNil

atom :: Parser SExpr
atom = try number <|> characterP <|> stringP <|> quoted <|> symbolP

expr :: Parser SExpr
expr = atom <|> list

list :: Parser SExpr
list = between (symbol "(") (symbol ")") pairRest

pairRest :: Parser SExpr
pairRest =
  (SNil <$ lookAhead (symbol ")"))
    <|> do
      h <- expr
      ( do
          _ <- symbol "."
          t <- expr
          pure $ SPair h t
        )
        <|> (SPair h <$> pairRest)

single :: Parser SExpr
single = sc *> expr <* eof
