{-# LANGUAGE OverloadedStrings #-}

module Parser (expr, single, preprocessIndent, maybeIndent) where

import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import qualified Data.Text as T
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
  case s of
    "." -> fail "`.` cannot be a symbol"
    "true" -> pure (SBool True)
    "false" -> pure (SBool False)
    _ -> pure (mkSym s)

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

-- | Strict indentation-based S-expression preprocessor:
--   - Skips blank and comment-only lines.
--   - Every code line opens a `(` at its indentation level.
--   - When the next line has indent <= top of stack, pops all levels >= indent
--     and closes each with `)`.
--   - At EOF, closes all remaining open levels with `)`.
preprocessIndent :: Text -> Text
preprocessIndent input =
  let rawLines = T.lines input
      codeLines = collectLines False False [] rawLines
   in go [] [] codeLines
  where
    hasLineCont t =
      t == "\\" || " \\" `T.isSuffixOf` t || "\t\\" `T.isSuffixOf` t

    stripLineCont t = T.stripEnd (T.init t)

    collectLines _ _ acc [] = reverse acc
    collectLines True _ ((ind, prev) : restAcc) (raw : rest) =
      let (cleaned, stillInStr) = scanLine True raw
       in collectLines stillInStr False ((ind, prev <> "\n" <> cleaned) : restAcc) rest
    collectLines _ cont acc (raw : rest) =
      let (noComment, inStrAfter) = scanLine False raw
          trimmed0 = T.stripEnd (T.dropWhile (== ' ') noComment)
          ind = T.length (T.takeWhile (== ' ') noComment)
       in if T.null trimmed0
            then collectLines False cont acc rest
            else
              let nextCont = not inStrAfter && hasLineCont trimmed0
                  body = if nextCont then stripLineCont trimmed0 else trimmed0
               in case (cont, acc) of
                    (True, (pInd, prev) : restAcc) ->
                      let merged = if T.null body then prev else prev <> " " <> body
                       in collectLines inStrAfter nextCont ((pInd, merged) : restAcc) rest
                    _ ->
                      if T.null body
                        then collectLines inStrAfter nextCont acc rest
                        else collectLines inStrAfter nextCont ((ind, body) : acc) rest

    go stack acc [] =
      let closes = T.replicate (length stack) ")"
       in case acc of
            [] -> ""
            (prev : prevs) -> T.unlines (reverse ((prev <> closes) : prevs))
    go stack acc ((ind, body) : rest) =
      let (toClose, stack') = span (>= ind) stack
          closes = T.replicate (length toClose) ")"
          prefix = T.replicate ind " "
          acc' = case acc of
            [] -> [prefix <> "(" <> body]
            (prev : prevs) -> (prefix <> "(" <> body) : (prev <> closes) : prevs
       in go (ind : stack') acc' rest

    scanLine :: Bool -> Text -> (Text, Bool)
    scanLine startInStr t =
      let (out, endInStr) = scan startInStr False (T.unpack t)
       in (T.pack out, endInStr)
      where
        scan inS _ [] = ([], inS)
        scan True esc (c : cs)
          | esc = let (r, s) = scan True False cs in (c : r, s)
          | c == '\\' = let (r, s) = scan True True cs in (c : r, s)
          | c == '"' = let (r, s) = scan False False cs in (c : r, s)
          | otherwise = let (r, s) = scan True False cs in (c : r, s)
        scan False _ ('#' : '\\' : c : cs) =
          let (r, s) = scan False False cs in ('#' : '\\' : c : r, s)
        scan False _ ('#' : c : cs) =
          let (r, s) = scan False False cs in ('#' : c : r, s)
        scan False _ ('"' : cs) =
          let (r, s) = scan True False cs in ('"' : r, s)
        scan False _ (';' : _) = ([], False)
        scan False _ (c : cs) =
          let (r, s) = scan False False cs in (c : r, s)

maybeIndent :: String -> Text -> Text
maybeIndent sourceName input =
  let firstLine = T.strip (T.takeWhile (/= '\n') input)
   in if ".opi" `T.isSuffixOf` T.pack sourceName || firstLine == ";!indent"
        then preprocessIndent input
        else input
