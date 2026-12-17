{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Opus
  ( initialEnv,
    initialEnvWith,
    runLine,
    pevalSource,
    OpusResult (..),
  )
where

import Control.Monad (forM_)
import Data.FileEmbed (embedStringFile, makeRelativeToProject)
import Data.IORef (atomicModifyIORef')
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Eval (eval, runEval)
import Parser (preprocessIndent, single)
import PartialEval (partialEval)
import Prim (primEnv)
import SExpr (Env (..), SExpr (..), Sym (..), asString, displayError, emptyFrame, envFrame, frameInsert, intern)
import Text.Megaparsec (parse)
import Text.Megaparsec.Error
  ( ErrorItem (EndOfInput),
    ParseError (TrivialError),
    ParseErrorBundle (bundleErrors),
    errorBundlePretty,
  )

prelude :: Text
prelude = T.pack $(makeRelativeToProject "data/prelude.op" >>= embedStringFile)

data OpusResult
  = Success SExpr
  | Incomplete
  | Error Text

isEOFError :: ParseErrorBundle Text Void -> Bool
isEOFError bundle = any checkError (bundleErrors bundle)
  where
    checkError (TrivialError _ (Just EndOfInput) _) = True
    checkError _ = False

initialEnv :: IO Env
initialEnv = initialEnvWith []

initialEnvWith :: [(Text, SExpr)] -> IO Env
initialEnvWith extraPrims = do
  stdlibEnv <- primEnv
  let frameRef = envFrame stdlibEnv
  forM_ extraPrims $ \(name, val) -> do
    let sid = symId (intern name)
    atomicModifyIORef' frameRef (\fd -> (frameInsert sid val fd, ()))
  res <- runLine stdlibEnv "<prelude>" prelude
  case res of
    Incomplete -> error "unexpected eof in <prelude>"
    Error err -> error $ T.unpack err
    Success _ -> do
      globalFrame <- emptyFrame
      pure $ EnvChild stdlibEnv globalFrame

maybeIndent :: String -> Text -> Text
maybeIndent sourceName input =
  let firstLine = T.strip (T.takeWhile (/= '\n') input)
   in if ".opi" `T.isSuffixOf` T.pack sourceName || firstLine == ";!indent"
        then preprocessIndent input
        else input

runLine :: Env -> String -> Text -> IO OpusResult
runLine env sourceName input = do
  let src = maybeIndent sourceName input
  case parse single sourceName src of
    Left err ->
      if isEOFError err
        then pure $ Incomplete
        else pure $ Error $ T.pack $ errorBundlePretty err
    Right ast -> do
      result <- runEval env $ eval ast
      case result of
        Left err -> pure $ Error $ displayError err
        Right val -> pure $ Success val

-- | Parse Opus source, run tag-based partial evaluation, and render residual AST back to valid Opus source.
pevalSource :: Env -> String -> Text -> IO (Either Text Text)
pevalSource env sourceName input =
  let src = maybeIndent sourceName input
   in case parse single sourceName src of
        Left err -> pure $ Left $ T.pack $ errorBundlePretty err
        Right ast -> do
          res <- partialEval env ast
          pure $ Right (renderAst res)

renderAst :: SExpr -> Text
renderAst SNil = "()"
renderAst (SSym (Sym _ t)) = t
renderAst (SBool True) = "true"
renderAst (SBool False) = "false"
renderAst (SInt n) = T.pack (show n)
renderAst (SNum n) = T.pack (show n)
renderAst (SFloat d) = T.pack (show d)
renderAst (SChar c) = renderCharLit c
renderAst (SText t) = "(text " <> renderStrLit (T.unpack t) <> ")"
renderAst (SPair (SSym (Sym _ "$quote")) (SPair s@(SPair (SChar _) _) SNil)) =
  case asString s of
    Just str -> renderStrLit str
    Nothing -> "($quote " <> renderAst s <> ")"
renderAst p@(SPair _ _) = "(" <> renderList p <> ")"
renderAst _ = "()"

renderList :: SExpr -> Text
renderList (SPair h SNil) = renderAst h
renderList (SPair h t@(SPair _ _)) = renderAst h <> " " <> renderList t
renderList (SPair h t) = renderAst h <> " . " <> renderAst t
renderList other = renderAst other

renderCharLit :: Char -> Text
renderCharLit '\n' = "#\\n"
renderCharLit '\r' = "#\\r"
renderCharLit '\t' = "#\\t"
renderCharLit ' ' = "#\\w"
renderCharLit '\\' = "#\\\\"
renderCharLit c = T.pack ['#', c]

renderStrLit :: String -> Text
renderStrLit s = "\"" <> T.concatMap esc (T.pack s) <> "\""
  where
    esc '\n' = "\\n"
    esc '\r' = "\\r"
    esc '\t' = "\\t"
    esc '"' = "\\\""
    esc '\\' = "\\\\"
    esc c = T.singleton c
