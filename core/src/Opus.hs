{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Opus
  ( initialEnv,
    initialEnvWith,
    runLine,
    OpusResult (..),
  )
where

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.FileEmbed (embedStringFile, makeRelativeToProject)
import Data.IORef (atomicModifyIORef', readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Void (Void)
import Eval (eval, runEval)
import Parser (maybeIndent, single)
import Prim (binaryApp, primEnv, unaryApp)
import SExpr (Env (..), FrameData, Op (..), SExpr (..), Sym (..), displayError, emptyFrame, envFrame, frameInsert, frameLookup, intern)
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

isPurePrimVal :: Text -> SExpr -> Bool
isPurePrimVal name val
  | name == "wrap" || name == "env" = False
  | otherwise = case val of
      SOp (Op _) -> True
      SOp (OpBin _) -> True
      _ -> False

isAnyPrimVal :: Text -> SExpr -> Bool
isAnyPrimVal name val
  | name == "wrap" || name == "env" || name == "$raw-import!" = False
  | otherwise = case val of
      SOp (Op _) -> True
      SOp (OpBin _) -> True
      SOp (OpIO _) -> True
      _ -> False

quoteValOp :: SExpr
quoteValOp = SOp $ Op $ \args -> case args of
  SPair x SNil -> pure x
  _ -> pure SNil

quoteListArgs :: SExpr -> SExpr
quoteListArgs (SPair h t) = SPair (SPair quoteValOp (SPair h SNil)) (quoteListArgs t)
quoteListArgs _ = SNil

tryApplyIn :: Env -> FrameData -> (Text -> SExpr -> Bool) -> SExpr -> SExpr -> IO SExpr
tryApplyIn env fd predFn (SSym (Sym sid name)) argList =
  case frameLookup sid fd of
    Just primVal | predFn name primVal -> do
      res <- runEval env (eval (SPair primVal (quoteListArgs argList)))
      pure $ case res of
        Right v -> SPair (SSym (intern "static")) v
        Left _ -> SBool False
    _ -> pure (SBool False)
tryApplyIn _ _ _ _ _ = pure (SBool False)

initialEnvWith :: [(Text, SExpr)] -> IO Env
initialEnvWith extraPrims = do
  stdlibEnv <- primEnv
  let frameRef = envFrame stdlibEnv
  forM_ extraPrims $ \(name, val) -> do
    let sid = symId (intern name)
    atomicModifyIORef' frameRef (\fd -> (frameInsert sid val fd, ()))
  primSnapshot <- readIORef frameRef
  let metaPrims =
        [ ( "pure-prim?",
            unaryApp $ \v -> case v of
              SSym (Sym sid name) ->
                pure $ SBool $ maybe False (isPurePrimVal name) (frameLookup sid primSnapshot)
              _ -> pure (SBool False)
          ),
          ( "try-apply-pure",
            binaryApp $ \s args -> liftIO $ tryApplyIn stdlibEnv primSnapshot isPurePrimVal s args
          ),
          ( "try-apply-prim",
            binaryApp $ \s args -> liftIO $ tryApplyIn stdlibEnv primSnapshot isAnyPrimVal s args
          )
        ]
  forM_ metaPrims $ \(name, val) -> do
    let sid = symId (intern name)
    atomicModifyIORef' frameRef (\fd -> (frameInsert sid val fd, ()))
  res <- runLine stdlibEnv "<prelude>" prelude
  case res of
    Incomplete -> error "unexpected eof in <prelude>"
    Error err -> error $ T.unpack err
    Success _ -> do
      globalFrame <- emptyFrame
      pure $ EnvChild stdlibEnv globalFrame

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
