{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Prim (primEnv) where

import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadIO (..), MonadReader (..))
import Data.IORef (newIORef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Eval (apply, countLen, eval, evalFast)
import Parser (single)
import SExpr
  ( BinOp (..),
    Env (..),
    Eval (..),
    EvalError (..),
    Op (..),
    ParamSpec (..),
    SExpr (..),
    Sym (..),
    intern,
    mkTable,
    renderVal,
    underscoreId,
  )
import Text.Megaparsec (errorBundlePretty, parse)

len :: SExpr -> Eval Int
len args = case countLen 0 args of
  Right n -> pure n
  Left err -> throwError err

{-# INLINE unary #-}
unary :: (SExpr -> Eval SExpr) -> SExpr -> Eval SExpr
unary op (SPair arg SNil) = op arg
unary _ args = throwError . ArityError 1 =<< len args

{-# INLINE ternary #-}
ternary :: (SExpr -> SExpr -> SExpr -> Eval SExpr) -> SExpr -> Eval SExpr
ternary op (SPair a1 (SPair a2 (SPair a3 SNil))) = op a1 a2 a3
ternary _ args = throwError . ArityError 3 =<< len args

{-# INLINE unaryApp #-}
unaryApp :: (SExpr -> Eval SExpr) -> SExpr
unaryApp op = SOp $ Op $ \args -> Eval $ \env k -> case args of
  SPair a SNil -> evalFast a env $ \a' -> unEval (op a') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 1 n
    Left err -> pure $ Left err

parseParamName :: SExpr -> Eval (Maybe Int)
parseParamName (SSym (Sym sid _))
  | sid == underscoreId = pure Nothing
  | otherwise = pure (Just sid)
parseParamName x = throwError $ TypeError $ renderVal True x <> " not a symbol"

parseParams :: SExpr -> Eval ParamSpec
parseParams = go [] 0
  where
    go acc !n SNil = pure $ PExact (reverse acc) n
    go acc !n (SPair p rest) = do
      p' <- parseParamName p
      go (p' : acc) (n + 1) rest
    go acc !n rest = do
      r' <- parseParamName rest
      pure $ PVar (reverse acc) n r'

wrap :: SExpr -> Eval SExpr
wrap (SOp (OpVau staticParent spec Nothing expr)) =
  case spec of
    PExact [] 0 -> do
      cache <- liftIO $ newIORef Nothing
      pure $ SOp $ OpApp0 staticParent expr cache
    PExact [Just s1] 1 -> do
      cache <- liftIO $ newIORef Nothing
      pure $ SOp $ OpApp1 staticParent s1 expr cache
    PExact [Just s1, Just s2] 2 | s1 /= s2 -> do
      cache <- liftIO $ newIORef Nothing
      pure $ SOp $ OpApp2 staticParent s1 s2 expr cache
    PExact [Just s1, Just s2, Just s3] 3 | s1 /= s2 && s1 /= s3 && s2 /= s3 -> do
      cache <- liftIO $ newIORef Nothing
      pure $ SOp $ OpApp3 staticParent s1 s2 s3 expr cache
    _ -> pure $ wrapGeneral (SOp (OpVau staticParent spec Nothing expr))
wrap op = pure $ wrapGeneral op

wrapGeneral :: SExpr -> SExpr
wrapGeneral op = SOp $ Op $ \args -> evalArgs args >>= apply op
  where
    evalArgs SNil = pure SNil
    evalArgs (SPair l r) = do
      l' <- eval l
      r' <- evalArgs r
      pure $ SPair l' r'
    evalArgs _ = throwError $ TypeError "improper list"

vau :: SExpr -> SExpr -> SExpr -> Eval SExpr
vau params envParam expr = do
  spec <- parseParams params
  mEnvName <- parseParamName envParam
  case (spec, mEnvName, expr) of
    (PExact [Just s] 1, Nothing, SSym (Sym s' _)) | s == s' -> pure $ SOp OpProj1
    (PVar [Just s] 1 Nothing, Nothing, SSym (Sym s' _)) | s == s' -> pure $ SOp OpProjHead
    (PVar [Nothing] 1 (Just s), Nothing, SSym (Sym s' _)) | s == s' -> pure $ SOp OpProjTail
    _ -> do
      staticParent <- ask
      pure $ SOp $ OpVau staticParent spec mEnvName expr

display :: SExpr -> Eval SExpr
display arg = do
  liftIO $ TIO.putStr $ renderVal False arg
  pure SNil

show' :: SExpr -> Eval SExpr
show' arg = pure $ foldr (SPair . SChar) SNil $ T.unpack $ renderVal False arg

rawImport :: SExpr -> Eval SExpr
rawImport (SSym (Sym _ filename)) = do
  content <- liftIO $ TIO.readFile (T.unpack filename)
  case parse single (T.unpack filename) content of
    Left err -> throwError $ RuntimeError (T.pack $ errorBundlePretty err)
    Right ast -> eval ast
rawImport arg = throwError $ TypeError $ "import expects a filename, got " <> renderVal True arg

primitives :: [(Text, SExpr)]
primitives =
  [ ("$define!", SOp OpDef),
    ("$set!", SOp OpSet),
    ("$if", SOp OpIf),
    ("$vau", SOp $ Op $ ternary vau),
    ("wrap", unaryApp wrap),
    ("+", SOp $ OpBin BAdd),
    ("-", SOp $ OpBin BSub),
    ("*", SOp $ OpBin BMul),
    ("/", SOp $ OpBin BDiv),
    ("cons", SOp $ OpBin BCons),
    ("display!", unaryApp display),
    ("show", unaryApp show'),
    ("=", SOp $ OpBin BEq),
    ("<", SOp $ OpBin BLt),
    ("call/cc", SOp OpCallCC),
    ("$raw-import!", SOp $ Op $ unary rawImport),
    ("$begin", SOp OpBegin)
  ]

primEnv :: IO Env
primEnv = do
  frame <- newIORef $ mkTable [(symId (intern name), val) | (name, val) <- primitives]
  pure $ EnvRoot frame
