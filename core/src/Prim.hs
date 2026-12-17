{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

module Prim (primEnv) where

import Control.Concurrent (forkIO, getNumCapabilities, threadDelay)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, putMVar, takeMVar, tryTakeMVar)
import Control.Exception (SomeException, catch)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadIO (..), MonadReader (..))
import Data.Char (chr, ord)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Eval (apply, countLen, eval, evalFast, getFunctionTier, inspectFunctionIR, runEval)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Exts (Int (..), newArray#, readArray#, writeArray#)
import GHC.IO (IO (..))
import Parser (maybeIndent, single)
import PartialEval (partialEval)
import SExpr
  ( BinOp (..),
    Env (..),
    Eval (..),
    EvalError (..),
    Op (..),
    OpusVec (..),
    PTree (..),
    ParamSpec (..),
    SExpr (..),
    Sym (..),
    asString,
    intern,
    mkTable,
    renderVal,
    strToSExpr,
    underscoreId,
  )
import System.IO (hFlush, stdout)
import Text.Megaparsec (errorBundlePretty, parse)
import Text.Read (readMaybe)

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

{-# INLINE nullaryIO #-}
nullaryIO :: Eval SExpr -> SExpr
nullaryIO op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SNil -> unEval op env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 0 n
    Left err -> pure $ Left err

{-# INLINE unaryApp #-}
unaryApp :: (SExpr -> Eval SExpr) -> SExpr
unaryApp op = SOp $ Op $ \args -> Eval $ \env k -> case args of
  SPair a SNil -> evalFast a env $ \a' -> unEval (op a') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 1 n
    Left err -> pure $ Left err

{-# INLINE unaryIO #-}
unaryIO :: (SExpr -> Eval SExpr) -> SExpr
unaryIO op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SPair a SNil -> evalFast a env $ \a' -> unEval (op a') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 1 n
    Left err -> pure $ Left err

{-# INLINE binaryApp #-}
binaryApp :: (SExpr -> SExpr -> Eval SExpr) -> SExpr
binaryApp op = SOp $ Op $ \args -> Eval $ \env k -> case args of
  SPair a (SPair b SNil) ->
    evalFast a env $ \a' ->
      evalFast b env $ \b' ->
        unEval (op a' b') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 2 n
    Left err -> pure $ Left err

{-# INLINE binaryIO #-}
binaryIO :: (SExpr -> SExpr -> Eval SExpr) -> SExpr
binaryIO op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SPair a (SPair b SNil) ->
    evalFast a env $ \a' ->
      evalFast b env $ \b' ->
        unEval (op a' b') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 2 n
    Left err -> pure $ Left err

{-# INLINE ternaryIO #-}
ternaryIO :: (SExpr -> SExpr -> SExpr -> Eval SExpr) -> SExpr
ternaryIO op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SPair a (SPair b (SPair c SNil)) ->
    evalFast a env $ \a' ->
      evalFast b env $ \b' ->
        evalFast c env $ \c' ->
          unEval (op a' b' c') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 3 n
    Left err -> pure $ Left err

{-# INLINE variadicApp #-}
variadicApp :: ([SExpr] -> Eval SExpr) -> SExpr
variadicApp op = SOp $ Op $ \args -> evalList args >>= op
  where
    evalList SNil = pure []
    evalList (SPair x rest) = do
      x' <- eval x
      xs' <- evalList rest
      pure (x' : xs')
    evalList _ = throwError $ TypeError "improper list"

parseParamName :: SExpr -> Eval (Maybe Int)
parseParamName (SSym (Sym sid _))
  | sid == underscoreId = pure Nothing
  | otherwise = pure (Just sid)
parseParamName x = throwError $ TypeError $ renderVal True x <> " not a symbol"

parsePTree :: SExpr -> Eval PTree
parsePTree SNil = pure PNil
parsePTree (SSym (Sym sid _))
  | sid == underscoreId = pure PWild
  | otherwise = pure (PSym sid)
parsePTree (SPair l r) = PPair <$> parsePTree l <*> parsePTree r
parsePTree x = throwError $ TypeError $ renderVal True x <> " not a valid parameter pattern"

parseParams :: SExpr -> Eval ParamSpec
parseParams root = go [] 0 root
  where
    go acc !n SNil = pure $ PExact (reverse acc) n
    go acc !n (SPair (SSym (Sym sid _)) rest) =
      let p' = if sid == underscoreId then Nothing else Just sid
       in go (p' : acc) (n + 1) rest
    go _ _ (SPair (SPair _ _) _) = PTreeSpec <$> parsePTree root
    go _ _ (SPair SNil _) = PTreeSpec <$> parsePTree root
    go _ _ (SPair bad _) = throwError $ TypeError $ renderVal True bad <> " not a symbol"
    go acc !n rest = do
      r' <- parseParamName rest
      pure $ PVar (reverse acc) n r'

allUnique :: [Int] -> Bool
allUnique [] = True
allUnique (x : xs) = not (x `elem` xs) && allUnique xs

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
    PExact ps n | n >= 4 -> case sequence ps of
      Just sids | allUnique sids -> do
        cache <- liftIO $ newIORef Nothing
        pure $ SOp $ OpAppN staticParent sids n expr cache
      _ -> pure $ wrapGeneral (SOp (OpVau staticParent spec Nothing expr))
    _ -> pure $ wrapGeneral (SOp (OpVau staticParent spec Nothing expr))
wrap op = pure $ wrapGeneral op

wrapGeneral :: SExpr -> SExpr
wrapGeneral op = SOp $ ctor $ \args -> evalArgs args >>= apply op
  where
    ctor = case op of
      SOp (OpIO _) -> OpIO
      SOp OpDef -> OpIO
      SOp OpCallCC -> OpIO
      SOp (OpCont _) -> OpIO
      _ -> Op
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
  liftIO $ TIO.putStr (renderVal False arg) >> hFlush stdout
  pure SNil

show' :: SExpr -> Eval SExpr
show' arg = pure $ strToSExpr $ T.unpack $ renderVal False arg

rawImport :: SExpr -> Eval SExpr
rawImport (SSym (Sym _ filename)) = do
  let path = T.unpack filename
  content <- liftIO $ TIO.readFile path
  case parse single path (maybeIndent path content) of
    Left err -> throwError $ RuntimeError (T.pack $ errorBundlePretty err)
    Right ast -> eval ast
rawImport arg = throwError $ TypeError $ "import expects a filename, got " <> renderVal True arg

-- Concurrency primitives

spawnPrim :: SExpr -> Eval SExpr
spawnPrim fn = do
  env <- ask
  mv <- liftIO newEmptyMVar
  _ <- liftIO $ forkIO $ do
    res <-
      runEval env (apply fn SNil)
        `catch` (\(e :: SomeException) -> pure $ Left $ RuntimeError $ T.pack (show e))
    putMVar mv res
  pure $ SThread mv

sleepPrim :: SExpr -> Eval SExpr
sleepPrim (SInt ms) = do
  liftIO $ threadDelay (max 0 ms * 1000)
  pure SNil
sleepPrim (SNum ms) = do
  liftIO $ threadDelay (fromIntegral (max 0 ms) * 1000)
  pure SNil
sleepPrim x = throwError $ TypeError $ "sleep! expects milliseconds, got " <> renderVal True x

numCpusPrim :: Eval SExpr
numCpusPrim = SInt <$> liftIO getNumCapabilities

chanPrim :: Eval SExpr
chanPrim = SChan <$> liftIO newChan

sendPrim :: SExpr -> SExpr -> Eval SExpr
sendPrim (SChan ch) val = do
  liftIO $ writeChan ch val
  pure SNil
sendPrim x _ = throwError $ TypeError $ "send! expects a chan, got " <> renderVal True x

recvPrim :: SExpr -> Eval SExpr
recvPrim (SChan ch) = liftIO $ readChan ch
recvPrim x = throwError $ TypeError $ "recv! expects a chan, got " <> renderVal True x

mvarPrim :: SExpr -> Eval SExpr
mvarPrim val = SMVar <$> liftIO (newMVar val)

mvarEmptyPrim :: Eval SExpr
mvarEmptyPrim = SMVar <$> liftIO newEmptyMVar

takePrim :: SExpr -> Eval SExpr
takePrim (SMVar mv) = liftIO $ takeMVar mv
takePrim x = throwError $ TypeError $ "take! expects an mvar, got " <> renderVal True x

tryTakePrim :: SExpr -> Eval SExpr
tryTakePrim (SMVar mv) = do
  res <- liftIO $ tryTakeMVar mv
  pure $ case res of
    Just v -> v
    Nothing -> SBool False
tryTakePrim x = throwError $ TypeError $ "try-take! expects an mvar, got " <> renderVal True x

putPrim :: SExpr -> SExpr -> Eval SExpr
putPrim (SMVar mv) val = do
  liftIO $ putMVar mv val
  pure SNil
putPrim x _ = throwError $ TypeError $ "put! expects an mvar, got " <> renderVal True x

refPrim :: SExpr -> Eval SExpr
refPrim val = SRef <$> liftIO (newIORef val)

derefPrim :: SExpr -> Eval SExpr
derefPrim (SRef r) = liftIO $ readIORef r
derefPrim x = throwError $ TypeError $ "deref! expects a ref, got " <> renderVal True x

refSetPrim :: SExpr -> SExpr -> Eval SExpr
refSetPrim (SRef r) val = liftIO $ atomicModifyIORef' r (\_ -> (val, val))
refSetPrim x _ = throwError $ TypeError $ "ref-set! expects a ref, got " <> renderVal True x

atomicAddPrim :: SExpr -> SExpr -> Eval SExpr
atomicAddPrim (SRef r) delta = case delta of
  SInt d -> liftIO $ atomicModifyIORef' r (step (toInteger d))
  SNum d -> liftIO $ atomicModifyIORef' r (step d)
  _ -> throwError $ TypeError $ "atomic-add! expects a number, got " <> renderVal True delta
  where
    step d (SInt cur) =
      let !n = toInteger cur + d
          !v = if n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int)
                 then SInt (fromInteger n)
                 else SNum n
       in (v, v)
    step d (SNum cur) =
      let !v = SNum (cur + d)
       in (v, v)
    step _ cur = (cur, cur)
atomicAddPrim x _ = throwError $ TypeError $ "atomic-add! expects a ref, got " <> renderVal True x

-- Time & String primitives

nowMsPrim :: Eval SExpr
nowMsPrim = do
  ns <- liftIO getMonotonicTimeNSec
  pure $ SInt (fromIntegral (ns `div` 1000000))

expectStr :: Text -> SExpr -> Eval String
expectStr fnName v = case asString v of
  Just s -> pure s
  Nothing -> throwError $ TypeError $ fnName <> " expects a string, got " <> renderVal True v

stringAppendPrim :: [SExpr] -> Eval SExpr
stringAppendPrim xs = do
  ss <- mapM (expectStr "string-append") xs
  pure $ strToSExpr (concat ss)

stringSplitPrim :: SExpr -> SExpr -> Eval SExpr
stringSplitPrim sepExpr strExpr = do
  sep <- expectStr "string-split" sepExpr
  str <- expectStr "string-split" strExpr
  let parts =
        if null sep
          then map (: []) str
          else map T.unpack $ T.splitOn (T.pack sep) (T.pack str)
  pure $ foldr (SPair . strToSExpr) SNil parts

stringStartsWithPrim :: SExpr -> SExpr -> Eval SExpr
stringStartsWithPrim prefExpr strExpr = do
  pref <- expectStr "string-starts-with?" prefExpr
  str <- expectStr "string-starts-with?" strExpr
  pure $ SBool (T.pack pref `T.isPrefixOf` T.pack str)

stringLengthPrim :: SExpr -> Eval SExpr
stringLengthPrim strExpr = do
  str <- expectStr "string-length" strExpr
  pure $ SInt (length str)

stringToIntPrim :: SExpr -> Eval SExpr
stringToIntPrim strExpr = do
  str <- expectStr "string->int" strExpr
  case readMaybe (T.unpack (T.strip (T.pack str))) :: Maybe Integer of
    Just n
      | n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int) ->
          pure $ SInt (fromInteger n)
      | otherwise -> pure $ SNum n
    Nothing -> pure $ SBool False

charToIntPrim :: SExpr -> Eval SExpr
charToIntPrim (SChar c) = pure $ SInt (ord c)
charToIntPrim x = throwError $ TypeError $ "char->int expects a char, got " <> renderVal True x

intToCharPrim :: SExpr -> Eval SExpr
intToCharPrim (SInt n) = pure $ SChar (chr n)
intToCharPrim (SNum n) = pure $ SChar (chr (fromInteger n))
intToCharPrim x = throwError $ TypeError $ "int->char expects an int, got " <> renderVal True x

llvmIrPrim :: SExpr -> Eval SExpr
llvmIrPrim fn = do
  res <- liftIO $ inspectFunctionIR fn
  case res of
    Left err -> throwError err
    Right (_, _, _, _, ir) -> pure $ strToSExpr (T.unpack ir)

jitTierPrim :: SExpr -> Eval SExpr
jitTierPrim fn = do
  res <- liftIO $ getFunctionTier fn
  case res of
    Left err -> throwError err
    Right sym -> pure sym

pevalPrim :: SExpr -> Eval SExpr
pevalPrim ast = do
  env <- ask
  liftIO $ partialEval env ast

pairQPrim :: SExpr -> Eval SExpr
pairQPrim (SPair _ _) = pure (SBool True)
pairQPrim _ = pure (SBool False)

symQPrim :: SExpr -> Eval SExpr
symQPrim (SSym _) = pure (SBool True)
symQPrim _ = pure (SBool False)

intQPrim :: SExpr -> Eval SExpr
intQPrim (SInt _) = pure (SBool True)
intQPrim (SNum _) = pure (SBool True)
intQPrim _ = pure (SBool False)

charQPrim :: SExpr -> Eval SExpr
charQPrim (SChar _) = pure (SBool True)
charQPrim _ = pure (SBool False)

boolQPrim :: SExpr -> Eval SExpr
boolQPrim (SBool _) = pure (SBool True)
boolQPrim _ = pure (SBool False)

symToStrPrim :: SExpr -> Eval SExpr
symToStrPrim (SSym (Sym _ t)) = pure $ strToSExpr (T.unpack t)
symToStrPrim x = throwError $ TypeError $ "sym->string expects a symbol, got " <> renderVal True x

strToSymPrim :: SExpr -> Eval SExpr
strToSymPrim x = do
  s <- expectStr "string->sym" x
  pure $ SSym (intern (T.pack s))

-- O(1) native mutable vector primitives (GHC.Exts.MutableArray#)

newVecIO :: Int -> SExpr -> IO OpusVec
newVecIO n@(I# n#) initVal = IO $ \s ->
  case newArray# n# initVal s of
    (# s', marr# #) -> (# s', OpusVec n marr# #)

readVecIO :: OpusVec -> Int -> IO SExpr
readVecIO (OpusVec _ marr#) (I# i#) = IO $ \s -> readArray# marr# i# s

writeVecIO :: OpusVec -> Int -> SExpr -> IO ()
writeVecIO (OpusVec _ marr#) (I# i#) val = IO $ \s ->
  case writeArray# marr# i# val s of
    s' -> (# s', () #)

vecNewPrim :: SExpr -> SExpr -> Eval SExpr
vecNewPrim (SInt n) initVal
  | n >= 0 = SVec <$> liftIO (newVecIO n initVal)
  | otherwise = throwError $ RuntimeError "vec! length must be non-negative"
vecNewPrim (SNum n) initVal
  | n >= 0 = SVec <$> liftIO (newVecIO (fromInteger n) initVal)
  | otherwise = throwError $ RuntimeError "vec! length must be non-negative"
vecNewPrim x _ = throwError $ TypeError $ "vec! expects an int length, got " <> renderVal True x

listToVecPrim :: SExpr -> Eval SExpr
listToVecPrim lst = do
  xs <- toList lst
  let n = length xs
  v <- liftIO $ newVecIO n SNil
  liftIO $ fill v 0 xs
  pure (SVec v)
  where
    toList :: SExpr -> Eval [SExpr]
    toList SNil = pure []
    toList (SPair h t) = (h :) <$> toList t
    toList _ = throwError $ TypeError "list->vec! expects a proper list"
    fill _ _ [] = pure ()
    fill v !i (x : xs) = writeVecIO v i x >> fill v (i + 1) xs

vecGetPrim :: SExpr -> SExpr -> Eval SExpr
vecGetPrim (SVec v@(OpusVec n _)) (SInt i)
  | i >= 0 && i < n = liftIO $ readVecIO v i
  | otherwise = throwError $ RuntimeError $ "vec-get! index out of bounds: " <> T.pack (show i)
vecGetPrim (SVec v@(OpusVec n _)) (SNum i)
  | i >= 0 && i < toInteger n = liftIO $ readVecIO v (fromInteger i)
  | otherwise = throwError $ RuntimeError $ "vec-get! index out of bounds: " <> T.pack (show i)
vecGetPrim x _ = throwError $ TypeError $ "vec-get! expects (vec, int), got " <> renderVal True x

vecSetPrim :: SExpr -> SExpr -> SExpr -> Eval SExpr
vecSetPrim (SVec v@(OpusVec n _)) (SInt i) val
  | i >= 0 && i < n = liftIO (writeVecIO v i val) >> pure val
  | otherwise = throwError $ RuntimeError $ "vec-set! index out of bounds: " <> T.pack (show i)
vecSetPrim (SVec v@(OpusVec n _)) (SNum i) val
  | i >= 0 && i < toInteger n = liftIO (writeVecIO v (fromInteger i) val) >> pure val
  | otherwise = throwError $ RuntimeError $ "vec-set! index out of bounds: " <> T.pack (show i)
vecSetPrim x _ _ = throwError $ TypeError $ "vec-set! expects (vec, int, val), got " <> renderVal True x

vecLenPrim :: SExpr -> Eval SExpr
vecLenPrim (SVec (OpusVec n _)) = pure (SInt n)
vecLenPrim x = throwError $ TypeError $ "vec-len expects a vec, got " <> renderVal True x

vecToListPrim :: SExpr -> Eval SExpr
vecToListPrim (SVec v@(OpusVec n _)) = liftIO $ go (n - 1) SNil
  where
    go !i acc
      | i < 0 = pure acc
      | otherwise = do
          x <- readVecIO v i
          go (i - 1) (SPair x acc)
vecToListPrim x = throwError $ TypeError $ "vec->list! expects a vec, got " <> renderVal True x

-- Thread-safe native dictionary primitives (IORef + Data.Map.Strict)

dictNewPrim :: Eval SExpr
dictNewPrim = SDict <$> liftIO (newIORef Map.empty)

dictGetPrim :: SExpr -> SExpr -> Eval SExpr
dictGetPrim (SDict ref) key = do
  m <- liftIO $ readIORef ref
  pure $ case Map.lookup key m of
    Just v -> v
    Nothing -> SBool False
dictGetPrim x _ = throwError $ TypeError $ "dict-get! expects a dict, got " <> renderVal True x

dictHasPrim :: SExpr -> SExpr -> Eval SExpr
dictHasPrim (SDict ref) key = do
  m <- liftIO $ readIORef ref
  pure $ SBool (Map.member key m)
dictHasPrim x _ = throwError $ TypeError $ "dict-has?! expects a dict, got " <> renderVal True x

dictSetPrim :: SExpr -> SExpr -> SExpr -> Eval SExpr
dictSetPrim (SDict ref) key val =
  liftIO $ atomicModifyIORef' ref (\m -> (Map.insert key val m, val))
dictSetPrim x _ _ = throwError $ TypeError $ "dict-set! expects a dict, got " <> renderVal True x

dictDelPrim :: SExpr -> SExpr -> Eval SExpr
dictDelPrim (SDict ref) key =
  liftIO $ atomicModifyIORef' ref (\m -> (Map.delete key m, SNil))
dictDelPrim x _ = throwError $ TypeError $ "dict-del! expects a dict, got " <> renderVal True x

dictLenPrim :: SExpr -> Eval SExpr
dictLenPrim (SDict ref) = do
  m <- liftIO $ readIORef ref
  pure $ SInt (Map.size m)
dictLenPrim x = throwError $ TypeError $ "dict-len! expects a dict, got " <> renderVal True x

dictKeysPrim :: SExpr -> Eval SExpr
dictKeysPrim (SDict ref) = do
  m <- liftIO $ readIORef ref
  pure $ foldr SPair SNil (Map.keys m)
dictKeysPrim x = throwError $ TypeError $ "dict-keys! expects a dict, got " <> renderVal True x

-- Compact immutable Text primitives (Haskell Data.Text / C flat UTF-8 buffer)

expectText :: Text -> SExpr -> Eval Text
expectText _ (SText t) = pure t
expectText fname x = case asString x of
  Just s -> pure (T.pack s)
  Nothing -> throwError $ TypeError $ fname <> " expects a text or string, got " <> renderVal True x

textPrim :: SExpr -> Eval SExpr
textPrim x = SText <$> expectText "text" x

textQPrim :: SExpr -> Eval SExpr
textQPrim (SText _) = pure (SBool True)
textQPrim _ = pure (SBool False)

textToStrPrim :: SExpr -> Eval SExpr
textToStrPrim x = strToSExpr . T.unpack <$> expectText "text->string" x

textAppendPrim :: [SExpr] -> Eval SExpr
textAppendPrim xs = SText . T.concat <$> mapM (expectText "text-append") xs

textSplitPrim :: SExpr -> SExpr -> Eval SExpr
textSplitPrim sepVal txtVal = do
  sep <- expectText "text-split" sepVal
  txt <- expectText "text-split" txtVal
  let parts = if T.null sep then [txt] else T.splitOn sep txt
  pure $ foldr (SPair . SText) SNil parts

textStartsWithPrim :: SExpr -> SExpr -> Eval SExpr
textStartsWithPrim prefVal txtVal = do
  pref <- expectText "text-starts-with?" prefVal
  txt <- expectText "text-starts-with?" txtVal
  pure $ SBool (T.isPrefixOf pref txt)

textLengthPrim :: SExpr -> Eval SExpr
textLengthPrim x = SInt . T.length <$> expectText "text-length" x

textToIntPrim :: SExpr -> Eval SExpr
textToIntPrim x = do
  t <- expectText "text->int" x
  case reads (T.unpack t) of
    [(n :: Integer, "")] ->
      if n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int)
        then pure $ SInt (fromInteger n)
        else pure $ SNum n
    _ -> pure $ SBool False

intToTextPrim :: SExpr -> Eval SExpr
intToTextPrim (SInt n) = pure $ SText (T.pack (show n))
intToTextPrim (SNum n) = pure $ SText (T.pack (show n))
intToTextPrim x = throwError $ TypeError $ "int->text expects an integer, got " <> renderVal True x

-- Floating-point & math primitives

toDouble :: Text -> SExpr -> Eval Double
toDouble _ (SFloat d) = pure d
toDouble _ (SInt n) = pure (fromIntegral n)
toDouble _ (SNum n) = pure (fromInteger n)
toDouble fname x = throwError $ TypeError $ fname <> " expects a number, got " <> renderVal True x

floatQPrim :: SExpr -> Eval SExpr
floatQPrim (SFloat _) = pure (SBool True)
floatQPrim _ = pure (SBool False)

intToFloatPrim :: SExpr -> Eval SExpr
intToFloatPrim x = SFloat <$> toDouble "int->float" x

floatToIntPrim :: SExpr -> Eval SExpr
floatToIntPrim x = do
  d <- toDouble "float->int" x
  let n :: Integer
      n = truncate d
  if n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int)
    then pure $ SInt (fromInteger n)
    else pure $ SNum n

strToFloatPrim :: SExpr -> Eval SExpr
strToFloatPrim x = do
  t <- expectText "string->float" x
  case reads (T.unpack t) of
    [(d :: Double, "")] -> pure (SFloat d)
    _ -> pure (SBool False)

unaryMath :: Text -> (Double -> Double) -> SExpr -> Eval SExpr
unaryMath fname f x = SFloat . f <$> toDouble fname x

powPrim :: SExpr -> SExpr -> Eval SExpr
powPrim a b = do
  da <- toDouble "pow" a
  db <- toDouble "pow" b
  pure $ SFloat (da ** db)

floorPrim, ceilPrim, roundPrim :: SExpr -> Eval SExpr
floorPrim x = do
  d <- toDouble "floor" x
  pure $ SInt (floor d)
ceilPrim x = do
  d <- toDouble "ceil" x
  pure $ SInt (ceiling d)
roundPrim x = do
  d <- toDouble "round" x
  pure $ SInt (round d)

intOrNum :: Integer -> SExpr
intOrNum n
  | n >= toInteger (minBound :: Int) && n <= toInteger (maxBound :: Int) = SInt (fromInteger n)
  | otherwise = SNum n

neqPrim, lePrim, gtPrim, gePrim, minPrim, maxPrim, modPrim :: SExpr -> SExpr -> Eval SExpr
neqPrim a b = pure $ SBool (a /= b)
lePrim a b = pure $ SBool (a <= b)
gtPrim a b = pure $ SBool (a > b)
gePrim a b = pure $ SBool (a >= b)
minPrim a b = pure $ if a < b then a else b
maxPrim a b = pure $ if a < b then b else a
modPrim (SInt _) (SInt 0) = throwError (RuntimeError "division by zero")
modPrim (SInt a) (SInt b) = pure $ SInt (a `rem` b)
modPrim (SNum _) (SNum 0) = throwError (RuntimeError "division by zero")
modPrim (SNum a) (SNum b) = pure $ SNum (a `rem` b)
modPrim (SInt a) (SNum b)
  | b == 0 = throwError (RuntimeError "division by zero")
  | otherwise = pure $ intOrNum (toInteger a `rem` b)
modPrim (SNum a) (SInt b)
  | b == 0 = throwError (RuntimeError "division by zero")
  | otherwise = pure $ intOrNum (a `rem` toInteger b)
modPrim a b = throwError $ TypeError $ "mod expects 2 integers, got " <> renderVal True a <> ", " <> renderVal True b

negPrim, absPrim, evenQPrim, oddQPrim :: SExpr -> Eval SExpr
negPrim (SInt n) = pure $ intOrNum (negate (toInteger n))
negPrim (SNum n) = pure $ SNum (negate n)
negPrim (SFloat d) = pure $ SFloat (negate d)
negPrim x = throwError $ TypeError $ "neg expects a number, got " <> renderVal True x
absPrim (SInt n) = pure $ intOrNum (abs (toInteger n))
absPrim (SNum n) = pure $ SNum (abs n)
absPrim (SFloat d) = pure $ SFloat (abs d)
absPrim x = throwError $ TypeError $ "abs expects a number, got " <> renderVal True x
evenQPrim (SInt n) = pure $ SBool (even n)
evenQPrim (SNum n) = pure $ SBool (even n)
evenQPrim x = throwError $ TypeError $ "even? expects an integer, got " <> renderVal True x
oddQPrim (SInt n) = pure $ SBool (odd n)
oddQPrim (SNum n) = pure $ SBool (odd n)
oddQPrim x = throwError $ TypeError $ "odd? expects an integer, got " <> renderVal True x

carPrim, cdrPrim :: SExpr -> Eval SExpr
carPrim (SPair h _) = pure h
carPrim x = throwError $ TypeError $ "car expects a pair, got " <> renderVal True x
cdrPrim (SPair _ t) = pure t
cdrPrim x = throwError $ TypeError $ "cdr expects a pair, got " <> renderVal True x

primitives :: [(Text, SExpr)]
primitives =
  [ ("$define!", SOp OpDef),
    ("$if", SOp OpIf),
    ("$vau", SOp $ OpVauCtor $ ternary vau),
    ("wrap", unaryApp wrap),
    ("+", SOp $ OpBin BAdd),
    ("-", SOp $ OpBin BSub),
    ("*", SOp $ OpBin BMul),
    ("/", SOp $ OpBin BDiv),
    ("mod", binaryApp modPrim),
    ("neg", unaryApp negPrim),
    ("abs", unaryApp absPrim),
    ("min", binaryApp minPrim),
    ("max", binaryApp maxPrim),
    ("even?", unaryApp evenQPrim),
    ("odd?", unaryApp oddQPrim),
    ("cons", SOp $ OpBin BCons),
    ("car", unaryApp carPrim),
    ("cdr", unaryApp cdrPrim),
    ("display!", unaryIO display),
    ("show", unaryApp show'),
    ("=", SOp $ OpBin BEq),
    ("!=", binaryApp neqPrim),
    ("<", SOp $ OpBin BLt),
    ("<=", binaryApp lePrim),
    (">", binaryApp gtPrim),
    (">=", binaryApp gePrim),
    ("call/cc", SOp OpCallCC),
    ("$raw-import!", SOp $ OpIO $ unary rawImport),
    ("$comptime!", SOp OpComptime),
    ("$begin", SOp OpBegin),
    -- Concurrency
    ("spawn!", unaryIO spawnPrim),
    ("sleep!", unaryIO sleepPrim),
    ("num-cpus!", nullaryIO numCpusPrim),
    ("chan!", nullaryIO chanPrim),
    ("send!", binaryIO sendPrim),
    ("recv!", unaryIO recvPrim),
    ("mvar!", unaryIO mvarPrim),
    ("mvar-empty!", nullaryIO mvarEmptyPrim),
    ("take!", unaryIO takePrim),
    ("try-take!", unaryIO tryTakePrim),
    ("put!", binaryIO putPrim),
    ("ref!", unaryIO refPrim),
    ("deref!", unaryIO derefPrim),
    ("ref-set!", binaryIO refSetPrim),
    ("atomic-add!", binaryIO atomicAddPrim),
    -- Time & Strings
    ("now-ms!", nullaryIO nowMsPrim),
    ("string-append", variadicApp stringAppendPrim),
    ("string-split", binaryApp stringSplitPrim),
    ("string-starts-with?", binaryApp stringStartsWithPrim),
    ("string-length", unaryApp stringLengthPrim),
    ("string->int", unaryApp stringToIntPrim),
    ("char->int", unaryApp charToIntPrim),
    ("int->char", unaryApp intToCharPrim),
    -- Floating-point & Math
    ("float?", unaryApp floatQPrim),
    ("int->float", unaryApp intToFloatPrim),
    ("float->int", unaryApp floatToIntPrim),
    ("string->float", unaryApp strToFloatPrim),
    ("sqrt", unaryApp (unaryMath "sqrt" sqrt)),
    ("sin", unaryApp (unaryMath "sin" sin)),
    ("cos", unaryApp (unaryMath "cos" cos)),
    ("tan", unaryApp (unaryMath "tan" tan)),
    ("exp", unaryApp (unaryMath "exp" exp)),
    ("log", unaryApp (unaryMath "log" log)),
    ("pow", binaryApp powPrim),
    ("floor", unaryApp floorPrim),
    ("ceil", unaryApp ceilPrim),
    ("round", unaryApp roundPrim),
    -- Compact Immutable Text
    ("text", unaryApp textPrim),
    ("text?", unaryApp textQPrim),
    ("text->string", unaryApp textToStrPrim),
    ("text-append", variadicApp textAppendPrim),
    ("text-split", binaryApp textSplitPrim),
    ("text-starts-with?", binaryApp textStartsWithPrim),
    ("text-length", unaryApp textLengthPrim),
    ("text->int", unaryApp textToIntPrim),
    ("int->text", unaryApp intToTextPrim),
    -- Native O(1) Vectors
    ("vec!", binaryIO vecNewPrim),
    ("list->vec!", unaryIO listToVecPrim),
    ("vec-get!", binaryIO vecGetPrim),
    ("vec-set!", ternaryIO vecSetPrim),
    ("vec-len", unaryApp vecLenPrim),
    ("vec->list!", unaryIO vecToListPrim),
    -- Native Thread-Safe Dictionaries
    ("dict!", nullaryIO dictNewPrim),
    ("dict-get!", binaryIO dictGetPrim),
    ("dict-has?!", binaryIO dictHasPrim),
    ("dict-set!", ternaryIO dictSetPrim),
    ("dict-del!", binaryIO dictDelPrim),
    ("dict-len!", unaryIO dictLenPrim),
    ("dict-keys!", unaryIO dictKeysPrim),
    -- Type predicates & Symbol conversion
    ("pair?", unaryApp pairQPrim),
    ("sym?", unaryApp symQPrim),
    ("int?", unaryApp intQPrim),
    ("char?", unaryApp charQPrim),
    ("bool?", unaryApp boolQPrim),
    ("sym->string", unaryApp symToStrPrim),
    ("string->sym", unaryApp strToSymPrim),
    -- LLVM, JIT & Partial Evaluation
    ("llvm-ir!", unaryIO llvmIrPrim),
    ("jit-tier!", unaryIO jitTierPrim),
    ("peval!", unaryIO pevalPrim)
  ]

primEnv :: IO Env
primEnv = do
  frame <- newIORef $ mkTable [(symId (intern name), val) | (name, val) <- primitives]
  pure $ EnvRoot frame
