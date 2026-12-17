{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module FFIPrim (ffiPrimitives) where

import Control.Exception (SomeException, catch)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadIO (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import Eval (countLen, eval, evalFast)
import Foreign (FunPtr, Ptr, WordPtr (..), castFunPtr, nullPtr, ptrToWordPtr, wordPtrToPtr)
import Foreign.C.String (peekCString, withCString)
import SExpr
  ( Eval (..),
    EvalError (..),
    Op (..),
    SExpr (..),
    Sym (..),
    asString,
    intern,
    renderVal,
    strToSExpr,
  )
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.DynamicLinker (DL, RTLDFlags (..), dlclose, dlopen, dlsym)

-- On x86_64 SysV ABI, i64 / CString / Ptr all pass in 64-bit GP registers
-- (rdi, rsi, rdx, rcx -> rax), so 5 dynamic wrappers cover all 0..4-arg combos!

type CCall0 = IO Word64

type CCall1 = Word64 -> IO Word64

type CCall2 = Word64 -> Word64 -> IO Word64

type CCall3 = Word64 -> Word64 -> Word64 -> IO Word64

type CCall4 = Word64 -> Word64 -> Word64 -> Word64 -> IO Word64

foreign import ccall "dynamic" mkCCall0 :: FunPtr CCall0 -> CCall0

foreign import ccall "dynamic" mkCCall1 :: FunPtr CCall1 -> CCall1

foreign import ccall "dynamic" mkCCall2 :: FunPtr CCall2 -> CCall2

foreign import ccall "dynamic" mkCCall3 :: FunPtr CCall3 -> CCall3

foreign import ccall "dynamic" mkCCall4 :: FunPtr CCall4 -> CCall4

data FFIType = TI64 | TStr | TPtr | TVoid
  deriving (Eq)

ffiLibTable :: IORef (Int, IntMap.IntMap DL)
ffiLibTable = unsafePerformIO $ newIORef (1, IntMap.empty)
{-# NOINLINE ffiLibTable #-}

ffiLibTag :: Sym
ffiLibTag = intern "ffi-lib"

ffiPtrTag :: Sym
ffiPtrTag = intern "ffi-ptr"

mkLibExpr :: Int -> SExpr
mkLibExpr lid = SPair (SSym ffiLibTag) (SInt lid)

mkPtrExpr :: Ptr () -> SExpr
mkPtrExpr p = SPair (SSym ffiPtrTag) (SInt (fromIntegral (ptrToWordPtr p)))

expectLib :: Text -> SExpr -> Eval (Int, DL)
expectLib _ (SPair (SSym s) (SInt lid)) | s == ffiLibTag = do
  (_, m) <- liftIO $ readIORef ffiLibTable
  case IntMap.lookup lid m of
    Just dl -> pure (lid, dl)
    Nothing -> throwError $ RuntimeError "ffi library handle already closed"
expectLib fnName v = throwError $ TypeError $ fnName <> " expects an ffi-lib handle, got " <> renderVal True v

expectStr :: Text -> SExpr -> Eval String
expectStr fnName v = case asString v of
  Just s -> pure s
  Nothing -> throwError $ TypeError $ fnName <> " expects a string, got " <> renderVal True v

liftIOCatch :: IO a -> Eval a
liftIOCatch act = do
  res <- liftIO $ (Right <$> act) `catch` (\(e :: SomeException) -> pure $ Left $ RuntimeError (T.pack (show e)))
  case res of
    Left err -> throwError err
    Right v -> pure v

parseType :: SExpr -> Eval FFIType
parseType (SSym (Sym _ "i64")) = pure TI64
parseType (SSym (Sym _ "str")) = pure TStr
parseType (SSym (Sym _ "ptr")) = pure TPtr
parseType (SSym (Sym _ "void")) = pure TVoid
parseType x = throwError $ TypeError $ "unknown FFI type: " <> renderVal True x

-- Parse signature list like (str -> i64), (i64 i64 -> i64), (-> i64)
parseSig :: SExpr -> Eval ([FFIType], FFIType)
parseSig = go []
  where
    go acc (SPair (SSym (Sym _ "->")) (SPair retExpr SNil)) = do
      retTy <- parseType retExpr
      pure (reverse acc, retTy)
    go acc (SPair argExpr rest) = do
      t <- parseType argExpr
      if t == TVoid
        then throwError $ TypeError "FFI argument type cannot be void"
        else go (t : acc) rest
    go _ _ = throwError $ TypeError "FFI signature must be (argTypes... -> retType)"

-- Marshal a list of (FFIType, SExpr) into [Word64] with CString lifetimes scoped around the call
withMarshaledArgs :: [(FFIType, SExpr)] -> ([Word64] -> IO a) -> Eval a
withMarshaledArgs [] k = liftIOCatch (k [])
withMarshaledArgs ((TI64, SInt n) : rest) k =
  withMarshaledArgs rest (\ws -> k (fromIntegral (fromIntegral n :: Int64) : ws))
withMarshaledArgs ((TI64, SNum n) : rest) k =
  withMarshaledArgs rest (\ws -> k (fromIntegral (fromInteger n :: Int64) : ws))
withMarshaledArgs ((TI64, v) : _) _ =
  throwError $ TypeError $ "FFI i64 expects an int, got " <> renderVal True v
withMarshaledArgs ((TPtr, SPair (SSym s) (SInt addr)) : rest) k | s == ffiPtrTag =
  withMarshaledArgs rest (\ws -> k (fromIntegral addr : ws))
withMarshaledArgs ((TPtr, SBool False) : rest) k =
  withMarshaledArgs rest (\ws -> k (0 : ws))
withMarshaledArgs ((TPtr, SNil) : rest) k =
  withMarshaledArgs rest (\ws -> k (0 : ws))
withMarshaledArgs ((TPtr, v) : _) _ =
  throwError $ TypeError $ "FFI ptr expects an ffi-ptr or false, got " <> renderVal True v
withMarshaledArgs ((TStr, v) : rest) k = do
  s <- expectStr "FFI str" v
  withMarshaledArgs rest $ \ws ->
    withCString s $ \cstr ->
      let w = fromIntegral (ptrToWordPtr cstr)
       in k (w : ws)
withMarshaledArgs ((TVoid, _) : _) _ =
  throwError $ TypeError "FFI argument type cannot be void"

unmarshalRet :: FFIType -> Word64 -> IO SExpr
unmarshalRet TVoid _ = pure SNil
unmarshalRet TI64 w = pure $ SInt (fromIntegral (fromIntegral w :: Int64))
unmarshalRet TPtr w
  | w == 0 = pure (mkPtrExpr nullPtr)
  | otherwise = pure $ mkPtrExpr (wordPtrToPtr (WordPtr (fromIntegral w)))
unmarshalRet TStr w
  | w == 0 = pure (SBool False)
  | otherwise = do
      let cstr = wordPtrToPtr (WordPtr (fromIntegral w))
      strToSExpr <$> peekCString cstr

evalArgList :: SExpr -> Eval [SExpr]
evalArgList SNil = pure []
evalArgList (SPair h t) = (:) <$> eval h <*> evalArgList t
evalArgList _ = throwError $ TypeError "improper list"

ffiOpenPrim :: SExpr -> Eval SExpr
ffiOpenPrim pathExpr = do
  path <- expectStr "ffi-open!" pathExpr
  dl <- liftIOCatch $ dlopen path [RTLD_NOW]
  lid <- liftIO $ atomicModifyIORef' ffiLibTable $ \(nextId, m) ->
    ((nextId + 1, IntMap.insert nextId dl m), nextId)
  pure (mkLibExpr lid)

ffiClosePrim :: SExpr -> Eval SExpr
ffiClosePrim libExpr = do
  (lid, dl) <- expectLib "ffi-close!" libExpr
  liftIOCatch $ dlclose dl
  liftIO $ atomicModifyIORef' ffiLibTable $ \(nextId, m) ->
    ((nextId, IntMap.delete lid m), ())
  pure SNil

ffiSymPrim :: SExpr -> SExpr -> SExpr -> Eval SExpr
ffiSymPrim libExpr nameExpr sigExpr = do
  (_, dl) <- expectLib "ffi-sym!" libExpr
  symName <- expectStr "ffi-sym!" nameExpr
  (argTys, retTy) <- parseSig sigExpr
  let expected = length argTys
  if expected > 4
    then throwError $ RuntimeError "ffi-sym! currently supports 0..4 arguments"
    else do
      fptr <- liftIOCatch $ dlsym dl symName
      let invoke :: [Word64] -> IO Word64
          invoke [] = mkCCall0 (castFunPtr fptr)
          invoke [a] = mkCCall1 (castFunPtr fptr) a
          invoke [a, b] = mkCCall2 (castFunPtr fptr) a b
          invoke [a, b, c] = mkCCall3 (castFunPtr fptr) a b c
          invoke [a, b, c, d] = mkCCall4 (castFunPtr fptr) a b c d
          invoke _ = pure 0
      pure $ SOp $ Op $ \args -> do
        vals <- evalArgList args
        if length vals /= expected
          then throwError $ ArityError expected (length vals)
          else withMarshaledArgs (zip argTys vals) $ \ws -> do
            raw <- invoke ws
            unmarshalRet retTy raw

unaryApp :: (SExpr -> Eval SExpr) -> SExpr
unaryApp op = SOp $ Op $ \args -> Eval $ \env k -> case args of
  SPair a SNil -> evalFast a env $ \a' -> unEval (op a') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 1 n
    Left err -> pure $ Left err

ternaryApp :: (SExpr -> SExpr -> SExpr -> Eval SExpr) -> SExpr
ternaryApp op = SOp $ Op $ \args -> Eval $ \env k -> case args of
  SPair a (SPair b (SPair c SNil)) ->
    evalFast a env $ \a' ->
      evalFast b env $ \b' ->
        evalFast c env $ \c' ->
          unEval (op a' b' c') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 3 n
    Left err -> pure $ Left err

ffiPrimitives :: [(Text, SExpr)]
ffiPrimitives =
  [ ("ffi-open!", unaryApp ffiOpenPrim),
    ("ffi-sym!", ternaryApp ffiSymPrim),
    ("ffi-close!", unaryApp ffiClosePrim)
  ]
