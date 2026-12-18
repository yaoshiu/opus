{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module FFIPrim (ffiPrimitives) where

import Control.Exception (SomeException, catch)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadIO (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import qualified Data.IntMap.Strict as IntMap
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)
import Eval (countLen, eval, evalFast)
import Foreign (FunPtr, Ptr, WordPtr (..), alloca, castFunPtrToPtr, nullPtr, peek, ptrToWordPtr, wordPtrToPtr)
import Foreign.C.String (peekCString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (withArray)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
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
import Text.Read (readMaybe)

-- C bridge to system libffi (cli/cbits/opus_ffi.c)

foreign import ccall unsafe "opus_ffi_prep"
  c_ffi_prep :: CInt -> Ptr CInt -> CInt -> IO (Ptr ())

foreign import ccall safe "opus_ffi_call"
  c_ffi_call :: Ptr () -> Ptr () -> Ptr Word64 -> Ptr Word64 -> IO ()

data FFIType = TVoid | TI32 | TI64 | TF64 | TStr | TPtr
  deriving (Eq)

ffiTag :: FFIType -> CInt
ffiTag TVoid = 0
ffiTag TI32 = 1
ffiTag TI64 = 2
ffiTag TF64 = 3
ffiTag TStr = 4
ffiTag TPtr = 4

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
parseType (SSym (Sym _ "i32")) = pure TI32
parseType (SSym (Sym _ "i64")) = pure TI64
parseType (SSym (Sym _ "f64")) = pure TF64
parseType (SSym (Sym _ "str")) = pure TStr
parseType (SSym (Sym _ "ptr")) = pure TPtr
parseType (SSym (Sym _ "void")) = pure TVoid
parseType x = throwError $ TypeError $ "unknown FFI type: " <> renderVal True x

-- Parse signature list like (str -> i64), (i64 f64 -> f64), (-> i64)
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

-- Marshal arbitrary-length argument list into [Word64] (IEEE-754 bits for f64, scoped CStrings for str)
withMarshaledArgs :: [(FFIType, SExpr)] -> ([Word64] -> IO a) -> Eval a
withMarshaledArgs [] k = liftIOCatch (k [])
withMarshaledArgs ((TI32, SInt n) : rest) k =
  withMarshaledArgs rest (\ws -> k (fromIntegral (fromIntegral n :: Int64) : ws))
withMarshaledArgs ((TI32, SNum n) : rest) k =
  withMarshaledArgs rest (\ws -> k (fromIntegral (fromInteger n :: Int64) : ws))
withMarshaledArgs ((TI32, v) : _) _ =
  throwError $ TypeError $ "FFI i32 expects an int, got " <> renderVal True v
withMarshaledArgs ((TI64, SInt n) : rest) k =
  withMarshaledArgs rest (\ws -> k (fromIntegral (fromIntegral n :: Int64) : ws))
withMarshaledArgs ((TI64, SNum n) : rest) k =
  withMarshaledArgs rest (\ws -> k (fromIntegral (fromInteger n :: Int64) : ws))
withMarshaledArgs ((TI64, v) : _) _ =
  throwError $ TypeError $ "FFI i64 expects an int, got " <> renderVal True v
withMarshaledArgs ((TF64, SInt n) : rest) k =
  withMarshaledArgs rest (\ws -> k (castDoubleToWord64 (fromIntegral n) : ws))
withMarshaledArgs ((TF64, SNum n) : rest) k =
  withMarshaledArgs rest (\ws -> k (castDoubleToWord64 (fromInteger n) : ws))
withMarshaledArgs ((TF64, v) : rest) k = case asString v of
  Just s -> case readMaybe s :: Maybe Double of
    Just d -> withMarshaledArgs rest (\ws -> k (castDoubleToWord64 d : ws))
    Nothing -> throwError $ TypeError $ "FFI f64 could not parse float string: " <> T.pack s
  Nothing -> throwError $ TypeError $ "FFI f64 expects a number or float string, got " <> renderVal True v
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
unmarshalRet TI32 w = pure $ SInt (fromIntegral (fromIntegral w :: Int64))
unmarshalRet TI64 w = pure $ SInt (fromIntegral (fromIntegral w :: Int64))
unmarshalRet TF64 w = pure $ strToSExpr (show (castWord64ToDouble w))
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

ffiTryOpenPrim :: SExpr -> Eval SExpr
ffiTryOpenPrim pathExpr = do
  path <- expectStr "ffi-try-open!" pathExpr
  mDl <- liftIO $ (Just <$> dlopen path [RTLD_NOW]) `catch` (\(_ :: SomeException) -> pure Nothing)
  case mDl of
    Nothing -> pure (SBool False)
    Just dl -> do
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
  fptr <- liftIOCatch (dlsym dl symName :: IO (FunPtr ()))
  sigPtr <- liftIOCatch $ withArray (map ffiTag argTys) $ \argTagPtr ->
    c_ffi_prep (fromIntegral expected) argTagPtr (ffiTag retTy)
  if sigPtr == nullPtr
    then throwError $ RuntimeError "libffi ffi_prep_cif failed"
    else do
      let fnRaw = castFunPtrToPtr fptr
      pure $ SOp $ OpIO $ \args -> do
        vals <- evalArgList args
        if length vals /= expected
          then throwError $ ArityError expected (length vals)
          else withMarshaledArgs (zip argTys vals) $ \ws ->
            withArray ws $ \argsPtr ->
              alloca $ \retPtr -> do
                c_ffi_call sigPtr fnRaw argsPtr retPtr
                raw <- peek retPtr
                unmarshalRet retTy raw

unaryApp :: (SExpr -> Eval SExpr) -> SExpr
unaryApp op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SPair a SNil -> evalFast a env $ \a' -> unEval (op a') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 1 n
    Left err -> pure $ Left err

ternaryApp :: (SExpr -> SExpr -> SExpr -> Eval SExpr) -> SExpr
ternaryApp op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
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
    ("ffi-try-open!", unaryApp ffiTryOpenPrim),
    ("ffi-sym!", ternaryApp ffiSymPrim),
    ("ffi-close!", unaryApp ffiClosePrim)
  ]
