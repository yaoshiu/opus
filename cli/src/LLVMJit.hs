{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedSums #-}

module LLVMJit
  ( llvmJitPrimitives,
    enableAutoTier2JIT,
  )
where

import Control.Exception (SomeException, catch)
import Control.Monad (unless)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadIO (..))
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.IORef (writeIORef)
import Data.Int (Int64)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word64)
import Eval (countLen, evalCN, evalFast, inspectFunctionIR, registerTier2Compiler)
import Foreign (FunPtr, Ptr, alloca, peek)
import Foreign.Marshal.Array (withArray)
import Numeric (showHex)
import SExpr
  ( CExpr,
    CacheEntry (..),
    CompiledOp (..),
    Eval (..),
    EvalError (..),
    Op (..),
    SExpr (..),
    strToSExpr,
  )
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.Exit (ExitCode (..))
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.DynamicLinker (RTLDFlags (..), dlopen, dlsym)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)

type Native1 = Int64 -> Ptr Int64 -> IO Int64

type Native2 = Int64 -> Int64 -> Ptr Int64 -> IO Int64

type Native3 = Int64 -> Int64 -> Int64 -> Ptr Int64 -> IO Int64

type NativeN = Ptr Int64 -> Ptr Int64 -> IO Int64

foreign import ccall "dynamic"
  mkNative1 :: FunPtr Native1 -> Native1

foreign import ccall "dynamic"
  mkNative2 :: FunPtr Native2 -> Native2

foreign import ccall "dynamic"
  mkNative3 :: FunPtr Native3 -> Native3

foreign import ccall "dynamic"
  mkNativeN :: FunPtr NativeN -> NativeN

fnv1a64 :: BS.ByteString -> Word64
fnv1a64 = BS.foldl' (\h b -> (h `xor` fromIntegral b) * 1099511628211) 14695981039346656037

cacheDir :: FilePath
cacheDir = "/tmp/opus_llvm_cache"

compileIRToSo :: Text -> IO (Either Text FilePath)
compileIRToSo ir = do
  createDirectoryIfMissing True cacheDir
  let irBytes = TE.encodeUtf8 ir
      h = showHex (fnv1a64 irBytes) ""
      soPath = cacheDir ++ "/opus_" ++ h ++ ".so"
  exists <- doesFileExist soPath
  if exists
    then pure (Right soPath)
    else do
      pid <- getProcessID
      let tmpPath = soPath ++ "." ++ show pid ++ ".tmp.so"
      (ec, _out, err) <-
        readProcessWithExitCode
          "clang"
          ["-O3", "-shared", "-fPIC", "-x", "ir", "-", "-o", tmpPath]
          (T.unpack ir)
      case ec of
        ExitSuccess -> do
          already <- doesFileExist soPath
          unless already $ renameFile tmpPath soPath
          pure (Right soPath)
        ExitFailure _ ->
          pure $ Left $ "clang -O3 failed:\n" <> T.pack err

extractInt64s :: [SExpr] -> Maybe [Int64]
extractInt64s [] = Just []
extractInt64s (SInt n : rest) = (fromIntegral n :) <$> extractInt64s rest
extractInt64s _ = Nothing

loadCompiledOp :: Int -> CExpr -> FilePath -> IO CompiledOp
loadCompiledOp arity cexpr soPath = do
  dl <- dlopen soPath [RTLD_NOW]
  case arity of
    1 -> do
      fptr <- dlsym dl "opus_entry"
      let !f = mkNative1 fptr
          wrapped :: SExpr -> (# SExpr | EvalError #)
          wrapped v0 = case v0 of
            SInt a0 ->
              case unsafePerformIO $ alloca $ \deoptPtr -> do
                res <- f (fromIntegral a0) deoptPtr
                deopt <- peek deoptPtr
                pure $ if deopt == 0 then Just res else Nothing of
                Just res -> (# SInt (fromIntegral res) | #)
                Nothing -> evalCN cexpr [v0]
            _ -> evalCN cexpr [v0]
      pure (COp1 wrapped)
    2 -> do
      fptr <- dlsym dl "opus_entry"
      let !f = mkNative2 fptr
          wrapped :: SExpr -> SExpr -> (# SExpr | EvalError #)
          wrapped v0 v1 = case (v0, v1) of
            (SInt a0, SInt a1) ->
              case unsafePerformIO $ alloca $ \deoptPtr -> do
                res <- f (fromIntegral a0) (fromIntegral a1) deoptPtr
                deopt <- peek deoptPtr
                pure $ if deopt == 0 then Just res else Nothing of
                Just res -> (# SInt (fromIntegral res) | #)
                Nothing -> evalCN cexpr [v0, v1]
            _ -> evalCN cexpr [v0, v1]
      pure (COp2 wrapped)
    3 -> do
      fptr <- dlsym dl "opus_entry"
      let !f = mkNative3 fptr
          wrapped :: SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #)
          wrapped v0 v1 v2 = case (v0, v1, v2) of
            (SInt a0, SInt a1, SInt a2) ->
              case unsafePerformIO $ alloca $ \deoptPtr -> do
                res <- f (fromIntegral a0) (fromIntegral a1) (fromIntegral a2) deoptPtr
                deopt <- peek deoptPtr
                pure $ if deopt == 0 then Just res else Nothing of
                Just res -> (# SInt (fromIntegral res) | #)
                Nothing -> evalCN cexpr [v0, v1, v2]
            _ -> evalCN cexpr [v0, v1, v2]
      pure (COp3 wrapped)
    _ -> do
      fptr <- dlsym dl "opus_entry"
      let !f = mkNativeN fptr
          wrapped :: [SExpr] -> (# SExpr | EvalError #)
          wrapped vals = case extractInt64s vals of
            Just ints ->
              case unsafePerformIO $ withArray ints $ \argsPtr ->
                alloca $ \deoptPtr -> do
                  res <- f argsPtr deoptPtr
                  deopt <- peek deoptPtr
                  pure $ if deopt == 0 then Just res else Nothing of
                Just res -> (# SInt (fromIntegral res) | #)
                Nothing -> evalCN cexpr vals
            Nothing -> evalCN cexpr vals
      pure (COpN wrapped)

-- | Background Tier 2 compiler hook called asynchronously by Eval.getCompiled
-- once a hot function crosses the invocation threshold.
compileTier2Async :: Int -> CExpr -> Text -> IO (Maybe CompiledOp)
compileTier2Async arity cexpr ir =
  ( do
      soRes <- compileIRToSo ir
      case soRes of
        Left _ -> pure Nothing
        Right soPath -> Just <$> loadCompiledOp arity cexpr soPath
  )
    `catch` (\(_ :: SomeException) -> pure Nothing)

enableAutoTier2JIT :: IO ()
enableAutoTier2JIT = registerTier2Compiler compileTier2Async

llvmCompilePrim :: SExpr -> Eval SExpr
llvmCompilePrim fn = do
  inspected <- liftIO $ inspectFunctionIR fn
  case inspected of
    Left err -> throwError err
    Right (arity, symDeps, cexpr, cacheRef, ir) -> do
      soRes <- liftIO $ compileIRToSo ir
      case soRes of
        Left msg -> throwError $ RuntimeError msg
        Right soPath -> liftIO $ do
          compiled <- loadCompiledOp arity cexpr soPath
          writeIORef cacheRef (Just (CacheEntry symDeps [] (Just compiled) 2 Nothing))
          pure fn

llvmAsmPrim :: SExpr -> Eval SExpr
llvmAsmPrim fn = do
  inspected <- liftIO $ inspectFunctionIR fn
  case inspected of
    Left err -> throwError err
    Right (_, _, _, _, ir) -> do
      (ec, out, err) <-
        liftIO $
          readProcessWithExitCode
            "clang"
            ["-O3", "-S", "-x", "ir", "-", "-o", "-"]
            (T.unpack ir)
      case ec of
        ExitSuccess -> pure $ strToSExpr out
        ExitFailure _ -> throwError $ RuntimeError $ "clang -S failed:\n" <> T.pack err

unaryApp :: (SExpr -> Eval SExpr) -> SExpr
unaryApp op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SPair a SNil -> evalFast a env $ \a' -> unEval (op a') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 1 n
    Left err -> pure $ Left err

llvmJitPrimitives :: [(Text, SExpr)]
llvmJitPrimitives =
  [ ("llvm-compile!", unaryApp llvmCompilePrim),
    ("llvm-asm!", unaryApp llvmAsmPrim)
  ]
