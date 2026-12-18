{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module OsPrim (osPrimitives) where

import Control.Concurrent (threadWaitRead, threadWaitWrite)
import Control.Exception (SomeException, catch)
import Control.Monad (when)
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadIO (..))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import Data.Bits (xor)
import Data.Word (Word16, Word32, Word64, Word8)
import Eval (countLen, evalFast)
import Foreign (Ptr, alloca, allocaBytes, nullPtr, plusPtr, poke, pokeByteOff)
import Foreign.C.Error (eAGAIN, eINPROGRESS, eINTR, eWOULDBLOCK, errnoToIOError, getErrno)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..), CUInt (..), CUShort (..))
import Numeric (showHex)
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
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, isEOF, stdout)
import System.Posix.IO (FdOption (..), closeFd, setFdOption)
import System.Posix.Types (CSsize (..), Fd (..))
import System.Process (readCreateProcessWithExitCode, shell)

-- POSIX non-blocking socket FFI (integrated with GHC epoll IO manager)

foreign import ccall unsafe "socket"
  c_socket :: CInt -> CInt -> CInt -> IO CInt

foreign import ccall unsafe "setsockopt"
  c_setsockopt :: CInt -> CInt -> CInt -> Ptr CInt -> CUInt -> IO CInt

foreign import ccall unsafe "bind"
  c_bind :: CInt -> Ptr Word8 -> CUInt -> IO CInt

foreign import ccall unsafe "listen"
  c_listen :: CInt -> CInt -> IO CInt

foreign import ccall unsafe "accept"
  c_accept :: CInt -> Ptr Word8 -> Ptr CUInt -> IO CInt

foreign import ccall unsafe "connect"
  c_connect :: CInt -> Ptr Word8 -> CUInt -> IO CInt

foreign import ccall unsafe "recv"
  c_recv :: CInt -> Ptr Word8 -> CSize -> CInt -> IO CSsize

foreign import ccall unsafe "send"
  c_send :: CInt -> Ptr Word8 -> CSize -> CInt -> IO CSsize

foreign import ccall unsafe "htons"
  c_htons :: CUShort -> IO CUShort

foreign import ccall unsafe "inet_addr"
  c_inet_addr :: CString -> IO Word32

afInet :: CInt
afInet = 2

sockStream :: CInt
sockStream = 1

solSocket :: CInt
solSocket = 1

soReuseAddr :: CInt
soReuseAddr = 2

withSockAddrIn :: String -> Int -> (Ptr Word8 -> CUInt -> IO a) -> IO a
withSockAddrIn host port action =
  allocaBytes 16 $ \ptr -> do
    -- Zero all 16 bytes
    pokeByteOff ptr 0 (0 :: Word32)
    pokeByteOff ptr 4 (0 :: Word32)
    pokeByteOff ptr 8 (0 :: Word32)
    pokeByteOff ptr 12 (0 :: Word32)
    -- sin_family (Word16)
    pokeByteOff ptr 0 (fromIntegral afInet :: Word16)
    -- sin_port (network byte order)
    netPort <- c_htons (fromIntegral port)
    pokeByteOff ptr 2 netPort
    -- sin_addr
    addr <-
      if host == "" || host == "0.0.0.0"
        then pure (0 :: Word32)
        else withCString host c_inet_addr
    pokeByteOff ptr 4 addr
    action ptr 16

throwErrno :: String -> IO a
throwErrno loc = do
  err <- getErrno
  ioError $ errnoToIOError loc err Nothing Nothing

tcpListenIO :: String -> Int -> IO Fd
tcpListenIO host port = do
  fd <- c_socket afInet sockStream 0
  when (fd < 0) $ throwErrno "tcp-listen!/socket"
  setFdOption (Fd fd) NonBlockingRead True
  alloca $ \optPtr -> do
    poke optPtr (1 :: CInt)
    rc <- c_setsockopt fd solSocket soReuseAddr optPtr 4
    when (rc < 0) $ do
      closeFd (Fd fd)
      throwErrno "tcp-listen!/setsockopt"
  rcBind <- withSockAddrIn host port $ \sa len -> c_bind fd sa len
  when (rcBind < 0) $ do
    closeFd (Fd fd)
    throwErrno "tcp-listen!/bind"
  rcListen <- c_listen fd 1024
  when (rcListen < 0) $ do
    closeFd (Fd fd)
    throwErrno "tcp-listen!/listen"
  pure (Fd fd)

tcpAcceptIO :: Fd -> IO Fd
tcpAcceptIO listenFd@(Fd lfd) = loop
  where
    loop = do
      cfd <- c_accept lfd nullPtr nullPtr
      if cfd >= 0
        then do
          setFdOption (Fd cfd) NonBlockingRead True
          pure (Fd cfd)
        else do
          err <- getErrno
          if err == eAGAIN || err == eWOULDBLOCK || err == eINTR
            then do
              threadWaitRead listenFd
              loop
            else throwErrno "tcp-accept!"

tcpConnectIO :: String -> Int -> IO Fd
tcpConnectIO host port = do
  fd <- c_socket afInet sockStream 0
  when (fd < 0) $ throwErrno "tcp-connect!/socket"
  setFdOption (Fd fd) NonBlockingRead True
  rc <- withSockAddrIn host port $ \sa len -> c_connect fd sa len
  if rc == 0
    then pure (Fd fd)
    else do
      err <- getErrno
      if err == eINPROGRESS || err == eINTR
        then do
          threadWaitWrite (Fd fd)
          pure (Fd fd)
        else do
          closeFd (Fd fd)
          throwErrno "tcp-connect!"

tcpRecvIO :: Fd -> Int -> IO BS.ByteString
tcpRecvIO sockFd@(Fd fd) maxBytes =
  allocaBytes n $ \buf -> loop buf
  where
    n = max 1 maxBytes
    loop buf = do
      got <- c_recv fd buf (fromIntegral n) 0
      if got >= 0
        then BS.packCStringLen (castPtr' buf, fromIntegral got)
        else do
          err <- getErrno
          if err == eAGAIN || err == eWOULDBLOCK || err == eINTR
            then do
              threadWaitRead sockFd
              loop buf
            else throwErrno "tcp-recv!"
    castPtr' :: Ptr Word8 -> CString
    castPtr' = (`plusPtr` 0)

tcpSendIO :: Fd -> BS.ByteString -> IO Int
tcpSendIO sockFd@(Fd fd) bs =
  BSU.unsafeUseAsCStringLen bs $ \(cstr, totalLen) ->
    go (cstr `plusPtr` 0) 0 totalLen
  where
    go _ sent total | sent >= total = pure total
    go ptr sent total = do
      wrote <- c_send fd (ptr `plusPtr` sent) (fromIntegral (total - sent)) 0
      if wrote >= 0
        then go ptr (sent + fromIntegral wrote) total
        else do
          err <- getErrno
          if err == eAGAIN || err == eWOULDBLOCK || err == eINTR
            then do
              threadWaitWrite sockFd
              go ptr sent total
            else throwErrno "tcp-send!"

-- Helpers for building Opus primitives

nullaryApp :: Eval SExpr -> SExpr
nullaryApp op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SNil -> unEval op env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 0 n
    Left err -> pure $ Left err

unaryApp :: (SExpr -> Eval SExpr) -> SExpr
unaryApp op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SPair a SNil -> evalFast a env $ \a' -> unEval (op a') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 1 n
    Left err -> pure $ Left err

binaryApp :: (SExpr -> SExpr -> Eval SExpr) -> SExpr
binaryApp op = SOp $ OpIO $ \args -> Eval $ \env k -> case args of
  SPair a (SPair b SNil) ->
    evalFast a env $ \a' ->
      evalFast b env $ \b' ->
        unEval (op a' b') env k
  _ -> case countLen 0 args of
    Right n -> pure $ Left $ ArityError 2 n
    Left err -> pure $ Left err

liftIOCatch :: IO SExpr -> Eval SExpr
liftIOCatch action = do
  res <- liftIO $ (Right <$> action) `catch` (\(e :: SomeException) -> pure $ Left $ RuntimeError (T.pack (show e)))
  case res of
    Left err -> throwError err
    Right v -> pure v

expectStr :: Text -> SExpr -> Eval String
expectStr fnName v = case asString v of
  Just s -> pure s
  Nothing -> throwError $ TypeError $ fnName <> " expects a string, got " <> renderVal True v

expectInt :: Text -> SExpr -> Eval Int
expectInt _ (SInt n) = pure n
expectInt _ (SNum n) = pure (fromInteger n)
expectInt fnName v = throwError $ TypeError $ fnName <> " expects an integer, got " <> renderVal True v

tcpTag :: Sym
tcpTag = intern "tcp-fd"

mkFdExpr :: Fd -> SExpr
mkFdExpr (Fd fd) = SPair (SSym tcpTag) (SInt (fromIntegral fd))

expectFd :: Text -> SExpr -> Eval Fd
expectFd _ (SPair (SSym s) (SInt fd)) | s == tcpTag = pure (Fd (fromIntegral fd))
expectFd fnName v = throwError $ TypeError $ fnName <> " expects a tcp socket, got " <> renderVal True v

-- Primitive implementations

readFilePrim :: SExpr -> Eval SExpr
readFilePrim pathExpr = do
  path <- expectStr "read-file!" pathExpr
  liftIOCatch $ strToSExpr . T.unpack <$> TIO.readFile path

writeFilePrim :: SExpr -> SExpr -> Eval SExpr
writeFilePrim pathExpr contentExpr = do
  path <- expectStr "write-file!" pathExpr
  content <- expectStr "write-file!" contentExpr
  liftIOCatch $ TIO.writeFile path (T.pack content) >> pure SNil

appendFilePrim :: SExpr -> SExpr -> Eval SExpr
appendFilePrim pathExpr contentExpr = do
  path <- expectStr "append-file!" pathExpr
  content <- expectStr "append-file!" contentExpr
  liftIOCatch $ TIO.appendFile path (T.pack content) >> pure SNil

fileExistsPrim :: SExpr -> Eval SExpr
fileExistsPrim pathExpr = do
  path <- expectStr "file-exists?!" pathExpr
  liftIOCatch $ SBool <$> doesFileExist path

listDirPrim :: SExpr -> Eval SExpr
listDirPrim pathExpr = do
  path <- expectStr "list-dir!" pathExpr
  liftIOCatch $ foldr (SPair . strToSExpr) SNil <$> listDirectory path

getenvPrim :: SExpr -> Eval SExpr
getenvPrim nameExpr = do
  name <- expectStr "getenv!" nameExpr
  mVal <- liftIO $ lookupEnv name
  pure $ case mVal of
    Just v -> strToSExpr v
    Nothing -> SBool False

execPrim :: SExpr -> Eval SExpr
execPrim cmdExpr = do
  cmd <- expectStr "exec!" cmdExpr
  liftIOCatch $ do
    (ec, out, err) <- readCreateProcessWithExitCode (shell cmd) ""
    let code = case ec of
          ExitSuccess -> 0
          ExitFailure c -> c
    pure $ SPair (SInt code) (SPair (strToSExpr out) (SPair (strToSExpr err) SNil))

exitPrim :: SExpr -> Eval SExpr
exitPrim codeExpr = do
  code <- expectInt "exit!" codeExpr
  liftIO $ exitWith (if code == 0 then ExitSuccess else ExitFailure code)

tcpListenPrim :: SExpr -> SExpr -> Eval SExpr
tcpListenPrim hostExpr portExpr = do
  host <- expectStr "tcp-listen!" hostExpr
  port <- expectInt "tcp-listen!" portExpr
  liftIOCatch $ mkFdExpr <$> tcpListenIO host port

tcpAcceptPrim :: SExpr -> Eval SExpr
tcpAcceptPrim listenerExpr = do
  lfd <- expectFd "tcp-accept!" listenerExpr
  liftIOCatch $ mkFdExpr <$> tcpAcceptIO lfd

tcpConnectPrim :: SExpr -> SExpr -> Eval SExpr
tcpConnectPrim hostExpr portExpr = do
  host <- expectStr "tcp-connect!" hostExpr
  port <- expectInt "tcp-connect!" portExpr
  liftIOCatch $ mkFdExpr <$> tcpConnectIO host port

tcpRecvPrim :: SExpr -> SExpr -> Eval SExpr
tcpRecvPrim sockExpr maxExpr = do
  fd <- expectFd "tcp-recv!" sockExpr
  maxBytes <- expectInt "tcp-recv!" maxExpr
  liftIOCatch $ do
    bs <- tcpRecvIO fd maxBytes
    pure $ strToSExpr $ T.unpack $ TE.decodeUtf8With TEE.lenientDecode bs

tcpSendPrim :: SExpr -> SExpr -> Eval SExpr
tcpSendPrim sockExpr strExpr = do
  fd <- expectFd "tcp-send!" sockExpr
  str <- expectStr "tcp-send!" strExpr
  liftIOCatch $ SInt <$> tcpSendIO fd (TE.encodeUtf8 (T.pack str))

tcpClosePrim :: SExpr -> Eval SExpr
tcpClosePrim sockExpr = do
  fd <- expectFd "tcp-close!" sockExpr
  liftIOCatch $ closeFd fd >> pure SNil

strHashPrim :: SExpr -> Eval SExpr
strHashPrim expr = do
  str <- expectStr "str-hash" expr
  let bytes = TE.encodeUtf8 (T.pack str)
      h :: Word64
      h = BS.foldl' (\acc b -> (acc `xor` fromIntegral b) * 1099511628211) 14695981039346656037 bytes
      hex = showHex h ""
      padded = replicate (16 - length hex) '0' ++ hex
  pure $ strToSExpr padded

mkdirPPrim :: SExpr -> Eval SExpr
mkdirPPrim pathExpr = do
  path <- expectStr "mkdir-p!" pathExpr
  liftIOCatch $ createDirectoryIfMissing True path >> pure SNil

removeFilePrim :: SExpr -> Eval SExpr
removeFilePrim pathExpr = do
  path <- expectStr "remove-file!" pathExpr
  liftIOCatch $ (removeFile path `catch` (\(_ :: SomeException) -> pure ())) >> pure SNil

readlinePrim :: SExpr -> Eval SExpr
readlinePrim promptExpr = do
  prompt <- expectStr "readline!" promptExpr
  liftIOCatch $ do
    putStr prompt
    hFlush stdout
    eof <- isEOF
    if eof
      then pure (SBool False)
      else strToSExpr <$> getLine

osPrimitives :: [String] -> [(Text, SExpr)]
osPrimitives scriptArgs =
  [ ("read-file!", unaryApp readFilePrim),
    ("write-file!", binaryApp writeFilePrim),
    ("append-file!", binaryApp appendFilePrim),
    ("file-exists?!", unaryApp fileExistsPrim),
    ("list-dir!", unaryApp listDirPrim),
    ("mkdir-p!", unaryApp mkdirPPrim),
    ("remove-file!", unaryApp removeFilePrim),
    ("str-hash", unaryApp strHashPrim),
    ("readline!", unaryApp readlinePrim),
    ("readline-history-add!", unaryApp $ \_ -> pure SNil),
    ("readline-history-load!", unaryApp $ \_ -> pure (SBool False)),
    ("readline-history-save!", unaryApp $ \_ -> pure (SBool False)),
    ("getenv!", unaryApp getenvPrim),
    ("cli-args!", nullaryApp $ pure $ foldr (SPair . strToSExpr) SNil scriptArgs),
    ("exec!", unaryApp execPrim),
    ("exit!", unaryApp exitPrim),
    ("tcp-listen!", binaryApp tcpListenPrim),
    ("tcp-accept!", unaryApp tcpAcceptPrim),
    ("tcp-connect!", binaryApp tcpConnectPrim),
    ("tcp-recv!", binaryApp tcpRecvPrim),
    ("tcp-send!", binaryApp tcpSendPrim),
    ("tcp-close!", unaryApp tcpClosePrim)
  ]
