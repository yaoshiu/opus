{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad.IO.Class (MonadIO (..))
import Data.List (isPrefixOf, nub)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import FFIPrim (ffiPrimitives)
import LLVMJit (enableAutoTier2JIT, llvmJitPrimitives)
import Opus (OpusResult (..), initialEnvWith, runLine)
import OsPrim (osPrimitives)
import SExpr (Env, envSymbols, renderVal)
import System.Console.Haskeline (CompletionFunc, completeWord, defaultSettings, getInputLine, runInputT, setComplete, simpleCompletion)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.Posix.Signals (Handler (Ignore), installHandler, sigPIPE)

allSymbols :: Env -> IO [String]
allSymbols env = map T.unpack <$> envSymbols env

completionFunc :: Env -> CompletionFunc IO
completionFunc env = completeWord Nothing " \t()\"[]" $ \str -> do
  symbols <- allSymbols env
  let matches = filter (str `isPrefixOf`) (nub symbols)
  return $ map simpleCompletion matches

repl :: Env -> IO ()
repl env = runInputT settings (loop "")
  where
    settings = setComplete (completionFunc env) defaultSettings
    loop acc = do
      let prompt = if null acc then "opus> " else "    | "
      minput <- getInputLine prompt
      case minput of
        Nothing -> pure ()
        Just "" -> loop ""
        Just input -> do
          let current = acc <> "\n" <> input
          res <- liftIO $ runLine env "<repl>" (T.pack current)
          case res of
            Incomplete -> loop current
            Success val -> do
              liftIO $ TIO.putStrLn $ renderVal True val
              loop ""
            Error err -> do
              liftIO $ TIO.putStrLn err
              loop ""

main :: IO ()
main = do
  _ <- installHandler sigPIPE Ignore Nothing
  enableAutoTier2JIT
  args <- getArgs
  case args of
    [] -> do
      env <- initialEnvWith (osPrimitives [] ++ llvmJitPrimitives ++ ffiPrimitives)
      putStrLn "Welcome to Opus!"
      repl env
    (filename : scriptArgs) -> do
      env <- initialEnvWith (osPrimitives scriptArgs ++ llvmJitPrimitives ++ ffiPrimitives)
      content <- TIO.readFile filename
      output <- runLine env filename content
      case output of
        Incomplete -> do
          TIO.putStrLn $ "unexpected eof in " <> T.pack filename
          exitFailure
        Error err -> do
          TIO.putStrLn err
          exitFailure
        Success {} -> pure ()
