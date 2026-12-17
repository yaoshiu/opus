{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO (..))
import Data.List (isPrefixOf, nub)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import FFIPrim (ffiPrimitives)
import LLVMJit (enableAutoTier2JIT, llvmJitPrimitives)
import Opus (OpusResult (..), initialEnvWith, pevalSource, runLine)
import OsPrim (osPrimitives)
import SExpr (Env, envSymbols, renderVal)
import System.Console.Haskeline (CompletionFunc, completeWord, defaultSettings, getInputLine, runInputT, setComplete, simpleCompletion)
import System.Directory (doesFileExist, removeFile)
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

parseBuildArgs :: [String] -> Either String (FilePath, FilePath, Bool)
parseBuildArgs [] = Left "Usage: opus build <input.op> [-o <output>] [--keep-temps]"
parseBuildArgs (inPath : rest) = go rest (defaultOut inPath) False
  where
    defaultOut p =
      let tp = T.pack p
       in if ".opi" `T.isSuffixOf` tp
            then T.unpack (T.dropEnd 4 tp)
            else
              if ".op" `T.isSuffixOf` tp
                then T.unpack (T.dropEnd 3 tp)
                else p ++ ".out"
    go [] out keep = Right (inPath, out, keep)
    go ("-o" : o : xs) _ keep = go xs o keep
    go ("--keep-temps" : xs) out _ = go xs out True
    go (bad : _) _ _ = Left ("Unknown build flag: " ++ bad)

runBuild :: [String] -> IO ()
runBuild buildArgs =
  case parseBuildArgs buildArgs of
    Left msg -> do
      putStrLn msg
      exitFailure
    Right (inPath, outBin, keepTemps) -> do
      -- Pass 1: Tag-based partial evaluation (eliminates static $vau, folds pure code)
      peEnv <- initialEnvWith (osPrimitives [] ++ llvmJitPrimitives ++ ffiPrimitives)
      src <- TIO.readFile inPath
      peRes <- pevalSource peEnv inPath src
      case peRes of
        Left err -> do
          TIO.putStrLn err
          exitFailure
        Right loweredSrc -> do
          let pePath = outBin ++ ".peval.op"
              cPath = outBin ++ ".c"
          TIO.writeFile pePath loweredSrc
          -- Pass 2: Run self-hosted opusc.op AOT compiler -> C11 + Boehm GC + GMP -> Native ELF
          compEnv <- initialEnvWith (osPrimitives [pePath, outBin] ++ llvmJitPrimitives ++ ffiPrimitives)
          compilerSrc <- TIO.readFile "bootstrap/opusc.op"
          compRes <- runLine compEnv "bootstrap/opusc.op" compilerSrc
          unless keepTemps $ do
            peExists <- doesFileExist pePath
            whenExist peExists (removeFile pePath)
            cExists <- doesFileExist cPath
            whenExist cExists (removeFile cPath)
          case compRes of
            Incomplete -> do
              putStrLn "unexpected eof in bootstrap/opusc.op"
              exitFailure
            Error err -> do
              TIO.putStrLn err
              exitFailure
            Success {} -> pure ()
  where
    whenExist True act = act
    whenExist False _ = pure ()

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
    ("build" : buildArgs) ->
      runBuild buildArgs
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
