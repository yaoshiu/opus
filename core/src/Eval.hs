{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

module Eval
  ( eval,
    eval',
    evalFast,
    runEval,
    apply,
    countLen,
    inspectFunctionIR,
    registerTier2Compiler,
    getFunctionTier,
    evalC1,
    evalC2,
    evalC3,
    evalCN,
    lookupEnvIO,
    tryMacroExpand,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (readMVar)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.Text (Text)
import LLVMCodegen (emitLLVMIR)
import GHC.Exts
  ( Int (..),
    Int#,
    RealWorld,
    State#,
    addIntC#,
    indexSmallArray#,
    mulIntMayOflo#,
    subIntC#,
    (*#),
    (<#),
    (==#),
    (>=#),
  )
import GHC.IO (IO (..), unIO)
import SExpr
  ( AppCache,
    BinOp (..),
    CExpr (..),
    CExprIO (..),
    CacheEntry (..),
    CompiledOp (..),
    Env (..),
    Eval (..),
    EvalError (..),
    EvalResult,
    Frame,
    FrameData (..),
    Op (..),
    PTree (..),
    ParamSpec (..),
    SExpr (..),
    Slot (..),
    Sym (..),
    addTraceFrame,
    bumpDefVersion,
    envFrame,
    frameInsert,
    frameLookup,
    getSymVersion,
    mkSym,
    renderVal,
    underscoreId,
  )
import System.IO.Unsafe (unsafePerformIO)

runEval :: Env -> Eval SExpr -> IO EvalResult
runEval env (Eval m) = m env (pure . Right)

{-# INLINE countLen #-}
countLen :: Int -> SExpr -> Either EvalError Int
countLen !acc SNil = Right acc
countLen !acc (SPair _ r) = countLen (acc + 1) r
countLen _ _ = Left $ TypeError "improper list"

{-# INLINE arityErr #-}
arityErr :: Int -> SExpr -> IO EvalResult
arityErr expected args = pure $ Left $ case countLen 0 args of
  Right n -> ArityError expected n
  Left err -> err

bindPTree :: PTree -> SExpr -> FrameData -> Either EvalError FrameData
bindPTree PWild _ !fd = Right fd
bindPTree (PSym sid) v !fd = Right (frameInsert sid v fd)
bindPTree PNil SNil !fd = Right fd
bindPTree PNil v !_ = Left $ TypeError $ "pattern mismatch: expected (), got " <> renderVal True v
bindPTree (PPair pl pr) (SPair vl vr) !fd =
  case bindPTree pl vl fd of
    Left err -> Left err
    Right fd' -> bindPTree pr vr fd'
bindPTree (PPair _ _) v !_ = Left $ TypeError $ "pattern mismatch: expected pair, got " <> renderVal True v

matchDefPattern :: SExpr -> SExpr -> Either EvalError [(Int, SExpr)]
matchDefPattern (SSym (Sym sid _)) val
  | sid == underscoreId = Right []
  | otherwise = Right [(sid, val)]
matchDefPattern SNil SNil = Right []
matchDefPattern SNil val = Left $ TypeError $ "pattern mismatch: expected (), got " <> renderVal True val
matchDefPattern (SPair pl pr) (SPair vl vr) = do
  ls <- matchDefPattern pl vl
  rs <- matchDefPattern pr vr
  Right (ls ++ rs)
matchDefPattern (SPair _ _) val = Left $ TypeError $ "pattern mismatch: expected pair, got " <> renderVal True val
matchDefPattern pat _ = Left $ TypeError $ renderVal True pat <> " not a valid pattern"

bindSpec :: ParamSpec -> SExpr -> Either EvalError FrameData
bindSpec (PExact ps expected) args = go ps args FEmpty 0
  where
    go [] SNil !fd !_ = Right fd
    go [] rest !_ !got = Left $ case countLen got rest of
      Right total -> ArityError expected total
      Left err -> err
    go (_ : _) SNil !_ !got = Left $ ArityError expected got
    go (p : ps') (SPair a as) !fd !got = case p of
      Nothing -> go ps' as fd (got + 1)
      Just sid -> go ps' as (frameInsert sid a fd) (got + 1)
    go _ _ !_ !_ = Left $ TypeError "improper list"
bindSpec (PVar ps fixed restParam) args = go ps args FEmpty 0
  where
    go [] rest !fd !_ = case restParam of
      Nothing -> Right fd
      Just sid -> Right $ frameInsert sid rest fd
    go (_ : _) SNil !_ !got = Left $ ArityError (fixed + 1) got
    go (p : ps') (SPair a as) !fd !got = case p of
      Nothing -> go ps' as fd (got + 1)
      Just sid -> go ps' as (frameInsert sid a fd) (got + 1)
    go _ _ !_ !_ = Left $ TypeError "improper list"
bindSpec (PTreeSpec pt) args = bindPTree pt args FEmpty

applyVau' :: Env -> ParamSpec -> Maybe Int -> SExpr -> SExpr -> Env -> (SExpr -> IO EvalResult) -> IO EvalResult
applyVau' staticParent spec Nothing expr args _ k =
  case bindSpec spec args of
    Left err -> pure (Left err)
    Right fd -> do
      localFrame <- newIORef fd
      eval' expr (EnvChild staticParent localFrame) k
applyVau' staticParent spec (Just envSid) expr args callerEnv k =
  case bindSpec spec args of
    Left err -> pure (Left err)
    Right fd -> do
      localFrame <- newIORef (frameInsert envSid (SOp (OpEnv callerEnv)) fd)
      eval' expr (EnvChild staticParent localFrame) k

type FastRes = (# SExpr | EvalError | (# #) #)

{-# INLINE addIntSafe #-}
addIntSafe :: Int -> Int -> SExpr
addIntSafe (I# a#) (I# b#) =
  case addIntC# a# b# of
    (# r#, 0# #) -> SInt (I# r#)
    _ -> SNum (toInteger (I# a#) + toInteger (I# b#))

{-# INLINE subIntSafe #-}
subIntSafe :: Int -> Int -> SExpr
subIntSafe (I# a#) (I# b#) =
  case subIntC# a# b# of
    (# r#, 0# #) -> SInt (I# r#)
    _ -> SNum (toInteger (I# a#) - toInteger (I# b#))

{-# INLINE mulIntSafe #-}
mulIntSafe :: Int -> Int -> SExpr
mulIntSafe (I# a#) (I# b#) =
  case mulIntMayOflo# a# b# of
    0# -> SInt (I# (a# *# b#))
    _ -> SNum (toInteger (I# a#) * toInteger (I# b#))

{-# INLINE divIntSafe #-}
divIntSafe :: Int -> Int -> SExpr
divIntSafe a b
  | a == minBound && b == (-1) = SNum (toInteger a `div` toInteger b)
  | otherwise = SInt (a `div` b)

{-# INLINE applyBinC #-}
applyBinC :: BinOp -> SExpr -> SExpr -> (# SExpr | EvalError #)
applyBinC BAdd (SInt l) (SInt r) = (# addIntSafe l r | #)
applyBinC BAdd (SNum l) (SNum r) = (# SNum (l + r) | #)
applyBinC BAdd (SInt l) (SNum r) = (# SNum (toInteger l + r) | #)
applyBinC BAdd (SNum l) (SInt r) = (# SNum (l + toInteger r) | #)
applyBinC BAdd (SFloat l) (SFloat r) = (# SFloat (l + r) | #)
applyBinC BAdd (SFloat l) (SInt r) = (# SFloat (l + fromIntegral r) | #)
applyBinC BAdd (SInt l) (SFloat r) = (# SFloat (fromIntegral l + r) | #)
applyBinC BAdd (SFloat l) (SNum r) = (# SFloat (l + fromInteger r) | #)
applyBinC BAdd (SNum l) (SFloat r) = (# SFloat (fromInteger l + r) | #)
applyBinC BSub (SInt l) (SInt r) = (# subIntSafe l r | #)
applyBinC BSub (SNum l) (SNum r) = (# SNum (l - r) | #)
applyBinC BSub (SInt l) (SNum r) = (# SNum (toInteger l - r) | #)
applyBinC BSub (SNum l) (SInt r) = (# SNum (l - toInteger r) | #)
applyBinC BSub (SFloat l) (SFloat r) = (# SFloat (l - r) | #)
applyBinC BSub (SFloat l) (SInt r) = (# SFloat (l - fromIntegral r) | #)
applyBinC BSub (SInt l) (SFloat r) = (# SFloat (fromIntegral l - r) | #)
applyBinC BSub (SFloat l) (SNum r) = (# SFloat (l - fromInteger r) | #)
applyBinC BSub (SNum l) (SFloat r) = (# SFloat (fromInteger l - r) | #)
applyBinC BMul (SInt l) (SInt r) = (# mulIntSafe l r | #)
applyBinC BMul (SNum l) (SNum r) = (# SNum (l * r) | #)
applyBinC BMul (SInt l) (SNum r) = (# SNum (toInteger l * r) | #)
applyBinC BMul (SNum l) (SInt r) = (# SNum (l * toInteger r) | #)
applyBinC BMul (SFloat l) (SFloat r) = (# SFloat (l * r) | #)
applyBinC BMul (SFloat l) (SInt r) = (# SFloat (l * fromIntegral r) | #)
applyBinC BMul (SInt l) (SFloat r) = (# SFloat (fromIntegral l * r) | #)
applyBinC BMul (SFloat l) (SNum r) = (# SFloat (l * fromInteger r) | #)
applyBinC BMul (SNum l) (SFloat r) = (# SFloat (fromInteger l * r) | #)
applyBinC BDiv (SInt l) (SInt r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# divIntSafe l r | #)
applyBinC BDiv (SNum l) (SNum r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SNum (l `div` r) | #)
applyBinC BDiv (SInt l) (SNum r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SNum (toInteger l `div` r) | #)
applyBinC BDiv (SNum l) (SInt r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SNum (l `div` toInteger r) | #)
applyBinC BDiv (SFloat l) (SFloat r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (l / r) | #)
applyBinC BDiv (SFloat l) (SInt r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (l / fromIntegral r) | #)
applyBinC BDiv (SInt l) (SFloat r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (fromIntegral l / r) | #)
applyBinC BDiv (SFloat l) (SNum r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (l / fromInteger r) | #)
applyBinC BDiv (SNum l) (SFloat r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (fromInteger l / r) | #)
applyBinC BCons a b = (# SPair a b | #)
applyBinC BEq (SInt (I# l#)) (SInt (I# r#)) = (# SBool (case l# ==# r# of 1# -> True; _ -> False) | #)
applyBinC BEq (SNum l) (SNum r) = (# SBool (l == r) | #)
applyBinC BEq (SFloat l) (SFloat r) = (# SBool (l == r) | #)
applyBinC BEq a b = (# SBool (a == b) | #)
applyBinC BLt (SInt (I# l#)) (SInt (I# r#)) = (# SBool (case l# <# r# of 1# -> True; _ -> False) | #)
applyBinC BLt (SNum l) (SNum r) = (# SBool (l < r) | #)
applyBinC BLt (SFloat l) (SFloat r) = (# SBool (l < r) | #)
applyBinC BLt a b = (# SBool (a < b) | #)
applyBinC _ _ _ = (# | TypeError "expect 2 numbers" #)

{-# INLINE applyBinDirect #-}
applyBinDirect :: BinOp -> SExpr -> SExpr -> FastRes
applyBinDirect b l r = case applyBinC b l r of
  (# res | #) -> (# res | | #)
  (# | err #) -> (# | err | #)

{-# INLINE eqSExprFast #-}
eqSExprFast :: SExpr -> SExpr -> Bool
eqSExprFast (SInt (I# l#)) (SInt (I# r#)) = case l# ==# r# of 1# -> True; _ -> False
eqSExprFast (SNum l) (SNum r) = l == r
eqSExprFast a b = a == b

{-# INLINE ltSExprFast #-}
ltSExprFast :: SExpr -> SExpr -> Bool
ltSExprFast (SInt (I# l#)) (SInt (I# r#)) = case l# <# r# of 1# -> True; _ -> False
ltSExprFast (SNum l) (SNum r) = l < r
ltSExprFast a b = a < b

lookupEnv# :: Int -> Env -> State# RealWorld -> (# State# RealWorld, (# (# #) | SExpr #) #)
lookupEnv# sid@(I# sid#) = go
  where
    go (EnvRoot frameRef) s =
      case unIO (readIORef frameRef) s of
        (# s', fd #) -> case fd of
          FEmpty -> (# s', (# (# #) | #) #)
          F1 k1 v1
            | sid == k1 -> (# s', (# | v1 #) #)
            | otherwise -> (# s', (# (# #) | #) #)
          F2 k1 v1 k2 v2
            | sid == k1 -> (# s', (# | v1 #) #)
            | sid == k2 -> (# s', (# | v2 #) #)
            | otherwise -> (# s', (# (# #) | #) #)
          F3 k1 v1 k2 v2 k3 v3
            | sid == k1 -> (# s', (# | v1 #) #)
            | sid == k2 -> (# s', (# | v2 #) #)
            | sid == k3 -> (# s', (# | v3 #) #)
            | otherwise -> (# s', (# (# #) | #) #)
          FTable arr m
            | 1# <- sid# >=# 0#,
              1# <- sid# <# 64# ->
                case indexSmallArray# arr sid# of
                  (# SVal v #) -> (# s', (# | v #) #)
                  (# SEmpty #) -> (# s', (# (# #) | #) #)
            | otherwise -> case IntMap.lookup sid m of
                Just v -> (# s', (# | v #) #)
                Nothing -> (# s', (# (# #) | #) #)
    go (EnvChild p frameRef) s =
      case unIO (readIORef frameRef) s of
        (# s', fd #) -> case fd of
          FEmpty -> go p s'
          F1 k1 v1
            | sid == k1 -> (# s', (# | v1 #) #)
            | otherwise -> go p s'
          F2 k1 v1 k2 v2
            | sid == k1 -> (# s', (# | v1 #) #)
            | sid == k2 -> (# s', (# | v2 #) #)
            | otherwise -> go p s'
          F3 k1 v1 k2 v2 k3 v3
            | sid == k1 -> (# s', (# | v1 #) #)
            | sid == k2 -> (# s', (# | v2 #) #)
            | sid == k3 -> (# s', (# | v3 #) #)
            | otherwise -> go p s'
          FTable arr m
            | 1# <- sid# >=# 0#,
              1# <- sid# <# 64# ->
                case indexSmallArray# arr sid# of
                  (# SVal v #) -> (# s', (# | v #) #)
                  (# SEmpty #) -> go p s'
            | otherwise -> case IntMap.lookup sid m of
                Just v -> (# s', (# | v #) #)
                Nothing -> go p s'

lookupEnvIO :: Int -> Env -> IO (Maybe SExpr)
lookupEnvIO sid env = IO $ \s ->
  case lookupEnv# sid env s of
    (# s', (# | v #) #) -> (# s', Just v #)
    (# s', (# (# #) | #) #) -> (# s', Nothing #)

lookupEnvFrame :: Int -> Env -> IO (Maybe Frame)
lookupEnvFrame !sid = go
  where
    go (EnvRoot frameRef) = do
      fd <- readIORef frameRef
      case frameLookup sid fd of
        Just _ -> pure (Just frameRef)
        Nothing -> pure Nothing
    go (EnvChild p frameRef) = do
      fd <- readIORef frameRef
      case frameLookup sid fd of
        Just _ -> pure (Just frameRef)
        Nothing -> go p

substLocal0 :: CExpr -> CExpr -> CExpr
substLocal0 arg = go
  where
    go CLocal0 = arg
    go (CIf c t f) = CIf (go c) (go t) (go f)
    go (CIfEq a b t f) = CIfEq (go a) (go b) (go t) (go f)
    go (CIfLt a b t f) = CIfLt (go a) (go b) (go t) (go f)
    go (CIfNull a t f) = CIfNull (go a) (go t) (go f)
    go (CBin b l r) = CBin b (go l) (go r)
    go (CAddInt e k) = CAddInt (go e) k
    go (CSubInt e k) = CSubInt (go e) k
    go (CCar e) = CCar (go e)
    go (CCdr e) = CCdr (go e)
    go e = e

usesLocal0Call :: CExpr -> Bool
usesLocal0Call (CCallLocal0_1 _) = True
usesLocal0Call (CCallLocal0_2 _ _) = True
usesLocal0Call (CLet _ v b) = usesLocal0Call v || usesLocal0Call b
usesLocal0Call (CIf c t f) = usesLocal0Call c || usesLocal0Call t || usesLocal0Call f
usesLocal0Call (CIfEq a b t f) = usesLocal0Call a || usesLocal0Call b || usesLocal0Call t || usesLocal0Call f
usesLocal0Call (CIfLt a b t f) = usesLocal0Call a || usesLocal0Call b || usesLocal0Call t || usesLocal0Call f
usesLocal0Call (CIfNull a t f) = usesLocal0Call a || usesLocal0Call t || usesLocal0Call f
usesLocal0Call (CBin _ l r) = usesLocal0Call l || usesLocal0Call r
usesLocal0Call (CAddInt e _) = usesLocal0Call e
usesLocal0Call (CSubInt e _) = usesLocal0Call e
usesLocal0Call (CCar e) = usesLocal0Call e
usesLocal0Call (CCdr e) = usesLocal0Call e
usesLocal0Call (CSelfCall1 a) = usesLocal0Call a
usesLocal0Call (CSelfCall2 a b) = usesLocal0Call a || usesLocal0Call b
usesLocal0Call (CSelfCall3 a b c) = usesLocal0Call a || usesLocal0Call b || usesLocal0Call c
usesLocal0Call (CSelfCallN as) = any usesLocal0Call as
usesLocal0Call (CSelfTail1 a) = usesLocal0Call a
usesLocal0Call (CSelfTail2 a b) = usesLocal0Call a || usesLocal0Call b
usesLocal0Call (CSelfTail3 a b c) = usesLocal0Call a || usesLocal0Call b || usesLocal0Call c
usesLocal0Call (CSelfTailN as) = any usesLocal0Call as
usesLocal0Call _ = False

hasLetOrLocal :: CExpr -> Bool
hasLetOrLocal (CLocal _) = True
hasLetOrLocal (CLet _ _ _) = True
hasLetOrLocal (CSelfCallN _) = True
hasLetOrLocal (CSelfTailN _) = True
hasLetOrLocal (CIf c t f) = hasLetOrLocal c || hasLetOrLocal t || hasLetOrLocal f
hasLetOrLocal (CIfEq a b t f) = hasLetOrLocal a || hasLetOrLocal b || hasLetOrLocal t || hasLetOrLocal f
hasLetOrLocal (CIfLt a b t f) = hasLetOrLocal a || hasLetOrLocal b || hasLetOrLocal t || hasLetOrLocal f
hasLetOrLocal (CIfNull a t f) = hasLetOrLocal a || hasLetOrLocal t || hasLetOrLocal f
hasLetOrLocal (CBin _ l r) = hasLetOrLocal l || hasLetOrLocal r
hasLetOrLocal (CAddInt e _) = hasLetOrLocal e
hasLetOrLocal (CSubInt e _) = hasLetOrLocal e
hasLetOrLocal (CCar e) = hasLetOrLocal e
hasLetOrLocal (CCdr e) = hasLetOrLocal e
hasLetOrLocal (CCallLocal0_1 a) = hasLetOrLocal a
hasLetOrLocal (CCallLocal0_2 a b) = hasLetOrLocal a || hasLetOrLocal b
hasLetOrLocal (CSelfCall1 a) = hasLetOrLocal a
hasLetOrLocal (CSelfCall2 a b) = hasLetOrLocal a || hasLetOrLocal b
hasLetOrLocal (CSelfCall3 a b c) = hasLetOrLocal a || hasLetOrLocal b || hasLetOrLocal c
hasLetOrLocal (CSelfTail1 a) = hasLetOrLocal a
hasLetOrLocal (CSelfTail2 a b) = hasLetOrLocal a || hasLetOrLocal b
hasLetOrLocal (CSelfTail3 a b c) = hasLetOrLocal a || hasLetOrLocal b || hasLetOrLocal c
hasLetOrLocal _ = False

data MEVal = MEStatic !SExpr | MEResid !SExpr

-- | Generic compile-time partial evaluation of $vau operatives.
-- Evaluates pure static computations concretely, treats (env ast) as producing
-- a residual AST node, and lifts $if / $begin over residual conditions.
tryMacroExpand :: Env -> ParamSpec -> Int -> SExpr -> SExpr -> IO (Maybe SExpr)
tryMacroExpand vauParent vauSpec envSid vauBody args = do
  envTagRef <- newIORef (SNil :: SExpr)
  let envTag = SRef envTagRef

      isSelfEval :: SExpr -> Bool
      isSelfEval (SInt _) = True
      isSelfEval (SNum _) = True
      isSelfEval (SFloat _) = True
      isSelfEval (SBool _) = True
      isSelfEval SNil = True
      isSelfEval (SChar _) = True
      isSelfEval (SOp _) = True
      isSelfEval (SText _) = True
      isSelfEval _ = False

      meToAst :: MEVal -> Maybe SExpr
      meToAst (MEResid a) = Just a
      meToAst (MEStatic v) = if isSelfEval v then Just v else Nothing

      bindMany :: [(Int, SExpr)] -> FrameData -> FrameData
      bindMany [] fd = fd
      bindMany ((k, v) : rest) fd = bindMany rest (frameInsert k v fd)

      meEval :: Int -> Env -> SExpr -> IO (Maybe MEVal)
      meEval d _ _ | d > 32 = pure Nothing
      meEval _ _ expr | isSelfEval expr = pure (Just (MEStatic expr))
      meEval _ e (SSym (Sym sid _)) = fmap MEStatic <$> lookupEnvIO sid e
      meEval d e (SPair hd rest) = do
        mHd <- meEval (d + 1) e hd
        case mHd of
          Nothing -> pure Nothing
          Just (MEResid _) -> pure Nothing
          Just (MEStatic (SRef r)) | r == envTagRef -> case rest of
            SPair astExpr SNil -> do
              mAst <- meEval (d + 1) e astExpr
              case mAst of
                Just (MEStatic targetAst) -> pure (Just (MEResid targetAst))
                _ -> pure Nothing
            _ -> pure Nothing
          Just (MEStatic (SOp OpIf)) -> case rest of
            SPair c (SPair t (SPair f SNil)) -> do
              mC <- meEval (d + 1) e c
              case mC of
                Nothing -> pure Nothing
                Just (MEStatic (SBool False)) -> meEval (d + 1) e f
                Just (MEStatic _) -> meEval (d + 1) e t
                Just (MEResid cAst) -> do
                  mT <- meEval (d + 1) e t
                  mF <- meEval (d + 1) e f
                  pure $ do
                    tAst <- mT >>= meToAst
                    fAst <- mF >>= meToAst
                    Just (MEResid (SPair (SOp OpIf) (SPair cAst (SPair tAst (SPair fAst SNil)))))
            _ -> pure Nothing
          Just (MEStatic (SOp OpBegin)) -> meEvalBegin (d + 1) e rest []
          Just (MEStatic (SOp (OpVau vp vs (Just es) vb))) -> do
            mExp <- tryMacroExpand vp vs es vb rest
            case mExp of
              Just expanded -> meEval (d + 1) e expanded
              Nothing -> pure Nothing
          Just (MEStatic (SOp (OpVau vp vs Nothing vb))) ->
            case bindSpec vs rest of
              Left _ -> pure Nothing
              Right fd -> do
                lf <- newIORef fd
                meEval (d + 1) (EnvChild vp lf) vb
          Just (MEStatic opVal@(SOp (OpVauCtor _))) -> do
            r <- runEval e (apply opVal rest)
            case r of
              Right v -> pure (Just (MEStatic v))
              Left _ -> pure Nothing
          Just (MEStatic (SOp (OpIO _))) -> pure Nothing
          Just (MEStatic (SOp OpDef)) -> pure Nothing
          Just (MEStatic (SOp OpCallCC)) -> pure Nothing
          Just (MEStatic (SOp (OpApp0 p b _))) -> case rest of
            SNil -> meEval (d + 1) p b
            _ -> pure Nothing
          Just (MEStatic (SOp (OpApp1 p s0 b _))) -> do
            mArgs <- meEvalArgs (d + 1) e rest
            case mArgs of
              Just (SPair v0 SNil) -> do
                lf <- newIORef (frameInsert s0 v0 FEmpty)
                meEval (d + 1) (EnvChild p lf) b
              _ -> pure Nothing
          Just (MEStatic (SOp (OpApp2 p s0 s1 b _))) -> do
            mArgs <- meEvalArgs (d + 1) e rest
            case mArgs of
              Just (SPair v0 (SPair v1 SNil)) -> do
                lf <- newIORef (bindMany [(s0, v0), (s1, v1)] FEmpty)
                meEval (d + 1) (EnvChild p lf) b
              _ -> pure Nothing
          Just (MEStatic (SOp (OpApp3 p s0 s1 s2 b _))) -> do
            mArgs <- meEvalArgs (d + 1) e rest
            case mArgs of
              Just (SPair v0 (SPair v1 (SPair v2 SNil))) -> do
                lf <- newIORef (bindMany [(s0, v0), (s1, v1), (s2, v2)] FEmpty)
                meEval (d + 1) (EnvChild p lf) b
              _ -> pure Nothing
          Just (MEStatic (SOp (OpAppN p sids _ b _))) -> do
            mArgs <- meEvalArgs (d + 1) e rest
            case mArgs >>= sexprToList of
              Just vals | length vals == length sids -> do
                lf <- newIORef (bindMany (zip sids vals) FEmpty)
                meEval (d + 1) (EnvChild p lf) b
              _ -> pure Nothing
          Just (MEStatic opVal@(SOp _)) -> do
            mArgs <- meEvalArgs (d + 1) e rest
            case mArgs of
              Just staticArgs -> do
                r <- runEval e (apply opVal staticArgs)
                case r of
                  Right v -> pure (Just (MEStatic v))
                  Left _ -> pure Nothing
              Nothing -> pure Nothing
          Just (MEStatic _) -> pure Nothing
      meEval _ _ _ = pure Nothing

      meEvalArgs :: Int -> Env -> SExpr -> IO (Maybe SExpr)
      meEvalArgs _ _ SNil = pure (Just SNil)
      meEvalArgs d e (SPair x xs) = do
        mx <- meEval d e x
        case mx of
          Just (MEStatic vx) -> do
            mxs <- meEvalArgs d e xs
            pure (SPair vx <$> mxs)
          _ -> pure Nothing
      meEvalArgs _ _ _ = pure Nothing

      meEvalBegin :: Int -> Env -> SExpr -> [SExpr] -> IO (Maybe MEVal)
      meEvalBegin _ _ SNil [] = pure (Just (MEStatic SNil))
      meEvalBegin _ _ SNil revAcc =
        pure (Just (MEResid (SPair (SOp OpBegin) (foldr SPair SNil (reverse revAcc)))))
      meEvalBegin d e (SPair x SNil) revAcc = do
        mx <- meEval d e x
        case (revAcc, mx) of
          ([], Just v) -> pure (Just v)
          (_, Just v) -> pure $ do
            a <- meToAst v
            Just (MEResid (SPair (SOp OpBegin) (foldr SPair SNil (reverse (a : revAcc)))))
          _ -> pure Nothing
      meEvalBegin d e (SPair x xs) revAcc = do
        mx <- meEval d e x
        case mx of
          Just (MEStatic _) -> meEvalBegin d e xs revAcc
          Just (MEResid a) -> meEvalBegin d e xs (a : revAcc)
          Nothing -> pure Nothing
      meEvalBegin _ _ _ _ = pure Nothing

  case bindSpec vauSpec args of
    Left _ -> pure Nothing
    Right fd -> do
      localFrame <- newIORef (frameInsert envSid envTag fd)
      mRes <- meEval 0 (EnvChild vauParent localFrame) vauBody
      pure (mRes >>= meToAst)

sexprToList :: SExpr -> Maybe [SExpr]
sexprToList SNil = Just []
sexprToList (SPair x rest) = (x :) <$> sexprToList rest
sexprToList _ = Nothing

extractParamSids :: SExpr -> Maybe [Int]
extractParamSids SNil = Just []
extractParamSids (SPair (SSym (Sym sid _)) rest)
  | sid /= underscoreId = (sid :) <$> extractParamSids rest
extractParamSids _ = Nothing

compileCExprWith :: IORef [Int] -> IORef Int -> Env -> [Int] -> [(Int, Int)] -> AppCache -> Int -> Bool -> SExpr -> IO (Maybe CExpr)
compileCExprWith depsRef nextSlotRef staticParent params extraLocals selfCache !depth = go
  where
    recordDep sid = modifyIORef' depsRef (\ds -> if sid `elem` ds then ds else sid : ds)

    allocSlot = do
      n <- readIORef nextSlotRef
      writeIORef nextSlotRef (n + 1)
      pure n

    findLocal sid = case lookup sid extraLocals of
      Just idx -> Just (CLocal idx)
      Nothing -> case params of
        [p0] | sid == p0 -> Just CLocal0
        [p0, p1]
          | sid == p0 -> Just CLocal0
          | sid == p1 -> Just CLocal1
        [p0, p1, p2]
          | sid == p0 -> Just CLocal0
          | sid == p1 -> Just CLocal1
          | sid == p2 -> Just CLocal2
        _ -> findIdx 0 params
      where
        findIdx _ [] = Nothing
        findIdx !i (p : ps)
          | sid == p = Just (CLocal i)
          | otherwise = findIdx (i + 1) ps

    mkIf (CLit (SBool True)) t _ = t
    mkIf (CLit (SBool False)) _ f = f
    mkIf (CBin BEq a (CLit SNil)) t f = CIfNull a t f
    mkIf (CBin BEq (CLit SNil) a) t f = CIfNull a t f
    mkIf (CBin BEq a b) t f = CIfEq a b t f
    mkIf (CBin BLt a b) t f = CIfLt a b t f
    mkIf c t f = CIf c t f

    mkBin BAdd l (CLit (SInt k)) = CAddInt l k
    mkBin BSub l (CLit (SInt k)) = CSubInt l k
    mkBin b l r = CBin b l r

    compileArgsList SNil = pure (Just [])
    compileArgsList (SPair a rest) = do
      ma <- go False a
      mrest <- compileArgsList rest
      pure $ (:) <$> ma <*> mrest
    compileArgsList _ = pure Nothing

    compileLetBindings isTail [] [] bodyExpr =
      compileCExprWith depsRef nextSlotRef staticParent params extraLocals selfCache depth isTail bodyExpr
    compileLetBindings isTail sids argExprs bodyExpr = do
      mVals <- mapM (go False) argExprs
      case sequence mVals of
        Nothing -> pure Nothing
        Just cVals -> do
          slots <- mapM (\_ -> allocSlot) sids
          let extra' = zip sids slots ++ extraLocals
          mBody <- compileCExprWith depsRef nextSlotRef staticParent params extra' selfCache depth isTail bodyExpr
          pure $ (\b -> foldr (\(slot, v) acc -> CLet slot v acc) b (zip slots cVals)) <$> mBody

    compileOpCall isTail opVal args = case opVal of
      SOp OpIf -> case args of
        SPair c (SPair t (SPair f SNil)) -> do
          mc <- go False c
          mt <- go isTail t
          mf <- go isTail f
          pure $ mkIf <$> mc <*> mt <*> mf
        _ -> pure Nothing
      SOp (OpBin b) -> case args of
        SPair l (SPair r SNil) -> do
          ml <- go False l
          mr <- go False r
          pure $ mkBin b <$> ml <*> mr
        _ -> pure Nothing
      SOp (OpEnv _) -> case args of
        SPair argExpr SNil -> do
          mArg <- go False argExpr
          case mArg of
            Just (CBin BCons (CLit (SOp OpProjHead)) x) -> pure $ Just (CCar x)
            Just (CBin BCons (CLit (SOp OpProjTail)) x) -> pure $ Just (CCdr x)
            _ -> pure Nothing
        _ -> pure Nothing
      SOp (OpApp0 _ _ c) | c == selfCache -> case args of
        SNil -> pure $ Just (if isTail then CSelfTail0 else CSelfCall0)
        _ -> pure Nothing
      SOp (OpApp1 _ _ _ c) | c == selfCache -> case args of
        SPair a1 SNil -> fmap (if isTail then CSelfTail1 else CSelfCall1) <$> go False a1
        _ -> pure Nothing
      SOp (OpApp1 sp1 p1 e1 c1) | depth < 4 && c1 /= selfCache -> case args of
        SPair a1 SNil -> do
          m1 <- go False a1
          case m1 of
            Nothing -> pure Nothing
            Just ca1 -> do
              slotRef1 <- newIORef 1
              mInline <- compileCExprWith depsRef slotRef1 sp1 [p1] [] c1 (depth + 1) False e1
              case mInline of
                Just body | not (usesLocal0Call body) && not (hasSelfCall body) && not (hasLetOrLocal body) ->
                  pure $ Just (substLocal0 ca1 body)
                _ -> pure Nothing
        _ -> pure Nothing
      SOp (OpApp2 _ _ _ _ c) | c == selfCache -> case args of
        SPair a1 (SPair a2 SNil) -> do
          m1 <- go False a1
          m2 <- go False a2
          pure $ (if isTail then CSelfTail2 else CSelfCall2) <$> m1 <*> m2
        _ -> pure Nothing
      SOp (OpApp3 _ _ _ _ _ c) | c == selfCache -> case args of
        SPair a1 (SPair a2 (SPair a3 SNil)) -> do
          m1 <- go False a1
          m2 <- go False a2
          m3 <- go False a3
          pure $ (if isTail then CSelfTail3 else CSelfCall3) <$> m1 <*> m2 <*> m3
        _ -> pure Nothing
      SOp (OpAppN _ _ n _ c) | c == selfCache -> do
        mAs <- compileArgsList args
        case mAs of
          Just as | length as == n ->
            pure $ Just (if isTail then CSelfTailN as else CSelfCallN as)
          _ -> pure Nothing
      SOp (OpVau vauParent vauSpec (Just envSid) vauBody) | depth < 12 -> do
        mExpanded <- tryMacroExpand vauParent vauSpec envSid vauBody args
        case mExpanded of
          Just expandedAst ->
            compileCExprWith depsRef nextSlotRef staticParent params extraLocals selfCache (depth + 1) isTail expandedAst
          Nothing -> pure Nothing
      _ -> pure Nothing

    go _ (SInt n) = pure $ Just (CLit (SInt n))
    go _ (SNum n) = pure $ Just (CLit (SNum n))
    go _ (SBool b) = pure $ Just (CLit (SBool b))
    go _ SNil = pure $ Just (CLit SNil)
    go _ (SChar c) = pure $ Just (CLit (SChar c))
    go _ (SOp o) = pure $ Just (CLit (SOp o))
    go _ (SSym (Sym sid _)) = case findLocal sid of
      Just loc -> pure (Just loc)
      Nothing -> do
        recordDep sid
        mVal <- lookupEnvIO sid staticParent
        pure $ CLit <$> mVal
    go isTail (SPair (SSym (Sym sid _)) args) =
      case findLocal sid of
        Just CLocal0 -> case params of
          (_ : _ : _) -> case args of
            SPair a1 SNil -> fmap CCallLocal0_1 <$> go False a1
            SPair a1 (SPair a2 SNil) -> do
              m1 <- go False a1
              m2 <- go False a2
              pure $ CCallLocal0_2 <$> m1 <*> m2
            _ -> pure Nothing
          _ -> pure Nothing
        Just _ -> pure Nothing
        Nothing -> do
          recordDep sid
          mOp <- lookupEnvIO sid staticParent
          case mOp of
            Just opVal -> compileOpCall isTail opVal args
            Nothing -> pure Nothing
    go isTail (SPair (SOp op) args) = compileOpCall isTail (SOp op) args
    go isTail (SPair (SPair lamOp (SPair lamParams (SPair lamBody SNil))) argExprs) | depth < 12 = do
      mLamVal <- case lamOp of
        SSym (Sym sid _) -> do
          recordDep sid
          lookupEnvIO sid staticParent
        SOp _ -> pure (Just lamOp)
        _ -> pure Nothing
      case mLamVal of
        Just (SOp (OpVau vp vs (Just es) vb)) -> do
          mExp <- tryMacroExpand vp vs es vb (SPair lamParams (SPair lamBody SNil))
          case mExp of
            Just (SPair _ (SPair (SPair _ (SPair p' (SPair _ (SPair b' SNil)))) SNil)) ->
              case (extractParamSids p', sexprToList argExprs) of
                (Just sids, Just aList) | length sids == length aList ->
                  compileLetBindings isTail sids aList b'
                _ -> pure Nothing
            _ -> pure Nothing
        _ -> pure Nothing
    go _ _ = pure Nothing

hasSelfCall :: CExpr -> Bool
hasSelfCall CSelfCall0 = True
hasSelfCall (CSelfCall1 _) = True
hasSelfCall (CSelfCall2 _ _) = True
hasSelfCall (CSelfCall3 _ _ _) = True
hasSelfCall (CSelfCallN _) = True
hasSelfCall CSelfTail0 = True
hasSelfCall (CSelfTail1 _) = True
hasSelfCall (CSelfTail2 _ _) = True
hasSelfCall (CSelfTail3 _ _ _) = True
hasSelfCall (CSelfTailN _) = True
hasSelfCall (CLet _ v b) = hasSelfCall v || hasSelfCall b
hasSelfCall (CIf c t f) = hasSelfCall c || hasSelfCall t || hasSelfCall f
hasSelfCall (CIfEq a b t f) = hasSelfCall a || hasSelfCall b || hasSelfCall t || hasSelfCall f
hasSelfCall (CIfLt a b t f) = hasSelfCall a || hasSelfCall b || hasSelfCall t || hasSelfCall f
hasSelfCall (CIfNull a t f) = hasSelfCall a || hasSelfCall t || hasSelfCall f
hasSelfCall (CBin _ l r) = hasSelfCall l || hasSelfCall r
hasSelfCall (CAddInt e _) = hasSelfCall e
hasSelfCall (CSubInt e _) = hasSelfCall e
hasSelfCall (CCar e) = hasSelfCall e
hasSelfCall (CCdr e) = hasSelfCall e
hasSelfCall (CCallLocal0_1 a) = hasSelfCall a
hasSelfCall (CCallLocal0_2 a b) = hasSelfCall a || hasSelfCall b
hasSelfCall _ = False

compileCExpr :: Env -> [Int] -> AppCache -> Bool -> SExpr -> IO ([Int], Maybe CExpr)
compileCExpr staticParent params selfCache isTail0 expr0 = do
  depsRef <- newIORef []
  nextSlotRef <- newIORef (length params)
  res <- compileCExprWith depsRef nextSlotRef staticParent params [] selfCache 0 isTail0 expr0
  deps <- readIORef depsRef
  pure (deps, res)

compileCExprIO :: Env -> [Int] -> AppCache -> SExpr -> IO ([Int], Maybe CExprIO)
compileCExprIO staticParent params selfCache expr0 = do
  depsRef <- newIORef []
  res <- go depsRef True expr0
  deps <- readIORef depsRef
  pure (deps, res)
  where
    recDep ref sid = modifyIORef' ref (\ds -> if sid `elem` ds then ds else sid : ds)

    isLocal0 sid = case params of
      [p0] -> sid == p0
      _ -> False

    go _ _ (SInt n) = pure $ Just (CIOLit (SInt n))
    go _ _ (SNum n) = pure $ Just (CIOLit (SNum n))
    go _ _ (SBool b) = pure $ Just (CIOLit (SBool b))
    go _ _ SNil = pure $ Just (CIOLit SNil)
    go deps _ (SSym (Sym sid _))
      | isLocal0 sid = pure $ Just CIOLocal0
      | otherwise = do
          recDep deps sid
          mFrame <- lookupEnvFrame sid staticParent
          pure $ (\f -> CIOLexGet f sid) <$> mFrame
    go deps isTail (SPair (SSym (Sym sid _)) args) = do
      recDep deps sid
      mOp <- lookupEnvIO sid staticParent
      case mOp of
        Just (SOp OpBegin) -> case args of
          SPair a (SPair b SNil) -> do
            ma <- go deps False a
            mb <- go deps isTail b
            pure $ CIOBegin <$> ma <*> mb
          _ -> pure Nothing
        Just (SOp OpIf) -> case args of
          SPair (SPair (SSym (Sym eqSid _)) (SPair a (SPair b SNil))) (SPair t (SPair f SNil)) -> do
            recDep deps eqSid
            mEq <- lookupEnvIO eqSid staticParent
            case mEq of
              Just (SOp (OpBin BEq)) -> do
                ma <- go deps False a
                mb <- go deps False b
                mt <- go deps isTail t
                mf <- go deps isTail f
                pure $ CIOIfEq <$> ma <*> mb <*> mt <*> mf
              _ -> pure Nothing
          _ -> pure Nothing
        Just (SOp (OpBin BAdd)) -> case args of
          SPair l (SPair (SInt k) SNil) -> fmap (`CIOAddInt` k) <$> go deps False l
          _ -> pure Nothing
        Just (SOp (OpBin BSub)) -> case args of
          SPair l (SPair (SInt k) SNil) -> fmap (`CIOSubInt` k) <$> go deps False l
          _ -> pure Nothing
        Just (SOp (OpApp0 sp0 e0 c0)) | c0 /= selfCache -> case args of
          SNil -> do
            (d0, mIO0) <- compileCExprIO sp0 [] c0 e0
            mapM_ (recDep deps) d0
            pure $ (\ce -> CIOCall0 (evalCIO0 ce)) <$> mIO0
          _ -> pure Nothing
        Just (SOp (OpApp1 _ _ _ c1)) | c1 == selfCache && isTail -> case args of
          SPair a1 SNil -> fmap CIOSelfTail1 <$> go deps False a1
          _ -> pure Nothing
        _ -> pure Nothing
    go _ _ _ = pure Nothing

evalCIO0 :: CExprIO -> IO EvalResult
evalCIO0 = go
  where
    go (CIOLit v) = pure (Right v)
    go (CIOLexGet frameRef sid) = do
      fd <- readIORef frameRef
      case frameLookup sid fd of
        Just v -> pure (Right v)
        Nothing -> pure $ Left $ RuntimeError "unbound lexical slot"
    go (CIOBegin a b) = do
      ra <- go a
      case ra of
        Left err -> pure (Left err)
        Right _ -> go b
    go (CIOAddInt e k) = do
      re <- go e
      case re of
        Right (SInt l) -> pure $ Right (addIntSafe l k)
        Right (SNum l) -> pure $ Right (SNum (l + toInteger k))
        Right _ -> pure $ Left $ TypeError "expect 2 numbers"
        err -> pure err
    go (CIOSubInt e k) = do
      re <- go e
      case re of
        Right (SInt l) -> pure $ Right (subIntSafe l k)
        Right (SNum l) -> pure $ Right (SNum (l - toInteger k))
        Right _ -> pure $ Left $ TypeError "expect 2 numbers"
        err -> pure err
    go (CIOCall0 act) = act
    go _ = pure $ Left $ RuntimeError "invalid compiled IO expr"

evalCIO1 :: CExprIO -> SExpr -> IO EvalResult
evalCIO1 !root = go root
  where
    go (CIOLit v) _ = pure (Right v)
    go CIOLocal0 !v0 = pure (Right v0)
    go (CIOLexGet frameRef sid) _ = do
      fd <- readIORef frameRef
      case frameLookup sid fd of
        Just v -> pure (Right v)
        Nothing -> pure $ Left $ RuntimeError "unbound lexical slot"
    go (CIOBegin a b) !v0 = do
      ra <- go a v0
      case ra of
        Left err -> pure (Left err)
        Right _ -> go b v0
    go (CIOIfEq a b t f) !v0 = do
      ra <- go a v0
      case ra of
        Left err -> pure (Left err)
        Right a' -> do
          rb <- go b v0
          case rb of
            Left err -> pure (Left err)
            Right b' -> if eqSExprFast a' b' then go t v0 else go f v0
    go (CIOAddInt e k) !v0 = do
      re <- go e v0
      case re of
        Right (SInt l) -> pure $ Right (addIntSafe l k)
        Right (SNum l) -> pure $ Right (SNum (l + toInteger k))
        Right _ -> pure $ Left $ TypeError "expect 2 numbers"
        err -> pure err
    go (CIOSubInt e k) !v0 = do
      re <- go e v0
      case re of
        Right (SInt l) -> pure $ Right (subIntSafe l k)
        Right (SNum l) -> pure $ Right (SNum (l - toInteger k))
        Right _ -> pure $ Left $ TypeError "expect 2 numbers"
        err -> pure err
    go (CIOCall0 act) _ = act
    go (CIOSelfTail1 a1) !v0 = do
      r1 <- go a1 v0
      case r1 of
        Left err -> pure (Left err)
        Right n0 -> go root n0

type NumInt2 = Int# -> Int# -> (# Int# | (# #) #)

type NumBig2 = Integer -> Integer -> Integer

type NumInt3 = Int# -> Int# -> Int# -> (# Int# | (# #) #)

type NumBig3 = Integer -> Integer -> Integer -> Integer

compileNum2 :: CExpr -> Maybe (NumInt2, NumBig2)
compileNum2 (CLit (SInt (I# k#))) =
  let !kb = toInteger (I# k#)
   in Just (\_ _ -> (# k# | #), \_ _ -> kb)
compileNum2 CLocal0 = Just (\x _ -> (# x | #), \x _ -> x)
compileNum2 CLocal1 = Just (\_ y -> (# y | #), \_ y -> y)
compileNum2 (CAddInt e (I# k#)) = do
  (fi, fb) <- compileNum2 e
  let !kb = toInteger (I# k#)
  pure
    ( \x y -> case fi x y of
        (# r# | #) -> case addIntC# r# k# of
          (# s#, 0# #) -> (# s# | #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y -> fb x y + kb
    )
compileNum2 (CSubInt e (I# k#)) = do
  (fi, fb) <- compileNum2 e
  let !kb = toInteger (I# k#)
  pure
    ( \x y -> case fi x y of
        (# r# | #) -> case subIntC# r# k# of
          (# s#, 0# #) -> (# s# | #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y -> fb x y - kb
    )
compileNum2 (CBin BAdd l r) = do
  (li, lb) <- compileNum2 l
  (ri, rb) <- compileNum2 r
  pure
    ( \x y -> case li x y of
        (# a# | #) -> case ri x y of
          (# b# | #) -> case addIntC# a# b# of
            (# s#, 0# #) -> (# s# | #)
            _ -> (# | (# #) #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y -> lb x y + rb x y
    )
compileNum2 (CBin BSub l r) = do
  (li, lb) <- compileNum2 l
  (ri, rb) <- compileNum2 r
  pure
    ( \x y -> case li x y of
        (# a# | #) -> case ri x y of
          (# b# | #) -> case subIntC# a# b# of
            (# s#, 0# #) -> (# s# | #)
            _ -> (# | (# #) #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y -> lb x y - rb x y
    )
compileNum2 (CBin BMul l r) = do
  (li, lb) <- compileNum2 l
  (ri, rb) <- compileNum2 r
  pure
    ( \x y -> case li x y of
        (# a# | #) -> case ri x y of
          (# b# | #) -> case mulIntMayOflo# a# b# of
            0# -> (# a# *# b# | #)
            _ -> (# | (# #) #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y -> lb x y * rb x y
    )
compileNum2 _ = Nothing

compileNum3 :: CExpr -> Maybe (NumInt3, NumBig3)
compileNum3 (CLit (SInt (I# k#))) =
  let !kb = toInteger (I# k#)
   in Just (\_ _ _ -> (# k# | #), \_ _ _ -> kb)
compileNum3 CLocal0 = Just (\x _ _ -> (# x | #), \x _ _ -> x)
compileNum3 CLocal1 = Just (\_ y _ -> (# y | #), \_ y _ -> y)
compileNum3 CLocal2 = Just (\_ _ z -> (# z | #), \_ _ z -> z)
compileNum3 (CAddInt e (I# k#)) = do
  (fi, fb) <- compileNum3 e
  let !kb = toInteger (I# k#)
  pure
    ( \x y z -> case fi x y z of
        (# r# | #) -> case addIntC# r# k# of
          (# s#, 0# #) -> (# s# | #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y z -> fb x y z + kb
    )
compileNum3 (CSubInt e (I# k#)) = do
  (fi, fb) <- compileNum3 e
  let !kb = toInteger (I# k#)
  pure
    ( \x y z -> case fi x y z of
        (# r# | #) -> case subIntC# r# k# of
          (# s#, 0# #) -> (# s# | #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y z -> fb x y z - kb
    )
compileNum3 (CBin BAdd l r) = do
  (li, lb) <- compileNum3 l
  (ri, rb) <- compileNum3 r
  pure
    ( \x y z -> case li x y z of
        (# a# | #) -> case ri x y z of
          (# b# | #) -> case addIntC# a# b# of
            (# s#, 0# #) -> (# s# | #)
            _ -> (# | (# #) #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y z -> lb x y z + rb x y z
    )
compileNum3 (CBin BSub l r) = do
  (li, lb) <- compileNum3 l
  (ri, rb) <- compileNum3 r
  pure
    ( \x y z -> case li x y z of
        (# a# | #) -> case ri x y z of
          (# b# | #) -> case subIntC# a# b# of
            (# s#, 0# #) -> (# s# | #)
            _ -> (# | (# #) #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y z -> lb x y z - rb x y z
    )
compileNum3 (CBin BMul l r) = do
  (li, lb) <- compileNum3 l
  (ri, rb) <- compileNum3 r
  pure
    ( \x y z -> case li x y z of
        (# a# | #) -> case ri x y z of
          (# b# | #) -> case mulIntMayOflo# a# b# of
            0# -> (# a# *# b# | #)
            _ -> (# | (# #) #)
          _ -> (# | (# #) #)
        _ -> (# | (# #) #),
      \x y z -> lb x y z * rb x y z
    )
compileNum3 _ = Nothing

tryCompileNumLoop2 :: CExpr -> Maybe (SExpr -> SExpr -> (# SExpr | EvalError #))
tryCompileNumLoop2 cexpr = case cexpr of
  CIfEq a b base (CSelfTail2 e0 e1) -> build (==#) (==) a b base e0 e1
  CIfLt a b base (CSelfTail2 e0 e1) -> build (<#) (<) a b base e0 e1
  _ -> Nothing
  where
    build ::
      (Int# -> Int# -> Int#) ->
      (Integer -> Integer -> Bool) ->
      CExpr ->
      CExpr ->
      CExpr ->
      CExpr ->
      CExpr ->
      Maybe (SExpr -> SExpr -> (# SExpr | EvalError #))
    build cmpI cmpB a b base e0 e1 = do
      (ai, ab) <- compileNum2 a
      (bi, bb) <- compileNum2 b
      (basei, baseb) <- compileNum2 base
      (e0i, e0b) <- compileNum2 e0
      (e1i, e1b) <- compileNum2 e1
      let goBig !x !y
            | cmpB (ab x y) (bb x y) = (# SNum (baseb x y) | #)
            | otherwise = goBig (e0b x y) (e1b x y)
          goInt x# y# =
            case ai x# y# of
              (# av# | #) -> case bi x# y# of
                (# bv# | #) -> case cmpI av# bv# of
                  1# -> case basei x# y# of
                    (# rv# | #) -> (# SInt (I# rv#) | #)
                    _ -> (# SNum (baseb (toInteger (I# x#)) (toInteger (I# y#))) | #)
                  _ -> case e0i x# y# of
                    (# nx# | #) -> case e1i x# y# of
                      (# ny# | #) -> goInt nx# ny#
                      _ -> goBig (toInteger (I# x#)) (toInteger (I# y#))
                    _ -> goBig (toInteger (I# x#)) (toInteger (I# y#))
                _ -> goBig (toInteger (I# x#)) (toInteger (I# y#))
              _ -> goBig (toInteger (I# x#)) (toInteger (I# y#))
      pure $ \v0 v1 -> case (v0, v1) of
        (SInt (I# x#), SInt (I# y#)) -> goInt x# y#
        (SNum x, SNum y) -> goBig x y
        (SInt x, SNum y) -> goBig (toInteger x) y
        (SNum x, SInt y) -> goBig x (toInteger y)
        _ -> evalC2 cexpr v0 v1

tryCompileNumLoop3 :: CExpr -> Maybe (SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #))
tryCompileNumLoop3 cexpr = case cexpr of
  CIfEq CLocal0 (CLit (SInt (I# stop#))) base (CSelfTail3 (CSubInt CLocal0 (I# step#)) e1 e2) ->
    buildFastCounter (==#) stop# step# base e1 e2
  CIfEq a b base (CSelfTail3 e0 e1 e2) -> buildGen (==#) (==) a b base e0 e1 e2
  CIfLt a b base (CSelfTail3 e0 e1 e2) -> buildGen (<#) (<) a b base e0 e1 e2
  _ -> Nothing
  where
    buildFastCounter ::
      (Int# -> Int# -> Int#) ->
      Int# ->
      Int# ->
      CExpr ->
      CExpr ->
      CExpr ->
      Maybe (SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #))
    buildFastCounter cmpI stop# step# base e1 e2 = do
      (basei, baseb) <- compileNum3 base
      (e1i, e1b) <- compileNum3 e1
      (e2i, e2b) <- compileNum3 e2
      let goBig !n# !a !b =
            case cmpI n# stop# of
              1# -> (# SNum (baseb (toInteger (I# n#)) a b) | #)
              _ -> case subIntC# n# step# of
                (# nn#, 0# #) ->
                  let !nb = toInteger (I# n#)
                   in goBig nn# (e1b nb a b) (e2b nb a b)
                _ -> evalC3 cexpr (SInt (I# n#)) (SNum a) (SNum b)
          goInt n# a# b# =
            case cmpI n# stop# of
              1# -> case basei n# a# b# of
                (# rv# | #) -> (# SInt (I# rv#) | #)
                _ -> (# SNum (baseb (toInteger (I# n#)) (toInteger (I# a#)) (toInteger (I# b#))) | #)
              _ -> case subIntC# n# step# of
                (# nn#, 0# #) -> case e1i n# a# b# of
                  (# na# | #) -> case e2i n# a# b# of
                    (# nb# | #) -> goInt nn# na# nb#
                    _ -> goBig n# (toInteger (I# a#)) (toInteger (I# b#))
                  _ -> goBig n# (toInteger (I# a#)) (toInteger (I# b#))
                _ -> evalC3 cexpr (SInt (I# n#)) (SInt (I# a#)) (SInt (I# b#))
      pure $ \v0 v1 v2 -> case (v0, v1, v2) of
        (SInt (I# n#), SInt (I# a#), SInt (I# b#)) -> goInt n# a# b#
        (SInt (I# n#), SNum a, SNum b) -> goBig n# a b
        (SInt (I# n#), SInt a, SNum b) -> goBig n# (toInteger a) b
        (SInt (I# n#), SNum a, SInt b) -> goBig n# a (toInteger b)
        _ -> evalC3 cexpr v0 v1 v2

    buildGen ::
      (Int# -> Int# -> Int#) ->
      (Integer -> Integer -> Bool) ->
      CExpr ->
      CExpr ->
      CExpr ->
      CExpr ->
      CExpr ->
      CExpr ->
      Maybe (SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #))
    buildGen cmpI cmpB a b base e0 e1 e2 = do
      (ai, ab) <- compileNum3 a
      (bi, bb) <- compileNum3 b
      (basei, baseb) <- compileNum3 base
      (e0i, e0b) <- compileNum3 e0
      (e1i, e1b) <- compileNum3 e1
      (e2i, e2b) <- compileNum3 e2
      let goBig !x !y !z
            | cmpB (ab x y z) (bb x y z) = (# SNum (baseb x y z) | #)
            | otherwise = goBig (e0b x y z) (e1b x y z) (e2b x y z)
          goInt x# y# z# =
            case ai x# y# z# of
              (# av# | #) -> case bi x# y# z# of
                (# bv# | #) -> case cmpI av# bv# of
                  1# -> case basei x# y# z# of
                    (# rv# | #) -> (# SInt (I# rv#) | #)
                    _ -> (# SNum (baseb (toInteger (I# x#)) (toInteger (I# y#)) (toInteger (I# z#))) | #)
                  _ -> case e0i x# y# z# of
                    (# nx# | #) -> case e1i x# y# z# of
                      (# ny# | #) -> case e2i x# y# z# of
                        (# nz# | #) -> goInt nx# ny# nz#
                        _ -> goBig (toInteger (I# x#)) (toInteger (I# y#)) (toInteger (I# z#))
                      _ -> goBig (toInteger (I# x#)) (toInteger (I# y#)) (toInteger (I# z#))
                    _ -> goBig (toInteger (I# x#)) (toInteger (I# y#)) (toInteger (I# z#))
                _ -> goBig (toInteger (I# x#)) (toInteger (I# y#)) (toInteger (I# z#))
              _ -> goBig (toInteger (I# x#)) (toInteger (I# y#)) (toInteger (I# z#))
      pure $ \v0 v1 v2 -> case (v0, v1, v2) of
        (SInt (I# x#), SInt (I# y#), SInt (I# z#)) -> goInt x# y# z#
        (SNum x, SNum y, SNum z) -> goBig x y z
        _ -> evalC3 cexpr v0 v1 v2

compileRecInt2 :: CExpr -> Maybe (NumInt2 -> NumInt2)
compileRecInt2 (CLit (SInt (I# k#))) = Just (\_ _ _ -> (# k# | #))
compileRecInt2 CLocal0 = Just (\_ x _ -> (# x | #))
compileRecInt2 CLocal1 = Just (\_ _ y -> (# y | #))
compileRecInt2 (CAddInt e (I# k#)) = do
  f <- compileRecInt2 e
  pure $ \self x y -> case f self x y of
    (# r# | #) -> case addIntC# r# k# of
      (# s#, 0# #) -> (# s# | #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CSubInt e (I# k#)) = do
  f <- compileRecInt2 e
  pure $ \self x y -> case f self x y of
    (# r# | #) -> case subIntC# r# k# of
      (# s#, 0# #) -> (# s# | #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CBin BAdd l r) = do
  fl <- compileRecInt2 l
  fr <- compileRecInt2 r
  pure $ \self x y -> case fl self x y of
    (# a# | #) -> case fr self x y of
      (# b# | #) -> case addIntC# a# b# of
        (# s#, 0# #) -> (# s# | #)
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CBin BSub l r) = do
  fl <- compileRecInt2 l
  fr <- compileRecInt2 r
  pure $ \self x y -> case fl self x y of
    (# a# | #) -> case fr self x y of
      (# b# | #) -> case subIntC# a# b# of
        (# s#, 0# #) -> (# s# | #)
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CBin BMul l r) = do
  fl <- compileRecInt2 l
  fr <- compileRecInt2 r
  pure $ \self x y -> case fl self x y of
    (# a# | #) -> case fr self x y of
      (# b# | #) -> case mulIntMayOflo# a# b# of
        0# -> (# a# *# b# | #)
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CIfEq a b t f) = do
  fa <- compileRecInt2 a
  fb <- compileRecInt2 b
  ft <- compileRecInt2 t
  ff <- compileRecInt2 f
  pure $ \self x y -> case fa self x y of
    (# a# | #) -> case fb self x y of
      (# b# | #) -> case a# ==# b# of
        1# -> ft self x y
        _ -> ff self x y
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CIfLt a b t f) = do
  fa <- compileRecInt2 a
  fb <- compileRecInt2 b
  ft <- compileRecInt2 t
  ff <- compileRecInt2 f
  pure $ \self x y -> case fa self x y of
    (# a# | #) -> case fb self x y of
      (# b# | #) -> case a# <# b# of
        1# -> ft self x y
        _ -> ff self x y
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CSelfTail2 a1 a2) = do
  f1 <- compileRecInt2 a1
  f2 <- compileRecInt2 a2
  pure $ \self x y -> case f1 self x y of
    (# x' | #) -> case f2 self x y of
      (# y' | #) -> self x' y'
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 (CSelfCall2 a1 a2) = do
  f1 <- compileRecInt2 a1
  f2 <- compileRecInt2 a2
  pure $ \self x y -> case f1 self x y of
    (# x' | #) -> case f2 self x y of
      (# y' | #) -> self x' y'
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt2 _ = Nothing

compileRecInt3 :: CExpr -> Maybe (NumInt3 -> NumInt3)
compileRecInt3 (CLit (SInt (I# k#))) = Just (\_ _ _ _ -> (# k# | #))
compileRecInt3 CLocal0 = Just (\_ x _ _ -> (# x | #))
compileRecInt3 CLocal1 = Just (\_ _ y _ -> (# y | #))
compileRecInt3 CLocal2 = Just (\_ _ _ z -> (# z | #))
compileRecInt3 (CAddInt e (I# k#)) = do
  f <- compileRecInt3 e
  pure $ \self x y z -> case f self x y z of
    (# r# | #) -> case addIntC# r# k# of
      (# s#, 0# #) -> (# s# | #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CSubInt e (I# k#)) = do
  f <- compileRecInt3 e
  pure $ \self x y z -> case f self x y z of
    (# r# | #) -> case subIntC# r# k# of
      (# s#, 0# #) -> (# s# | #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CBin BAdd l r) = do
  fl <- compileRecInt3 l
  fr <- compileRecInt3 r
  pure $ \self x y z -> case fl self x y z of
    (# a# | #) -> case fr self x y z of
      (# b# | #) -> case addIntC# a# b# of
        (# s#, 0# #) -> (# s# | #)
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CBin BSub l r) = do
  fl <- compileRecInt3 l
  fr <- compileRecInt3 r
  pure $ \self x y z -> case fl self x y z of
    (# a# | #) -> case fr self x y z of
      (# b# | #) -> case subIntC# a# b# of
        (# s#, 0# #) -> (# s# | #)
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CBin BMul l r) = do
  fl <- compileRecInt3 l
  fr <- compileRecInt3 r
  pure $ \self x y z -> case fl self x y z of
    (# a# | #) -> case fr self x y z of
      (# b# | #) -> case mulIntMayOflo# a# b# of
        0# -> (# a# *# b# | #)
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CIfEq a b t f) = do
  fa <- compileRecInt3 a
  fb <- compileRecInt3 b
  ft <- compileRecInt3 t
  ff <- compileRecInt3 f
  pure $ \self x y z -> case fa self x y z of
    (# a# | #) -> case fb self x y z of
      (# b# | #) -> case a# ==# b# of
        1# -> ft self x y z
        _ -> ff self x y z
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CIfLt a b t f) = do
  fa <- compileRecInt3 a
  fb <- compileRecInt3 b
  ft <- compileRecInt3 t
  ff <- compileRecInt3 f
  pure $ \self x y z -> case fa self x y z of
    (# a# | #) -> case fb self x y z of
      (# b# | #) -> case a# <# b# of
        1# -> ft self x y z
        _ -> ff self x y z
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CSelfTail3 a1 a2 a3) = do
  f1 <- compileRecInt3 a1
  f2 <- compileRecInt3 a2
  f3 <- compileRecInt3 a3
  pure $ \self x y z -> case f1 self x y z of
    (# x' | #) -> case f2 self x y z of
      (# y' | #) -> case f3 self x y z of
        (# z' | #) -> self x' y' z'
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 (CSelfCall3 a1 a2 a3) = do
  f1 <- compileRecInt3 a1
  f2 <- compileRecInt3 a2
  f3 <- compileRecInt3 a3
  pure $ \self x y z -> case f1 self x y z of
    (# x' | #) -> case f2 self x y z of
      (# y' | #) -> case f3 self x y z of
        (# z' | #) -> self x' y' z'
        _ -> (# | (# #) #)
      _ -> (# | (# #) #)
    _ -> (# | (# #) #)
compileRecInt3 _ = Nothing

tryCompileRecInt2 :: CExpr -> Maybe (SExpr -> SExpr -> (# SExpr | EvalError #))
tryCompileRecInt2 cexpr = do
  body <- compileRecInt2 cexpr
  let self x# y# = body self x# y#
  pure $ \v0 v1 -> case (v0, v1) of
    (SInt (I# x#), SInt (I# y#)) -> case self x# y# of
      (# r# | #) -> (# SInt (I# r#) | #)
      _ -> evalC2 cexpr v0 v1
    _ -> evalC2 cexpr v0 v1

tryCompileRecInt3 :: CExpr -> Maybe (SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #))
tryCompileRecInt3 cexpr = do
  body <- compileRecInt3 cexpr
  let self x# y# z# = body self x# y# z#
  pure $ \v0 v1 v2 -> case (v0, v1, v2) of
    (SInt (I# x#), SInt (I# y#), SInt (I# z#)) -> case self x# y# z# of
      (# r# | #) -> (# SInt (I# r#) | #)
      _ -> evalC3 cexpr v0 v1 v2
    _ -> evalC3 cexpr v0 v1 v2

evalCN :: CExpr -> [SExpr] -> (# SExpr | EvalError #)
evalCN !root initArgs = go root (IntMap.fromList (zip [0 ..] initArgs))
  where
    evalAll [] _ = (# [] | #)
    evalAll (e : es) locs = case go e locs of
      (# v | #) -> case evalAll es locs of
        (# vs | #) -> (# v : vs | #)
        (# | err #) -> (# | err #)
      (# | err #) -> (# | err #)

    go (CLit v) _ = (# v | #)
    go CLocal0 locs = case IntMap.lookup 0 locs of
      Just v -> (# v | #)
      Nothing -> (# | RuntimeError "missing local 0" #)
    go CLocal1 locs = case IntMap.lookup 1 locs of
      Just v -> (# v | #)
      Nothing -> (# | RuntimeError "missing local 1" #)
    go CLocal2 locs = case IntMap.lookup 2 locs of
      Just v -> (# v | #)
      Nothing -> (# | RuntimeError "missing local 2" #)
    go (CLocal i) locs = case IntMap.lookup i locs of
      Just v -> (# v | #)
      Nothing -> (# | RuntimeError "missing local" #)
    go (CLet i valE bodyE) locs = case go valE locs of
      (# v | #) -> go bodyE (IntMap.insert i v locs)
      err -> err
    go (CIf c t f) locs = case go c locs of
      (# SBool False | #) -> go f locs
      (# _ | #) -> go t locs
      err -> err
    go (CIfEq a b t f) locs = case go a locs of
      (# a' | #) -> case go b locs of
        (# b' | #) -> if eqSExprFast a' b' then go t locs else go f locs
        err -> err
      err -> err
    go (CIfLt a b t f) locs = case go a locs of
      (# a' | #) -> case go b locs of
        (# b' | #) -> if ltSExprFast a' b' then go t locs else go f locs
        err -> err
      err -> err
    go (CIfNull a t f) locs = case go a locs of
      (# SNil | #) -> go t locs
      (# _ | #) -> go f locs
      err -> err
    go (CAddInt e k) locs = case go e locs of
      (# SInt l | #) -> (# addIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l + toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CSubInt e k) locs = case go e locs of
      (# SInt l | #) -> (# subIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l - toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CBin b l r) locs = case go l locs of
      (# l' | #) -> case go r locs of
        (# r' | #) -> applyBinC b l' r'
        err -> err
      err -> err
    go (CCar e) locs = case go e locs of
      (# SPair h _ | #) -> (# h | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCdr e) locs = case go e locs of
      (# SPair _ t | #) -> (# t | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go CSelfCall0 _ = go root IntMap.empty
    go (CSelfCall1 a1) locs = case go a1 locs of
      (# v1 | #) -> go root (IntMap.singleton 0 v1)
      err -> err
    go (CSelfCall2 a1 a2) locs = case go a1 locs of
      (# v1 | #) -> case go a2 locs of
        (# v2 | #) -> go root (IntMap.fromList [(0, v1), (1, v2)])
        err -> err
      err -> err
    go (CSelfCall3 a1 a2 a3) locs = case go a1 locs of
      (# v1 | #) -> case go a2 locs of
        (# v2 | #) -> case go a3 locs of
          (# v3 | #) -> go root (IntMap.fromList [(0, v1), (1, v2), (2, v3)])
          err -> err
        err -> err
      err -> err
    go (CSelfCallN as) locs = case evalAll as locs of
      (# vs | #) -> go root (IntMap.fromList (zip [0 ..] vs))
      (# | err #) -> (# | err #)
    go CSelfTail0 _ = go root IntMap.empty
    go (CSelfTail1 a1) locs = case go a1 locs of
      (# v1 | #) -> go root (IntMap.singleton 0 v1)
      err -> err
    go (CSelfTail2 a1 a2) locs = case go a1 locs of
      (# v1 | #) -> case go a2 locs of
        (# v2 | #) -> go root (IntMap.fromList [(0, v1), (1, v2)])
        err -> err
      err -> err
    go (CSelfTail3 a1 a2 a3) locs = case go a1 locs of
      (# v1 | #) -> case go a2 locs of
        (# v2 | #) -> case go a3 locs of
          (# v3 | #) -> go root (IntMap.fromList [(0, v1), (1, v2), (2, v3)])
          err -> err
        err -> err
      err -> err
    go (CSelfTailN as) locs = case evalAll as locs of
      (# vs | #) -> go root (IntMap.fromList (zip [0 ..] vs))
      (# | err #) -> (# | err #)
    go _ _ = (# | RuntimeError "invalid compiled expr" #)

specializeOp :: Int -> CExpr -> CompiledOp
specializeOp 0 cexpr
  | hasLetOrLocal cexpr = COp0 (\() -> evalCN cexpr [])
  | otherwise = COp0 (\() -> evalC0 cexpr)
specializeOp 1 cexpr
  | hasLetOrLocal cexpr = COp1 (\v0 -> evalCN cexpr [v0])
  | otherwise = COp1 (evalC1 cexpr)
specializeOp 2 cexpr
  | usesLocal0Call cexpr = COp2HO cexpr
  | hasLetOrLocal cexpr = COp2 (\v0 v1 -> evalCN cexpr [v0, v1])
  | otherwise = case tryCompileNumLoop2 cexpr of
      Just fn -> COp2 fn
      Nothing -> case tryCompileRecInt2 cexpr of
        Just fn -> COp2 fn
        Nothing -> COp2 (evalC2 cexpr)
specializeOp 3 cexpr
  | usesLocal0Call cexpr = COp3HO cexpr
  | hasLetOrLocal cexpr = COp3 (\v0 v1 v2 -> evalCN cexpr [v0, v1, v2])
  | otherwise = case tryCompileNumLoop3 cexpr of
      Just fn -> COp3 fn
      Nothing -> case tryCompileRecInt3 cexpr of
        Just fn -> COp3 fn
        Nothing -> COp3 (evalC3 cexpr)
specializeOp _ cexpr = COpN (evalCN cexpr)

symDepsValid :: [(Int, Int)] -> IO Bool
symDepsValid [] = pure True
symDepsValid ((sid, ver) : rest) = do
  cur <- getSymVersion sid
  if cur == ver then symDepsValid rest else pure False

tier2HookRef :: IORef (Maybe (Int -> CExpr -> Text -> IO (Maybe CompiledOp)))
tier2HookRef = unsafePerformIO $ newIORef Nothing
{-# NOINLINE tier2HookRef #-}

registerTier2Compiler :: (Int -> CExpr -> Text -> IO (Maybe CompiledOp)) -> IO ()
registerTier2Compiler fn = writeIORef tier2HookRef (Just fn)

tier2Threshold :: Int
tier2Threshold = 64

getCompiled :: Env -> [Int] -> SExpr -> AppCache -> IO (Maybe CompiledOp)
getCompiled staticParent params expr cacheRef = do
  mEntry <- readIORef cacheRef
  case mEntry of
    Just entry -> do
      ok <- symDepsValid (ceSymDeps entry)
      if ok
        then do
          case ceTier2Pending entry of
            Nothing -> pure (ceCompiled entry)
            Just (arity, cexpr, ir, hotRef, startedRef) -> do
              n <- readIORef hotRef
              let !n' = n + 1
              writeIORef hotRef n'
              when (n' == tier2Threshold) $ do
                already <- atomicModifyIORef' startedRef (\b -> (True, b))
                when (not already) $ do
                  mHook <- readIORef tier2HookRef
                  case mHook of
                    Nothing -> pure ()
                    Just compileTier2 -> do
                      let sDeps = ceSymDeps entry
                      _ <- forkIO $ do
                        mOp <- compileTier2 arity cexpr ir
                        case mOp of
                          Nothing -> pure ()
                          Just tier2Op -> do
                            stillValid <- symDepsValid sDeps
                            when stillValid $
                              writeIORef cacheRef $
                                Just (CacheEntry sDeps (Just tier2Op) 2 Nothing)
                      pure ()
              pure (ceCompiled entry)
        else recompile
    Nothing -> recompile
  where
    recompile = do
      if hasDup params
        then do
          writeIORef cacheRef (Just (CacheEntry [] Nothing 0 Nothing))
          pure Nothing
        else do
          (depIds, mCExpr) <- compileCExpr staticParent params cacheRef True expr
          case mCExpr of
            Just cexpr -> do
              sDeps <- traverse (\sid -> (,) sid <$> getSymVersion sid) depIds
              let !arity = length params
                  !compiled = Just (specializeOp arity cexpr)
              mHook <- readIORef tier2HookRef
              pending <- case (mHook, emitLLVMIR arity cexpr) of
                (Just _, Just ir) -> do
                  hotRef <- newIORef 1
                  startedRef <- newIORef False
                  pure (Just (arity, cexpr, ir, hotRef, startedRef))
                _ -> pure Nothing
              writeIORef cacheRef (Just (CacheEntry sDeps compiled 1 pending))
              pure compiled
            Nothing
              | length params <= 1 -> do
                  (sIds, mCIO) <- compileCExprIO staticParent params cacheRef expr
                  sDeps <- traverse (\sid -> (,) sid <$> getSymVersion sid) sIds
                  let compiled = case (params, mCIO) of
                        ([], Just cio) -> Just (CIOOp0 (evalCIO0 cio))
                        ([_], Just cio) -> Just (CIOOp1 (evalCIO1 cio))
                        _ -> Nothing
                  writeIORef cacheRef (Just (CacheEntry sDeps compiled 0 Nothing))
                  pure compiled
              | otherwise -> do
                  sDeps <- traverse (\sid -> (,) sid <$> getSymVersion sid) depIds
                  writeIORef cacheRef (Just (CacheEntry sDeps Nothing 0 Nothing))
                  pure Nothing
    hasDup [a, b] = a == b
    hasDup [a, b, c] = a == b || a == c || b == c
    hasDup _ = False

evalC0 :: CExpr -> (# SExpr | EvalError #)
evalC0 !root = go root
  where
    go (CLit v) = (# v | #)
    go (CIf c t f) = case go c of
      (# SBool False | #) -> go f
      (# _ | #) -> go t
      err -> err
    go (CIfEq a b t f) = case go a of
      (# a' | #) -> case go b of
        (# b' | #) -> if eqSExprFast a' b' then go t else go f
        err -> err
      err -> err
    go (CIfLt a b t f) = case go a of
      (# a' | #) -> case go b of
        (# b' | #) -> if ltSExprFast a' b' then go t else go f
        err -> err
      err -> err
    go (CIfNull a t f) = case go a of
      (# SNil | #) -> go t
      (# _ | #) -> go f
      err -> err
    go (CAddInt e k) = case go e of
      (# SInt l | #) -> (# addIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l + toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CSubInt e k) = case go e of
      (# SInt l | #) -> (# subIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l - toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CCar e) = case go e of
      (# SPair a _ | #) -> (# a | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCdr e) = case go e of
      (# SPair _ b | #) -> (# b | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CBin b l r) = case go l of
      (# l' | #) -> case go r of
        (# r' | #) -> applyBinC b l' r'
        err -> err
      err -> err
    go CSelfTail0 = go root
    go CSelfCall0 = go root
    go _ = (# | RuntimeError "invalid compiled expr" #)

evalC1 :: CExpr -> SExpr -> (# SExpr | EvalError #)
evalC1 !root = go root
  where
    go (CLit v) _ = (# v | #)
    go CLocal0 !v0 = (# v0 | #)
    go (CIf c t f) !v0 = case go c v0 of
      (# SBool False | #) -> go f v0
      (# _ | #) -> go t v0
      err -> err
    go (CIfEq a b t f) !v0 = case go a v0 of
      (# a' | #) -> case go b v0 of
        (# b' | #) -> if eqSExprFast a' b' then go t v0 else go f v0
        err -> err
      err -> err
    go (CIfLt a b t f) !v0 = case go a v0 of
      (# a' | #) -> case go b v0 of
        (# b' | #) -> if ltSExprFast a' b' then go t v0 else go f v0
        err -> err
      err -> err
    go (CIfNull a t f) !v0 = case go a v0 of
      (# SNil | #) -> go t v0
      (# _ | #) -> go f v0
      err -> err
    go (CAddInt e k) !v0 = case go e v0 of
      (# SInt l | #) -> (# addIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l + toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CSubInt e k) !v0 = case go e v0 of
      (# SInt l | #) -> (# subIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l - toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CCar e) !v0 = case go e v0 of
      (# SPair a _ | #) -> (# a | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCdr e) !v0 = case go e v0 of
      (# SPair _ b | #) -> (# b | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CBin b l r) !v0 = case go l v0 of
      (# l' | #) -> case go r v0 of
        (# r' | #) -> applyBinC b l' r'
        err -> err
      err -> err
    go (CSelfTail1 a1) !v0 = case go a1 v0 of
      (# n0 | #) -> go root n0
      err -> err
    go (CSelfCall1 a1) !v0 = case go a1 v0 of
      (# n0 | #) -> go root n0
      err -> err
    go _ _ = (# | RuntimeError "invalid compiled expr" #)

evalC2 :: CExpr -> SExpr -> SExpr -> (# SExpr | EvalError #)
evalC2 !root = go root
  where
    go (CLit v) _ _ = (# v | #)
    go CLocal0 !v0 _ = (# v0 | #)
    go CLocal1 _ !v1 = (# v1 | #)
    go (CIf c t f) !v0 !v1 = case go c v0 v1 of
      (# SBool False | #) -> go f v0 v1
      (# _ | #) -> go t v0 v1
      err -> err
    go (CIfEq a b t f) !v0 !v1 = case go a v0 v1 of
      (# a' | #) -> case go b v0 v1 of
        (# b' | #) -> if eqSExprFast a' b' then go t v0 v1 else go f v0 v1
        err -> err
      err -> err
    go (CIfLt a b t f) !v0 !v1 = case go a v0 v1 of
      (# a' | #) -> case go b v0 v1 of
        (# b' | #) -> if ltSExprFast a' b' then go t v0 v1 else go f v0 v1
        err -> err
      err -> err
    go (CIfNull a t f) !v0 !v1 = case go a v0 v1 of
      (# SNil | #) -> go t v0 v1
      (# _ | #) -> go f v0 v1
      err -> err
    go (CAddInt e k) !v0 !v1 = case go e v0 v1 of
      (# SInt l | #) -> (# addIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l + toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CSubInt e k) !v0 !v1 = case go e v0 v1 of
      (# SInt l | #) -> (# subIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l - toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CCar e) !v0 !v1 = case go e v0 v1 of
      (# SPair a _ | #) -> (# a | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCdr e) !v0 !v1 = case go e v0 v1 of
      (# SPair _ b | #) -> (# b | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CBin b l r) !v0 !v1 = case go l v0 v1 of
      (# l' | #) -> case go r v0 v1 of
        (# r' | #) -> applyBinC b l' r'
        err -> err
      err -> err
    go (CSelfTail2 a1 a2) !v0 !v1 = case go a1 v0 v1 of
      (# n0 | #) -> case go a2 v0 v1 of
        (# n1 | #) -> go root n0 n1
        err -> err
      err -> err
    go (CSelfCall2 a1 a2) !v0 !v1 = case go a1 v0 v1 of
      (# n0 | #) -> case go a2 v0 v1 of
        (# n1 | #) -> go root n0 n1
        err -> err
      err -> err
    go _ _ _ = (# | RuntimeError "invalid compiled expr" #)

evalC2HO :: CExpr -> (SExpr -> (# SExpr | EvalError #)) -> SExpr -> SExpr -> (# SExpr | EvalError #)
evalC2HO !root !fn1 = go root
  where
    go (CLit v) _ _ = (# v | #)
    go CLocal0 !v0 _ = (# v0 | #)
    go CLocal1 _ !v1 = (# v1 | #)
    go (CIf c t f) !v0 !v1 = case go c v0 v1 of
      (# SBool False | #) -> go f v0 v1
      (# _ | #) -> go t v0 v1
      err -> err
    go (CIfEq a b t f) !v0 !v1 = case go a v0 v1 of
      (# a' | #) -> case go b v0 v1 of
        (# b' | #) -> if eqSExprFast a' b' then go t v0 v1 else go f v0 v1
        err -> err
      err -> err
    go (CIfLt a b t f) !v0 !v1 = case go a v0 v1 of
      (# a' | #) -> case go b v0 v1 of
        (# b' | #) -> if ltSExprFast a' b' then go t v0 v1 else go f v0 v1
        err -> err
      err -> err
    go (CIfNull a t f) !v0 !v1 = case go a v0 v1 of
      (# SNil | #) -> go t v0 v1
      (# _ | #) -> go f v0 v1
      err -> err
    go (CCar e) !v0 !v1 = case go e v0 v1 of
      (# SPair a _ | #) -> (# a | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCdr e) !v0 !v1 = case go e v0 v1 of
      (# SPair _ b | #) -> (# b | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCallLocal0_1 a) !v0 !v1 = case go a v0 v1 of
      (# a' | #) -> fn1 a'
      err -> err
    go (CBin b l r) !v0 !v1 = case go l v0 v1 of
      (# l' | #) -> case go r v0 v1 of
        (# r' | #) -> applyBinC b l' r'
        err -> err
      err -> err
    go (CSelfTail2 a1 a2) !v0 !v1 = case go a1 v0 v1 of
      (# n0 | #) -> case go a2 v0 v1 of
        (# n1 | #) -> go root n0 n1
        err -> err
      err -> err
    go (CSelfCall2 a1 a2) !v0 !v1 = case go a1 v0 v1 of
      (# n0 | #) -> case go a2 v0 v1 of
        (# n1 | #) -> go root n0 n1
        err -> err
      err -> err
    go _ _ _ = (# | RuntimeError "invalid compiled expr" #)

evalC3 :: CExpr -> SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #)
evalC3 !root = go root
  where
    go (CLit v) _ _ _ = (# v | #)
    go CLocal0 !v0 _ _ = (# v0 | #)
    go CLocal1 _ !v1 _ = (# v1 | #)
    go CLocal2 _ _ !v2 = (# v2 | #)
    go (CIf c t f) !v0 !v1 !v2 = case go c v0 v1 v2 of
      (# SBool False | #) -> go f v0 v1 v2
      (# _ | #) -> go t v0 v1 v2
      err -> err
    go (CIfEq a b t f) !v0 !v1 !v2 = case go a v0 v1 v2 of
      (# a' | #) -> case go b v0 v1 v2 of
        (# b' | #) -> if eqSExprFast a' b' then go t v0 v1 v2 else go f v0 v1 v2
        err -> err
      err -> err
    go (CIfLt a b t f) !v0 !v1 !v2 = case go a v0 v1 v2 of
      (# a' | #) -> case go b v0 v1 v2 of
        (# b' | #) -> if ltSExprFast a' b' then go t v0 v1 v2 else go f v0 v1 v2
        err -> err
      err -> err
    go (CIfNull a t f) !v0 !v1 !v2 = case go a v0 v1 v2 of
      (# SNil | #) -> go t v0 v1 v2
      (# _ | #) -> go f v0 v1 v2
      err -> err
    go (CAddInt e k) !v0 !v1 !v2 = case go e v0 v1 v2 of
      (# SInt l | #) -> (# addIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l + toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CSubInt e k) !v0 !v1 !v2 = case go e v0 v1 v2 of
      (# SInt l | #) -> (# subIntSafe l k | #)
      (# SNum l | #) -> (# SNum (l - toInteger k) | #)
      (# _ | #) -> (# | TypeError "expect 2 numbers" #)
      err -> err
    go (CCar e) !v0 !v1 !v2 = case go e v0 v1 v2 of
      (# SPair a _ | #) -> (# a | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCdr e) !v0 !v1 !v2 = case go e v0 v1 v2 of
      (# SPair _ b | #) -> (# b | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CBin b l r) !v0 !v1 !v2 = case go l v0 v1 v2 of
      (# l' | #) -> case go r v0 v1 v2 of
        (# r' | #) -> applyBinC b l' r'
        err -> err
      err -> err
    go (CSelfTail3 a1 a2 a3) !v0 !v1 !v2 = case go a1 v0 v1 v2 of
      (# n0 | #) -> case go a2 v0 v1 v2 of
        (# n1 | #) -> case go a3 v0 v1 v2 of
          (# n2 | #) -> go root n0 n1 n2
          err -> err
        err -> err
      err -> err
    go (CSelfCall3 a1 a2 a3) !v0 !v1 !v2 = case go a1 v0 v1 v2 of
      (# n0 | #) -> case go a2 v0 v1 v2 of
        (# n1 | #) -> case go a3 v0 v1 v2 of
          (# n2 | #) -> go root n0 n1 n2
          err -> err
        err -> err
      err -> err
    go _ _ _ _ = (# | RuntimeError "invalid compiled expr" #)

evalC3HO :: CExpr -> (SExpr -> SExpr -> (# SExpr | EvalError #)) -> SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #)
evalC3HO !root !fn2 = go root
  where
    go (CLit v) _ _ _ = (# v | #)
    go CLocal0 !v0 _ _ = (# v0 | #)
    go CLocal1 _ !v1 _ = (# v1 | #)
    go CLocal2 _ _ !v2 = (# v2 | #)
    go (CIf c t f) !v0 !v1 !v2 = case go c v0 v1 v2 of
      (# SBool False | #) -> go f v0 v1 v2
      (# _ | #) -> go t v0 v1 v2
      err -> err
    go (CIfNull a t f) !v0 !v1 !v2 = case go a v0 v1 v2 of
      (# SNil | #) -> go t v0 v1 v2
      (# _ | #) -> go f v0 v1 v2
      err -> err
    go (CCar e) !v0 !v1 !v2 = case go e v0 v1 v2 of
      (# SPair a _ | #) -> (# a | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCdr e) !v0 !v1 !v2 = case go e v0 v1 v2 of
      (# SPair _ b | #) -> (# b | #)
      (# SNil | #) -> (# | ArityError 2 0 #)
      (# _ | #) -> (# | TypeError "improper list" #)
      err -> err
    go (CCallLocal0_2 a b) !v0 !v1 !v2 = case go a v0 v1 v2 of
      (# a' | #) -> case go b v0 v1 v2 of
        (# b' | #) -> fn2 a' b'
        err -> err
      err -> err
    go (CBin b l r) !v0 !v1 !v2 = case go l v0 v1 v2 of
      (# l' | #) -> case go r v0 v1 v2 of
        (# r' | #) -> applyBinC b l' r'
        err -> err
      err -> err
    go (CSelfTail3 a1 a2 a3) !v0 !v1 !v2 = case go a1 v0 v1 v2 of
      (# n0 | #) -> case go a2 v0 v1 v2 of
        (# n1 | #) -> case go a3 v0 v1 v2 of
          (# n2 | #) -> go root n0 n1 n2
          err -> err
        err -> err
      err -> err
    go (CSelfCall3 a1 a2 a3) !v0 !v1 !v2 = case go a1 v0 v1 v2 of
      (# n0 | #) -> case go a2 v0 v1 v2 of
        (# n1 | #) -> case go a3 v0 v1 v2 of
          (# n2 | #) -> go root n0 n1 n2
          err -> err
        err -> err
      err -> err
    go _ _ _ _ = (# | RuntimeError "invalid compiled expr" #)

{-# INLINE runApp0 #-}
runApp0 :: Env -> SExpr -> AppCache -> (SExpr -> IO EvalResult) -> IO EvalResult
runApp0 staticParent expr cache k = do
  mC <- getCompiled staticParent [] expr cache
  case mC of
    Just (COp0 fn) -> case fn () of
      (# res | #) -> k res
      (# | err #) -> pure (Left err)
    Just (CIOOp0 act) -> do
      r <- act
      case r of
        Right res -> k res
        Left err -> pure (Left err)
    _ -> do
      localFrame <- newIORef FEmpty
      eval' expr (EnvChild staticParent localFrame) k

{-# INLINE runApp1 #-}
runApp1 :: Env -> Int -> SExpr -> AppCache -> SExpr -> (SExpr -> IO EvalResult) -> IO EvalResult
runApp1 staticParent s1 expr cache !v1 k = do
  mC <- getCompiled staticParent [s1] expr cache
  case mC of
    Just (COp1 fn) -> case fn v1 of
      (# res | #) -> k res
      (# | err #) -> pure (Left err)
    Just (CIOOp1 fn) -> do
      r <- fn v1
      case r of
        Right res -> k res
        Left err -> pure (Left err)
    _ -> do
      localFrame <- newIORef (F1 s1 v1)
      eval' expr (EnvChild staticParent localFrame) k

{-# INLINE runApp2 #-}
runApp2 :: Env -> Int -> Int -> SExpr -> AppCache -> SExpr -> SExpr -> (SExpr -> IO EvalResult) -> IO EvalResult
runApp2 staticParent s1 s2 expr cache !v1 !v2 k = do
  mC <- getCompiled staticParent [s1, s2] expr cache
  case mC of
    Just (COp2 fn) -> case fn v1 v2 of
      (# res | #) -> k res
      (# | err #) -> pure (Left err)
    Just (COp2HO cexpr) -> case v1 of
      SOp (OpApp1 sp1 p1 e1 c1) -> do
        mFn <- getCompiled sp1 [p1] e1 c1
        case mFn of
          Just (COp1 fn1) -> case evalC2HO cexpr fn1 v1 v2 of
            (# res | #) -> k res
            (# | err #) -> pure (Left err)
          _ -> do
            localFrame <- newIORef (F2 s1 v1 s2 v2)
            eval' expr (EnvChild staticParent localFrame) k
      _ -> do
        localFrame <- newIORef (F2 s1 v1 s2 v2)
        eval' expr (EnvChild staticParent localFrame) k
    _ -> do
      localFrame <- newIORef (F2 s1 v1 s2 v2)
      eval' expr (EnvChild staticParent localFrame) k

{-# INLINE runApp3 #-}
runApp3 :: Env -> Int -> Int -> Int -> SExpr -> AppCache -> SExpr -> SExpr -> SExpr -> (SExpr -> IO EvalResult) -> IO EvalResult
runApp3 staticParent s1 s2 s3 expr cache !v1 !v2 !v3 k = do
  mC <- getCompiled staticParent [s1, s2, s3] expr cache
  case mC of
    Just (COp3 fn) -> case fn v1 v2 v3 of
      (# res | #) -> k res
      (# | err #) -> pure (Left err)
    Just (COp3HO cexpr) -> case v1 of
      SOp (OpApp2 sp2 p1 p2 e2 c2) -> do
        mFn <- getCompiled sp2 [p1, p2] e2 c2
        case mFn of
          Just (COp2 fn2) -> case evalC3HO cexpr fn2 v1 v2 v3 of
            (# res | #) -> k res
            (# | err #) -> pure (Left err)
          _ -> do
            localFrame <- newIORef (F3 s1 v1 s2 v2 s3 v3)
            eval' expr (EnvChild staticParent localFrame) k
      _ -> do
        localFrame <- newIORef (F3 s1 v1 s2 v2 s3 v3)
        eval' expr (EnvChild staticParent localFrame) k
    _ -> do
      localFrame <- newIORef (F3 s1 v1 s2 v2 s3 v3)
      eval' expr (EnvChild staticParent localFrame) k

runAppN :: Env -> [Int] -> SExpr -> AppCache -> [SExpr] -> (SExpr -> IO EvalResult) -> IO EvalResult
runAppN staticParent sids expr cache vals k = do
  mC <- getCompiled staticParent sids expr cache
  case mC of
    Just (COpN fn) -> case fn vals of
      (# res | #) -> k res
      (# | err #) -> pure (Left err)
    _ -> do
      let fd = foldl (\acc (sid, v) -> frameInsert sid v acc) FEmpty (zip sids vals)
      localFrame <- newIORef fd
      eval' expr (EnvChild staticParent localFrame) k

evalDirect# :: SExpr -> Env -> State# RealWorld -> (# State# RealWorld, FastRes #)
evalDirect# (SInt n) _ s = (# s, (# SInt n | | #) #)
evalDirect# (SNum n) _ s = (# s, (# SNum n | | #) #)
evalDirect# (SBool b) _ s = (# s, (# SBool b | | #) #)
evalDirect# SNil _ s = (# s, (# SNil | | #) #)
evalDirect# (SChar c) _ s = (# s, (# SChar c | | #) #)
evalDirect# (SSym (Sym sid txt)) env s =
  case lookupEnv# sid env s of
    (# s', (# | val #) #) -> (# s', (# val | | #) #)
    (# s', (# (# #) | #) #) -> (# s', (# | RuntimeError ("'" <> txt <> "' not found") | #) #)
evalDirect# (SPair (SSym (Sym sid txt)) (SPair l (SPair r SNil))) env s =
  case lookupEnv# sid env s of
    (# s', (# (# #) | #) #) -> (# s', (# | RuntimeError ("'" <> txt <> "' not found") | #) #)
    (# s', (# | SOp (OpBin b) #) #) ->
      case evalDirect# l env s' of
        (# s'', (# l' | | #) #) ->
          case evalDirect# r env s'' of
            (# s''', (# r' | | #) #) -> (# s''', applyBinDirect b l' r' #)
            other -> other
        other -> other
    (# s', (# | _ #) #) -> (# s', (# | | (# #) #) #)
evalDirect# _ _ s = (# s, (# | | (# #) #) #)

{-# INLINE evalFast #-}
evalFast :: SExpr -> Env -> (SExpr -> IO EvalResult) -> IO EvalResult
evalFast e env k = IO $ \s ->
  case evalDirect# e env s of
    (# s', (# v | | #) #) -> unIO (k v) s'
    (# s', (# | err | #) #) -> (# s', Left (tagErr e err) #)
    (# s', (# | | (# #) #) #) -> unIO (evalAndTag e env k) s'
  where
    tagErr (SPair (SSym (Sym _ fn)) _) err = addTraceFrame fn err
    tagErr _ err = err
    evalAndTag expr@(SPair (SSym (Sym _ fn)) _) ev cont = do
      r <- eval' expr ev cont
      case r of
        Left err -> pure (Left (addTraceFrame fn err))
        ok -> pure ok
    evalAndTag expr ev cont = eval' expr ev cont

{-# INLINE apply' #-}
apply' :: SExpr -> SExpr -> Env -> (SExpr -> IO EvalResult) -> IO EvalResult
apply' (SOp (Op f)) args env k = unEval (f args) env k
apply' (SOp (OpIO f)) args env k = unEval (f args) env k
apply' (SOp (OpVauCtor f)) args env k = unEval (f args) env k
apply' (SOp OpIf) args env k = case args of
  SPair cond (SPair t (SPair f SNil)) -> IO $ \s ->
    case evalDirect# cond env s of
      (# s', (# SBool False | | #) #) -> unIO (eval' f env k) s'
      (# s', (# _ | | #) #) -> unIO (eval' t env k) s'
      (# s', (# | err | #) #) -> (# s', Left err #)
      (# s', (# | | (# #) #) #) ->
        unIO
          ( eval' cond env $ \cond' ->
              case cond' of
                SBool False -> eval' f env k
                _ -> eval' t env k
          )
          s'
  _ -> arityErr 3 args
apply' (SOp OpBegin) args env k = go args
  where
    go SNil = k SNil
    go (SPair x SNil) = eval' x env k
    go (SPair x rest) = eval' x env (\_ -> go rest)
    go _ = pure $ Left $ TypeError "improper list"
apply' (SOp OpComptime) args env k = case args of
  SPair expr SNil -> eval' expr env k
  _ -> arityErr 1 args
apply' (SOp OpDef) args env k = case args of
  SPair (SSym (Sym sid _)) (SPair valExpr SNil) ->
    evalFast valExpr env $ \val ->
      if sid == underscoreId
        then k SNil
        else do
          atomicModifyIORef' (envFrame env) (\fd -> (frameInsert sid val fd, ()))
          bumpDefVersion sid
          k SNil
  SPair pat@(SPair _ _) (SPair valExpr SNil) ->
    evalFast valExpr env $ \val ->
      case matchDefPattern pat val of
        Left err -> pure (Left err)
        Right bindings -> do
          atomicModifyIORef' (envFrame env) $ \fd ->
            (foldl (\acc (sid, v) -> frameInsert sid v acc) fd bindings, ())
          mapM_ (bumpDefVersion . fst) bindings
          k SNil
  SPair SNil (SPair valExpr SNil) ->
    evalFast valExpr env $ \val ->
      case val of
        SNil -> k SNil
        _ -> pure $ Left $ TypeError $ "pattern mismatch: expected (), got " <> renderVal True val
  SPair sym (SPair _ SNil) ->
    pure $ Left $ TypeError $ renderVal True sym <> " not a symbol"
  _ -> arityErr 2 args
apply' (SOp OpCallCC) args env k = case args of
  SPair opExpr SNil ->
    evalFast opExpr env $ \op ->
      let cc = SOp (OpCont k)
       in case op of
            SOp (OpApp1 staticParent s1 expr _) -> do
              frameRef <- newIORef (if s1 == underscoreId then FEmpty else F1 s1 cc)
              eval' expr (EnvChild staticParent frameRef) k
            _ -> apply' op (SPair cc SNil) env k
  _ -> arityErr 1 args
apply' (SOp (OpCont k)) args env _ = case args of
  SPair a SNil -> evalFast a env k
  _ -> arityErr 1 args
apply' (SOp (OpEnv targetEnv)) args callerEnv k = case args of
  SPair astExpr SNil ->
    evalFast astExpr callerEnv $ \ast -> eval' ast targetEnv k
  _ -> arityErr 1 args
apply' (SOp OpProj1) args _ k = case args of
  SPair a SNil -> k a
  _ -> arityErr 1 args
apply' (SOp OpProjHead) args _ k = case args of
  SPair a _ -> k a
  SNil -> pure $ Left $ ArityError 2 0
  _ -> pure $ Left $ TypeError "improper list"
apply' (SOp OpProjTail) args _ k = case args of
  SPair _ b -> k b
  SNil -> pure $ Left $ ArityError 2 0
  _ -> pure $ Left $ TypeError "improper list"
apply' (SOp (OpBin b)) args env k = case args of
  SPair l (SPair r SNil) ->
    evalFast l env $ \l' ->
      evalFast r env $ \r' ->
        case applyBinDirect b l' r' of
          (# res | | #) -> k res
          (# | err | #) -> pure (Left err)
          (# | | (# #) #) -> pure (Left (RuntimeError "unexpected"))
  _ -> arityErr 2 args
apply' (SOp (OpApp0 staticParent expr cache)) args _ k = case args of
  SNil -> runApp0 staticParent expr cache k
  _ -> arityErr 0 args
apply' (SOp (OpApp1 staticParent s1 expr cache)) args callerEnv k = case args of
  SPair a1 SNil -> IO $ \s ->
    case evalDirect# a1 callerEnv s of
      (# s1', (# v1 | | #) #) -> unIO (runApp1 staticParent s1 expr cache v1 k) s1'
      (# s1', (# | err | #) #) -> (# s1', Left err #)
      (# s1', (# | | (# #) #) #) ->
        unIO (eval' a1 callerEnv $ \v1 -> runApp1 staticParent s1 expr cache v1 k) s1'
  _ -> arityErr 1 args
apply' (SOp (OpApp2 staticParent s1 s2 expr cache)) args callerEnv k = case args of
  SPair a1 (SPair a2 SNil) -> IO $ \s ->
    case evalDirect# a1 callerEnv s of
      (# s1', (# v1 | | #) #) ->
        case evalDirect# a2 callerEnv s1' of
          (# s2', (# v2 | | #) #) -> unIO (runApp2 staticParent s1 s2 expr cache v1 v2 k) s2'
          (# s2', (# | err | #) #) -> (# s2', Left err #)
          (# s2', (# | | (# #) #) #) ->
            unIO (eval' a2 callerEnv $ \v2 -> runApp2 staticParent s1 s2 expr cache v1 v2 k) s2'
      (# s1', (# | err | #) #) -> (# s1', Left err #)
      (# s1', (# | | (# #) #) #) ->
        unIO
          ( eval' a1 callerEnv $ \v1 ->
              evalFast a2 callerEnv $ \v2 -> runApp2 staticParent s1 s2 expr cache v1 v2 k
          )
          s1'
  _ -> arityErr 2 args
apply' (SOp (OpApp3 staticParent s1 s2 s3 expr cache)) args callerEnv k = case args of
  SPair a1 (SPair a2 (SPair a3 SNil)) -> IO $ \s ->
    case evalDirect# a1 callerEnv s of
      (# s1', (# v1 | | #) #) ->
        case evalDirect# a2 callerEnv s1' of
          (# s2', (# v2 | | #) #) ->
            case evalDirect# a3 callerEnv s2' of
              (# s3', (# v3 | | #) #) -> unIO (runApp3 staticParent s1 s2 s3 expr cache v1 v2 v3 k) s3'
              (# s3', (# | err | #) #) -> (# s3', Left err #)
              (# s3', (# | | (# #) #) #) ->
                unIO (eval' a3 callerEnv $ \v3 -> runApp3 staticParent s1 s2 s3 expr cache v1 v2 v3 k) s3'
          (# s2', (# | err | #) #) -> (# s2', Left err #)
          (# s2', (# | | (# #) #) #) ->
            unIO
              ( eval' a2 callerEnv $ \v2 ->
                  evalFast a3 callerEnv $ \v3 -> runApp3 staticParent s1 s2 s3 expr cache v1 v2 v3 k
              )
              s2'
      (# s1', (# | err | #) #) -> (# s1', Left err #)
      (# s1', (# | | (# #) #) #) ->
        unIO
          ( eval' a1 callerEnv $ \v1 ->
              evalFast a2 callerEnv $ \v2 ->
                evalFast a3 callerEnv $ \v3 -> runApp3 staticParent s1 s2 s3 expr cache v1 v2 v3 k
          )
          s1'
  _ -> arityErr 3 args
apply' (SOp (OpAppN staticParent sids expected expr cache)) args callerEnv k =
  evalArgsN args [] 0
  where
    evalArgsN SNil acc !got
      | got == expected = runAppN staticParent sids expr cache (reverse acc) k
      | otherwise = pure $ Left $ ArityError expected got
    evalArgsN (SPair a rest) acc !got =
      evalFast a callerEnv $ \v -> evalArgsN rest (v : acc) (got + 1)
    evalArgsN _ _ _ = pure $ Left $ TypeError "improper list"
apply' (SOp (OpVau staticParent spec mEnvName expr)) args env k =
  applyVau' staticParent spec mEnvName expr args env k
apply' (SThread mv) SNil _ k = do
  res <- readMVar mv
  case res of
    Left err -> pure (Left err)
    Right v -> k v
apply' (SThread _) args _ _ = arityErr 0 args
apply' op _ _ _ = pure $ Left $ TypeError $ renderVal True op <> " not an operative"

{-# INLINE apply #-}
apply :: SExpr -> SExpr -> Eval SExpr
apply op args = Eval $ \env k -> apply' op args env k

eval' :: SExpr -> Env -> (SExpr -> IO EvalResult) -> IO EvalResult
eval' (SSym (Sym sid txt)) env k = IO $ \s ->
  case lookupEnv# sid env s of
    (# s', (# | val #) #) -> unIO (k val) s'
    (# s', (# (# #) | #) #) -> (# s', Left (RuntimeError ("'" <> txt <> "' not found")) #)
eval' (SPair (SSym (Sym sid txt)) args) env k = IO $ \s ->
  case lookupEnv# sid env s of
    (# s', (# | op' #) #) ->
      case op' of
        SOp (Op _) -> unIO (applyAndTag txt op' args env k) s'
        SOp (OpIO _) -> unIO (applyAndTag txt op' args env k) s'
        SOp (OpBin _) -> unIO (applyAndTag txt op' args env k) s'
        _ -> unIO (apply' op' args env k) s'
    (# s', (# (# #) | #) #) -> (# s', Left (RuntimeError ("'" <> txt <> "' not found")) #)
  where
    applyAndTag fn op' a ev cont = do
      r <- apply' op' a ev cont
      case r of
        Left err -> pure (Left (addTraceFrame fn err))
        ok -> pure ok
eval' (SPair op args) env k =
  eval' op env $ \op' -> apply' op' args env k
eval' x _ k = k x

{-# INLINE eval #-}
eval :: SExpr -> Eval SExpr
eval x = Eval $ \env k -> eval' x env k

inspectFunctionIR :: SExpr -> IO (Either EvalError (Int, [(Int, Int)], CExpr, AppCache, Text))
inspectFunctionIR fn = case fn of
  SOp (OpApp1 sp s1 expr cache) -> go 1 sp [s1] expr cache
  SOp (OpApp2 sp s1 s2 expr cache) -> go 2 sp [s1, s2] expr cache
  SOp (OpApp3 sp s1 s2 s3 expr cache) -> go 3 sp [s1, s2, s3] expr cache
  SOp (OpAppN sp sids n expr cache) -> go n sp sids expr cache
  _ -> pure $ Left $ TypeError $ "llvm-ir!/llvm-compile! expects a lambda with 1+ fixed params, got " <> renderVal True fn
  where
    go arity sp params expr cache = do
      (depIds, mCexpr) <- compileCExpr sp params cache True expr
      case mCexpr of
        Nothing -> pure $ Left $ RuntimeError "function body is not eligible for pure CExpr specialization"
        Just cexpr -> case emitLLVMIR arity cexpr of
          Nothing -> pure $ Left $ RuntimeError "function body is not eligible for native i64 LLVM compilation"
          Just ir -> do
            symDeps <- mapM (\sid -> (,) sid <$> getSymVersion sid) depIds
            pure $ Right (arity, symDeps, cexpr, cache, ir)

getFunctionTier :: SExpr -> IO (Either EvalError SExpr)
getFunctionTier fn = case fn of
  SOp (OpApp0 _ _ c) -> readTier c
  SOp (OpApp1 _ _ _ c) -> readTier c
  SOp (OpApp2 _ _ _ _ c) -> readTier c
  SOp (OpApp3 _ _ _ _ _ c) -> readTier c
  SOp (OpAppN _ _ _ _ c) -> readTier c
  _ -> pure $ Right (mkSym "interpreted")
  where
    readTier cacheRef = do
      mEntry <- readIORef cacheRef
      case mEntry of
        Nothing -> pure $ Right (mkSym "uncompiled")
        Just entry -> do
          ok <- symDepsValid (ceSymDeps entry)
          if not ok
            then pure $ Right (mkSym "stale")
            else case (ceTier entry, ceCompiled entry) of
              (2, Just _) -> pure $ Right (mkSym "tier2-llvm")
              (1, Just _) -> pure $ Right (mkSym "tier1-haskell")
              (0, Just _) -> pure $ Right (mkSym "tier1-io")
              _ -> pure $ Right (mkSym "interpreted")
