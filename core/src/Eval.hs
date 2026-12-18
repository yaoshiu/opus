{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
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
  )
where

import Control.Concurrent.MVar (readMVar)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntSet as IntSet
import GHC.Exts
  ( Int (..),
    RealWorld,
    State#,
    addIntC#,
    mulIntMayOflo#,
    subIntC#,
    (*#),
    (<#),
    (==#),
  )
import GHC.IO (IO (..), unIO)
import SExpr
  ( AppCache,
    BinOp (..),
    Env (..),
    Eval (..),
    EvalError (..),
    EvalResult,
    FrameData (..),
    Op (..),
    PTree (..),
    ParamSpec (..),
    SExpr (..),
    Sym (..),
    envFrame,
    frameInsert,
    frameLookup,
    renderVal,
    underscoreId,
  )

runEval :: Env -> Eval SExpr -> IO EvalResult
runEval env m = unEval m env (pure . Right)

{-# INLINE lookupEnv# #-}
lookupEnv# :: Int -> Env -> State# RealWorld -> (# State# RealWorld, (# (# #) | SExpr #) #)
lookupEnv# !sid = go
  where
    go (EnvRoot ref) s =
      case unIO (readIORef ref) s of
        (# s', fd #) -> case frameLookup sid fd of
          Just v -> (# s', (# | v #) #)
          Nothing -> (# s', (# (# #) | #) #)
    go (EnvChild parent ref) s =
      case unIO (readIORef ref) s of
        (# s', fd #) -> case frameLookup sid fd of
          Just v -> (# s', (# | v #) #)
          Nothing -> go parent s'

lookupEnvIO :: Int -> Env -> IO (Maybe SExpr)
lookupEnvIO !sid env = IO $ \s ->
  case lookupEnv# sid env s of
    (# s', (# | v #) #) -> (# s', Just v #)
    (# s', (# (# #) | #) #) -> (# s', Nothing #)

countLen :: Int -> SExpr -> Either EvalError Int
countLen !n SNil = Right n
countLen !n (SPair _ t) = countLen (n + 1) t
countLen _ x = Left $ TypeError $ "invalid argument list, got " <> renderVal True x

-- ============================================================
-- Overflow-safe arithmetic & binary primitives
-- ============================================================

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
  | a == minBound && b == -1 = SNum (toInteger a `div` toInteger b)
  | otherwise = SInt (a `div` b)

{-# INLINE applyBin #-}
applyBin :: BinOp -> SExpr -> SExpr -> (# SExpr | EvalError #)
applyBin BAdd (SInt l) (SInt r) = (# addIntSafe l r | #)
applyBin BAdd (SNum l) (SNum r) = (# SNum (l + r) | #)
applyBin BAdd (SInt l) (SNum r) = (# SNum (toInteger l + r) | #)
applyBin BAdd (SNum l) (SInt r) = (# SNum (l + toInteger r) | #)
applyBin BAdd (SFloat l) (SFloat r) = (# SFloat (l + r) | #)
applyBin BAdd (SFloat l) (SInt r) = (# SFloat (l + fromIntegral r) | #)
applyBin BAdd (SInt l) (SFloat r) = (# SFloat (fromIntegral l + r) | #)
applyBin BAdd (SFloat l) (SNum r) = (# SFloat (l + fromInteger r) | #)
applyBin BAdd (SNum l) (SFloat r) = (# SFloat (fromInteger l + r) | #)
applyBin BSub (SInt l) (SInt r) = (# subIntSafe l r | #)
applyBin BSub (SNum l) (SNum r) = (# SNum (l - r) | #)
applyBin BSub (SInt l) (SNum r) = (# SNum (toInteger l - r) | #)
applyBin BSub (SNum l) (SInt r) = (# SNum (l - toInteger r) | #)
applyBin BSub (SFloat l) (SFloat r) = (# SFloat (l - r) | #)
applyBin BSub (SFloat l) (SInt r) = (# SFloat (l - fromIntegral r) | #)
applyBin BSub (SInt l) (SFloat r) = (# SFloat (fromIntegral l - r) | #)
applyBin BSub (SFloat l) (SNum r) = (# SFloat (l - fromInteger r) | #)
applyBin BSub (SNum l) (SFloat r) = (# SFloat (fromInteger l - r) | #)
applyBin BMul (SInt l) (SInt r) = (# mulIntSafe l r | #)
applyBin BMul (SNum l) (SNum r) = (# SNum (l * r) | #)
applyBin BMul (SInt l) (SNum r) = (# SNum (toInteger l * r) | #)
applyBin BMul (SNum l) (SInt r) = (# SNum (l * toInteger r) | #)
applyBin BMul (SFloat l) (SFloat r) = (# SFloat (l * r) | #)
applyBin BMul (SFloat l) (SInt r) = (# SFloat (l * fromIntegral r) | #)
applyBin BMul (SInt l) (SFloat r) = (# SFloat (fromIntegral l * r) | #)
applyBin BMul (SFloat l) (SNum r) = (# SFloat (l * fromInteger r) | #)
applyBin BMul (SNum l) (SFloat r) = (# SFloat (fromInteger l * r) | #)
applyBin BDiv (SInt l) (SInt r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# divIntSafe l r | #)
applyBin BDiv (SNum l) (SNum r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SNum (l `div` r) | #)
applyBin BDiv (SInt l) (SNum r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SNum (toInteger l `div` r) | #)
applyBin BDiv (SNum l) (SInt r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SNum (l `div` toInteger r) | #)
applyBin BDiv (SFloat l) (SFloat r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (l / r) | #)
applyBin BDiv (SFloat l) (SInt r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (l / fromIntegral r) | #)
applyBin BDiv (SInt l) (SFloat r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (fromIntegral l / r) | #)
applyBin BDiv (SFloat l) (SNum r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (l / fromInteger r) | #)
applyBin BDiv (SNum l) (SFloat r)
  | r == 0 = (# | RuntimeError "divide by zero" #)
  | otherwise = (# SFloat (fromInteger l / r) | #)
applyBin BCons a b = (# SPair a b | #)
applyBin BEq (SInt (I# l#)) (SInt (I# r#)) = (# SBool (case l# ==# r# of 1# -> True; _ -> False) | #)
applyBin BEq a b = (# SBool (a == b) | #)
applyBin BLt (SInt (I# l#)) (SInt (I# r#)) = (# SBool (case l# <# r# of 1# -> True; _ -> False) | #)
applyBin BLt (SNum l) (SNum r) = (# SBool (l < r) | #)
applyBin BLt (SInt l) (SNum r) = (# SBool (toInteger l < r) | #)
applyBin BLt (SNum l) (SInt r) = (# SBool (l < toInteger r) | #)
applyBin BLt (SFloat l) (SFloat r) = (# SBool (l < r) | #)
applyBin BLt (SFloat l) (SInt r) = (# SBool (l < fromIntegral r) | #)
applyBin BLt (SInt l) (SFloat r) = (# SBool (fromIntegral l < r) | #)
applyBin BLt (SFloat l) (SNum r) = (# SBool (l < fromInteger r) | #)
applyBin BLt (SNum l) (SFloat r) = (# SBool (fromInteger l < r) | #)
applyBin op l r =
  (# | TypeError $ "invalid operands for " <> binName op <> ": " <> renderVal True l <> ", " <> renderVal True r #)
  where
    binName BAdd = "+"
    binName BSub = "-"
    binName BMul = "*"
    binName BDiv = "/"
    binName BCons = "cons"
    binName BEq = "="
    binName BLt = "<"

-- ============================================================
-- Pattern binding
-- ============================================================

bindPTree :: PTree -> SExpr -> FrameData -> Either EvalError FrameData
bindPTree PWild _ !fd = Right fd
bindPTree (PSym sid) v !fd = Right (frameInsert sid v fd)
bindPTree PNil SNil !fd = Right fd
bindPTree PNil v _ = Left $ RuntimeError $ "pattern match failed: expected (), got " <> renderVal True v
bindPTree (PPair hp tp) (SPair hv tv) !fd = do
  fd' <- bindPTree hp hv fd
  bindPTree tp tv fd'
bindPTree (PPair _ _) v _ = Left $ RuntimeError $ "pattern match failed: expected pair, got " <> renderVal True v

bindParamSpec :: ParamSpec -> SExpr -> FrameData -> Either EvalError FrameData
bindParamSpec (PExact ps expected) args0 !fd0 = go ps args0 fd0
  where
    go [] SNil !fd = Right fd
    go (Just sid : rest) (SPair v t) !fd = go rest t (frameInsert sid v fd)
    go (Nothing : rest) (SPair _ t) !fd = go rest t fd
    go _ _ _ = case countLen 0 args0 of
      Right got -> Left (ArityError expected got)
      Left err -> Left err
bindParamSpec (PVar ps minArity mRest) args0 !fd0 = go ps args0 fd0
  where
    go [] rest !fd = Right $ case mRest of
      Just sid -> frameInsert sid rest fd
      Nothing -> fd
    go (Just sid : more) (SPair v t) !fd = go more t (frameInsert sid v fd)
    go (Nothing : more) (SPair _ t) !fd = go more t fd
    go _ _ _ = case countLen 0 args0 of
      Right got -> Left (ArityError minArity got)
      Left err -> Left err
bindParamSpec (PTreeSpec pt) args !fd = bindPTree pt args fd

-- ============================================================
-- General $vau macro expansion cache (zero hardcoded macro names!)
-- ============================================================

collectPatSyms :: SExpr -> IntSet.IntSet -> IntSet.IntSet
collectPatSyms (SSym (Sym sid _)) acc
  | sid == underscoreId = acc
  | otherwise = IntSet.insert sid acc
collectPatSyms (SPair h t) acc = collectPatSyms t (collectPatSyms h acc)
collectPatSyms _ acc = acc

tryExpandVau :: Env -> ParamSpec -> Int -> SExpr -> SExpr -> IO (Maybe SExpr)
tryExpandVau vEnv vSpec envSid vBody rawArgs = do
  case bindParamSpec vSpec rawArgs FEmpty of
    Left _ -> pure Nothing
    Right fd -> do
      capturedRef <- newIORef (Nothing :: Maybe SExpr)
      sentinelRef <- newIORef SNil
      multiRef <- newIORef False
      let dummyEnv = SOp $ Op $ \callArgs -> Eval $ \ev k -> case callArgs of
            SPair exprArg SNil ->
              eval' exprArg ev $ \astVal -> do
                prev <- readIORef capturedRef
                case prev of
                  Nothing -> do
                    writeIORef capturedRef (Just astVal)
                    k (SRef sentinelRef)
                  Just _ -> do
                    writeIORef multiRef True
                    pure (Left (RuntimeError "multi-env"))
            _ -> pure (Left (RuntimeError "bad-env"))
      localFrame <- newIORef (frameInsert envSid dummyEnv fd)
      let callEnv = EnvChild vEnv localFrame
      res <- eval' vBody callEnv (pure . Right)
      multi <- readIORef multiRef
      cap <- readIORef capturedRef
      case (multi, res, cap) of
        (False, Right (SRef r), Just expanded) | r == sentinelRef -> pure (Just expanded)
        _ -> pure Nothing

expandMacros :: Env -> IntSet.IntSet -> SExpr -> IO SExpr
expandMacros staticEnv = go 0
  where
    go :: Int -> IntSet.IntSet -> SExpr -> IO SExpr
    go !depth _ e | depth > 32 = pure e
    go !depth bound e@(SPair (SSym (Sym sid txt)) args)
      | IntSet.member sid bound = SPair (SSym (Sym sid txt)) <$> goList depth bound args
      | txt == "$quote" = pure e
      | txt == "$if" = SPair (SSym (Sym sid txt)) <$> goList depth bound args
      | txt == "$begin" = SPair (SSym (Sym sid txt)) <$> goBegin depth bound args
      | txt == "$vau" = case args of
          SPair ptree (SPair eparam (SPair vbody SNil)) -> do
            let bound' = collectPatSyms eparam (collectPatSyms ptree bound)
            vbody' <- go (depth + 1) bound' vbody
            pure (SPair (SSym (Sym sid txt)) (SPair ptree (SPair eparam (SPair vbody' SNil))))
          _ -> pure e
      | otherwise = do
          mVal <- lookupEnvIO sid staticEnv
          case mVal of
            Just (SOp (OpVau vEnv vSpec (Just envSid) vBody)) -> do
              mExp <- tryExpandVau vEnv vSpec envSid vBody args
              case mExp of
                Just expanded -> go (depth + 1) bound expanded
                Nothing -> pure e
            Just (SOp (OpVau _ _ Nothing _)) -> pure e
            Just (SOp OpProj1) -> pure e
            Just (SOp OpProjHead) -> pure e
            Just (SOp OpProjTail) -> pure e
            Just (SOp OpDef) -> case args of
              SPair lhs@(SSym _) (SPair rhs SNil) -> do
                rhs' <- go (depth + 1) bound rhs
                pure (SPair (SSym (Sym sid txt)) (SPair lhs (SPair rhs' SNil)))
              _ -> pure e
            _ -> SPair (SSym (Sym sid txt)) <$> goList depth bound args
    go !depth bound e@(SPair (SOp (OpVau vEnv vSpec (Just envSid) vBody)) args) = do
      mExp <- tryExpandVau vEnv vSpec envSid vBody args
      case mExp of
        Just expanded -> go (depth + 1) bound expanded
        Nothing -> pure e
    go _ _ e@(SPair (SOp (OpVau _ _ Nothing _)) _) = pure e
    go _ _ e@(SPair (SOp OpProj1) _) = pure e
    go _ _ e@(SPair (SOp OpProjHead) _) = pure e
    go _ _ e@(SPair (SOp OpProjTail) _) = pure e
    go !depth bound (SPair op@(SOp (OpVauCtor _)) (SPair ptree (SPair eparam (SPair vbody SNil)))) = do
      let bound' = collectPatSyms eparam (collectPatSyms ptree bound)
      vbody' <- go (depth + 1) bound' vbody
      pure (SPair op (SPair ptree (SPair eparam (SPair vbody' SNil))))
    go !depth bound (SPair op@(SOp OpBegin) args) =
      SPair op <$> goBegin depth bound args
    go !depth bound (SPair (SOp OpDef) (SPair lhs (SPair rhs SNil))) = do
      rhs' <- go (depth + 1) bound rhs
      pure (SPair (SOp OpDef) (SPair lhs (SPair rhs' SNil)))
    go !depth bound (SPair h t) = do
      h' <- go depth bound h
      t' <- goList depth bound t
      pure (SPair h' t')
    go _ _ atom = pure atom

    goList :: Int -> IntSet.IntSet -> SExpr -> IO SExpr
    goList !depth bound (SPair h t) = do
      h' <- go depth bound h
      t' <- goList depth bound t
      pure (SPair h' t')
    goList _ _ SNil = pure SNil
    goList !depth bound other = go depth bound other

    goBegin :: Int -> IntSet.IntSet -> SExpr -> IO SExpr
    goBegin !depth bound (SPair h t) = do
      h' <- go depth bound h
      let bound' = case h' of
            SPair (SOp OpDef) (SPair (SSym (Sym s _)) _) -> IntSet.insert s bound
            SPair (SSym (Sym _ "$define!")) (SPair (SSym (Sym s _)) _) -> IntSet.insert s bound
            _ -> bound
      t' <- goBegin depth bound' t
      pure (SPair h' t')
    goBegin _ _ SNil = pure SNil
    goBegin !depth bound other = go depth bound other

{-# INLINE getExpandedBody #-}
getExpandedBody :: Env -> [Int] -> SExpr -> AppCache -> IO SExpr
getExpandedBody staticEnv paramIds body cache = do
  mCached <- readIORef cache
  case mCached of
    Just body' -> pure body'
    Nothing -> do
      body' <- expandMacros staticEnv (IntSet.fromList paramIds) body
      writeIORef cache (Just body')
      pure body'

-- ============================================================
-- Core CPS Evaluator (O(1) stack on tail calls!)
-- ============================================================

{-# INLINE evalFast #-}
evalFast :: SExpr -> Env -> (SExpr -> IO EvalResult) -> IO EvalResult
evalFast expr env k = eval' expr env $ \val -> case val of
  SThread mv -> do
    r <- readMVar mv
    case r of
      Left err -> pure (Left err)
      Right v -> k v
  _ -> k val

evalArgList :: SExpr -> Env -> ([SExpr] -> IO EvalResult) -> IO EvalResult
evalArgList SNil _ k = k []
evalArgList (SPair h t) env k =
  evalFast h env $ \hv ->
    evalArgList t env $ \tv ->
      k (hv : tv)
evalArgList bad _ _ = pure $ Left $ TypeError $ "invalid argument list: " <> renderVal True bad

bindMany :: [(Int, SExpr)] -> FrameData -> FrameData
bindMany [] !fd = fd
bindMany ((s, v) : rest) !fd = bindMany rest (frameInsert s v fd)

apply' :: SExpr -> SExpr -> Env -> (SExpr -> IO EvalResult) -> IO EvalResult
apply' (SOp OpIf) args env k = case args of
  SPair cond (SPair tExpr (SPair fExpr SNil)) ->
    evalFast cond env $ \cv ->
      case cv of
        SBool False -> eval' fExpr env k
        _ -> eval' tExpr env k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 3 n
    Left err -> err
apply' (SOp OpBegin) args env k = go args
  where
    go SNil = k SNil
    go (SPair expr SNil) = eval' expr env k
    go (SPair expr rest) = evalFast expr env $ \_ -> go rest
    go bad = pure $ Left $ TypeError $ "$begin expects a list, got " <> renderVal True bad
apply' (SOp OpDef) args env k = case args of
  SPair (SSym (Sym sid _)) (SPair valExpr SNil) ->
    evalFast valExpr env $ \v -> do
      let frameRef = envFrame env
      atomicModifyIORef' frameRef (\fd -> (frameInsert sid v fd, ()))
      k SNil
  SPair pat (SPair valExpr SNil) ->
    evalFast valExpr env $ \v ->
      let goBind (SSym (Sym sid _)) val | sid /= underscoreId = do
            atomicModifyIORef' (envFrame env) (\fd -> (frameInsert sid val fd, ()))
            pure (Right ())
          goBind (SSym _) _ = pure (Right ())
          goBind SNil SNil = pure (Right ())
          goBind (SPair ph pt) (SPair vh vt) = do
            r1 <- goBind ph vh
            case r1 of
              Left e -> pure (Left e)
              Right () -> goBind pt vt
          goBind p val = pure $ Left $ RuntimeError $ "$define! pattern mismatch: " <> renderVal True p <> " vs " <> renderVal True val
       in do
            r <- goBind pat v
            case r of
              Left err -> pure (Left err)
              Right () -> k SNil
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 2 n
    Left err -> err
apply' (SOp OpComptime) args env k = case args of
  SPair expr SNil -> eval' expr env k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp OpCallCC) args env k = case args of
  SPair fnExpr SNil ->
    evalFast fnExpr env $ \fnVal ->
      apply' fnVal (SPair (SOp (OpCont k)) SNil) env k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp (OpCont savedK)) args env _ = case args of
  SPair valExpr SNil -> evalFast valExpr env savedK
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp (OpEnv targetEnv)) args env k = case args of
  SPair exprArg SNil -> evalFast exprArg env $ \ast -> eval' ast targetEnv k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp OpProj1) args _ k = case args of
  SPair x SNil -> k x
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp OpProjHead) args _ k = case args of
  SPair h _ -> k h
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp OpProjTail) args _ k = case args of
  SPair _ t -> k t
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp (OpBin bop)) args env k = case args of
  SPair a (SPair b SNil) ->
    evalFast a env $ \av ->
      evalFast b env $ \bv ->
        case applyBin bop av bv of
          (# res | #) -> k res
          (# | err #) -> pure (Left err)
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 2 n
    Left err -> err
apply' (SOp (Op f)) args env k = unEval (f args) env k
apply' (SOp (OpIO f)) args env k = unEval (f args) env k
apply' (SOp (OpVauCtor f)) args env k = unEval (f args) env k
apply' (SOp (OpVau staticParent spec mEnvSid body)) args callerEnv k =
  case bindParamSpec spec args FEmpty of
    Left err -> pure (Left err)
    Right fd -> do
      let fd' = case mEnvSid of
            Just esid -> frameInsert esid (SOp (OpEnv callerEnv)) fd
            Nothing -> fd
      localFrame <- newIORef fd'
      eval' body (EnvChild staticParent localFrame) k
apply' (SOp (OpApp0 staticParent body cache)) args _ k = case args of
  SNil -> do
    body' <- getExpandedBody staticParent [] body cache
    localFrame <- newIORef FEmpty
    eval' body' (EnvChild staticParent localFrame) k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 0 n
    Left err -> err
apply' (SOp (OpApp1 staticParent s1 body cache)) args callerEnv k = case args of
  SPair a1 SNil ->
    evalFast a1 callerEnv $ \v1 -> do
      body' <- getExpandedBody staticParent [s1] body cache
      localFrame <- newIORef (F1 s1 v1)
      eval' body' (EnvChild staticParent localFrame) k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 1 n
    Left err -> err
apply' (SOp (OpApp2 staticParent s1 s2 body cache)) args callerEnv k = case args of
  SPair a1 (SPair a2 SNil) ->
    evalFast a1 callerEnv $ \v1 ->
      evalFast a2 callerEnv $ \v2 -> do
        body' <- getExpandedBody staticParent [s1, s2] body cache
        localFrame <- newIORef (F2 s1 v1 s2 v2)
        eval' body' (EnvChild staticParent localFrame) k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 2 n
    Left err -> err
apply' (SOp (OpApp3 staticParent s1 s2 s3 body cache)) args callerEnv k = case args of
  SPair a1 (SPair a2 (SPair a3 SNil)) ->
    evalFast a1 callerEnv $ \v1 ->
      evalFast a2 callerEnv $ \v2 ->
        evalFast a3 callerEnv $ \v3 -> do
          body' <- getExpandedBody staticParent [s1, s2, s3] body cache
          localFrame <- newIORef (F3 s1 v1 s2 v2 s3 v3)
          eval' body' (EnvChild staticParent localFrame) k
  _ -> pure $ Left $ case countLen 0 args of
    Right n -> ArityError 3 n
    Left err -> err
apply' (SOp (OpAppN staticParent sids expected body cache)) args callerEnv k =
  evalArgList args callerEnv $ \vals ->
    if length vals /= expected
      then pure (Left (ArityError expected (length vals)))
      else do
        body' <- getExpandedBody staticParent sids body cache
        localFrame <- newIORef (bindMany (zip sids vals) FEmpty)
        eval' body' (EnvChild staticParent localFrame) k
apply' (SThread mv) args env k = do
  r <- readMVar mv
  case r of
    Left err -> pure (Left err)
    Right fnVal -> apply' fnVal args env k
apply' other _ _ _ =
  pure $ Left $ TypeError $ "cannot apply non-operator: " <> renderVal True other

apply :: SExpr -> SExpr -> Eval SExpr
apply op args = Eval $ \env k -> apply' op args env k

eval' :: SExpr -> Env -> (SExpr -> IO EvalResult) -> IO EvalResult
eval' (SSym (Sym sid txt)) env k = IO $ \s ->
  case lookupEnv# sid env s of
    (# s', (# | val #) #) -> unIO (k val) s'
    (# s', (# (# #) | #) #) -> (# s', Left (RuntimeError ("'" <> txt <> "' not found")) #)
eval' (SPair (SSym (Sym sid txt)) args) env k = IO $ \s ->
  case lookupEnv# sid env s of
    (# s', (# | op' #) #) -> unIO (apply' op' args env k) s'
    (# s', (# (# #) | #) #) -> (# s', Left (RuntimeError ("'" <> txt <> "' not found")) #)
eval' (SPair op args) env k =
  eval' op env $ \op' -> apply' op' args env k
eval' x _ k = k x

{-# INLINE eval #-}
eval :: SExpr -> Eval SExpr
eval x = Eval $ \env k -> eval' x env k
