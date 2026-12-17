{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}

module PartialEval
  ( partialEval,
  )
where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.Text (Text)
import qualified Data.Text as T
import Eval (apply, eval, lookupEnvIO, runEval, tryMacroExpand)
import SExpr
  ( BinOp (..),
    Env (..),
    Op (..),
    PTree (..),
    ParamSpec (..),
    SExpr (..),
    Sym (..),
    envFrame,
    frameLookup,
    mkSym,
  )

-- | Binding-time / Effect-tracked value during partial evaluation:
--   Static v               : pure compile-time known value (untainted)
--   StaticSym v symAst     : pure compile-time known value (e.g. pure Op) that reifies cleanly as its symbol
--   StaticLambda e l p b s : immutable local lambda defined in the same $begin block
--   StaticEnv e l escRef   : compile-time first-class caller environment for arbitrary $vau partial evaluation
--   Dynamic ast            : IO-tainted or runtime-dependent residual Opus AST
data PEVal
  = Static !SExpr
  | StaticSym !SExpr !SExpr
  | StaticLambda !Env !LocalMap ![Sym] !SExpr !SExpr
  | StaticEnv !Env !LocalMap !(IORef Bool)
  | Dynamic !SExpr

type LocalMap = IntMap.IntMap PEVal

-- | Fuel budget prevents non-terminating pure code from hanging partial evaluation.
type FuelRef = IORef Int

consumeFuel :: FuelRef -> IO Bool
consumeFuel fuelRef = do
  n <- readIORef fuelRef
  if n <= 0
    then pure False
    else do
      modifyIORef' fuelRef (\x -> x - 1)
      pure True

-- | Convert a PEVal back into a valid executable Opus AST expression.
-- Marks StaticEnv as escaped if it ever needs to be reified into residual code.
reifyIO :: PEVal -> IO SExpr
reifyIO (Dynamic ast) = pure ast
reifyIO (Static v) = pure (quoteVal v)
reifyIO (StaticSym _ symAst) = pure symAst
reifyIO (StaticLambda _ _ _ _ symAst) = pure symAst
reifyIO (StaticEnv _ _ escRef) = do
  writeIORef escRef True
  pure (listToSExpr [mkSym "env"])

getStatic :: PEVal -> Maybe SExpr
getStatic (Static v) = Just v
getStatic (StaticSym v _) = Just v
getStatic _ = Nothing

quoteVal :: SExpr -> SExpr
quoteVal v@(SInt _) = v
quoteVal v@(SNum _) = v
quoteVal v@(SFloat _) = v
quoteVal v@(SBool _) = v
quoteVal v@(SChar _) = v
quoteVal v@(SText _) = v
quoteVal SNil = SNil
quoteVal v = SPair (mkSym "$quote") (SPair v SNil)

listToSExpr :: [SExpr] -> SExpr
listToSExpr = foldr SPair SNil

sexprToList :: SExpr -> Maybe [SExpr]
sexprToList SNil = Just []
sexprToList (SPair h t) = (h :) <$> sexprToList t
sexprToList _ = Nothing

-- | Collect symbols mutated by $set! or defined more than once, so they cannot be treated as immutable constants.
collectMutableSyms :: SExpr -> IntSet.IntSet
collectMutableSyms root =
  let (setSyms, defCounts) = go root (IntSet.empty, IntMap.empty)
      multiDefs = IntMap.keysSet (IntMap.filter (> (1 :: Int)) defCounts)
   in IntSet.union setSyms multiDefs
  where
    go (SPair (SSym (Sym _ "$set!")) (SPair (SSym (Sym sid _)) rest)) (s, d) =
      go rest (IntSet.insert sid s, d)
    go (SPair (SSym (Sym _ "$define!")) (SPair (SSym (Sym sid _)) rest)) (s, d) =
      go rest (s, IntMap.insertWith (+) sid 1 d)
    go (SPair (SSym (Sym _ "$defn!")) (SPair (SSym (Sym sid _)) rest)) (s, d) =
      go rest (s, IntMap.insertWith (+) sid 1 d)
    go (SPair h t) acc = go t (go h acc)
    go _ acc = acc

-- | Collect all symbol IDs bound in a parameter tree (for $lambda body PE).
collectParamIds :: SExpr -> [Int]
collectParamIds SNil = []
collectParamIds (SSym (Sym sid txt))
  | txt == "_" = []
  | otherwise = [sid]
collectParamIds (SPair a b) = collectParamIds a ++ collectParamIds b
collectParamIds _ = []

extractParamSyms :: SExpr -> Maybe [Sym]
extractParamSyms SNil = Just []
extractParamSyms (SPair (SSym s) rest) = (s :) <$> extractParamSyms rest
extractParamSyms _ = Nothing

-- | Bind raw unevaluated argument ASTs according to a $vau's ParamSpec as Static values.
bindParamSpec :: ParamSpec -> SExpr -> LocalMap -> Maybe LocalMap
bindParamSpec (PExact params _) args loc0 = go params args loc0
  where
    go [] SNil !m = Just m
    go (mSid : ps) (SPair a rest) !m =
      let !m' = case mSid of
            Just sid -> IntMap.insert sid (Static a) m
            Nothing -> m
       in go ps rest m'
    go _ _ _ = Nothing
bindParamSpec (PVar params _ mRest) args loc0 = go params args loc0
  where
    go [] rest !m = Just $ case mRest of
      Just rsid -> IntMap.insert rsid (Static rest) m
      Nothing -> m
    go (mSid : ps) (SPair a rest) !m =
      let !m' = case mSid of
            Just sid -> IntMap.insert sid (Static a) m
            Nothing -> m
       in go ps rest m'
    go _ _ _ = Nothing
bindParamSpec (PTreeSpec ptree) args loc0 = bindPTree ptree args loc0
  where
    bindPTree PWild _ !m = Just m
    bindPTree (PSym sid) v !m = Just (IntMap.insert sid (Static v) m)
    bindPTree PNil SNil !m = Just m
    bindPTree (PPair p1 p2) (SPair v1 v2) !m = do
      m1 <- bindPTree p1 v1 m
      bindPTree p2 v2 m1
    bindPTree _ _ _ = Nothing

-- | Run tag-based effect-tracked partial evaluation on an Opus AST in the given environment.
-- Only native IO/state primitives carry an effect tag (OpIO/OpDef/OpSet/OpCallCC);
-- taint propagates strictly through values and calls — zero naming heuristics!
partialEval :: Env -> SExpr -> IO SExpr
partialEval env ast = do
  fuelRef <- newIORef 100000
  let mutableSet = collectMutableSyms ast
      mutLocs = IntMap.fromList [(sid, Dynamic (mkSym "_")) | sid <- IntSet.toList mutableSet]
  res <- peExpr fuelRef mutableSet env mutLocs 0 ast
  reifyIO res

peExpr :: FuelRef -> IntSet.IntSet -> Env -> LocalMap -> Int -> SExpr -> IO PEVal
peExpr _ _ _ _ _ v@(SInt _) = pure (Static v)
peExpr _ _ _ _ _ v@(SNum _) = pure (Static v)
peExpr _ _ _ _ _ v@(SFloat _) = pure (Static v)
peExpr _ _ _ _ _ v@(SBool _) = pure (Static v)
peExpr _ _ _ _ _ SNil = pure (Static SNil)
peExpr _ _ _ _ _ v@(SChar _) = pure (Static v)
peExpr _ _ _ _ _ v@(SText _) = pure (Static v)
peExpr _ _ _ _ _ v@(SOp _) = pure (Static v)
peExpr _ _ env locals _ sym@(SSym (Sym sid _)) =
  case IntMap.lookup sid locals of
    Just pv@(Static _) -> pure pv
    Just pv@(StaticSym _ _) -> pure pv
    Just pv@(StaticLambda _ _ _ _ _) -> pure pv
    Just pv@(StaticEnv _ _ _) -> pure pv
    Just (Dynamic d) -> pure (Dynamic (case d of SSym (Sym _ "_") -> sym; _ -> d))
    Nothing -> do
      mVal <- lookupEnvIO sid env
      case mVal of
        Just v@(SInt _) -> pure (Static v)
        Just v@(SNum _) -> pure (Static v)
        Just v@(SFloat _) -> pure (Static v)
        Just v@(SBool _) -> pure (Static v)
        Just SNil -> pure (Static SNil)
        Just v@(SChar _) -> pure (Static v)
        Just v@(SText _) -> pure (Static v)
        Just (SPair (SChar c) rest) -> pure (Static (SPair (SChar c) rest))
        Just v@(SOp _) -> pure (StaticSym v sym)
        -- Mutable / IO runtime handles (SThread, SChan, SMVar, SRef, SVec, SDict) stay Dynamic
        _ -> pure (Dynamic sym)
peExpr fuelRef muts env locals !depth expr@(SPair headExpr argsExpr)
  | depth > 256 = pure (Dynamic expr)
  | otherwise = do
      ok <- consumeFuel fuelRef
      if not ok
        then pure (Dynamic expr)
        else case headExpr of
          SSym (Sym sid txt) ->
            case IntMap.lookup sid locals of
              -- Compile-time first-class environment call: (env astExpr) inside a $vau!
              Just (StaticEnv cEnv cLocs escRef) ->
                peEnvCall fuelRef muts env locals depth cEnv cLocs escRef argsExpr expr
              Just (StaticLambda lamEnv lamLocs paramSyms body _) ->
                peLocalLambdaCall fuelRef muts env locals depth headExpr lamEnv lamLocs paramSyms body argsExpr
              Just (Static opVal@(SOp _)) ->
                peDispatch fuelRef muts env locals depth headExpr txt opVal argsExpr expr
              Just (StaticSym opVal@(SOp _) _) ->
                peDispatch fuelRef muts env locals depth headExpr txt opVal argsExpr expr
              Just _ -> peCallResidual fuelRef muts env locals depth headExpr argsExpr
              Nothing -> do
                mOp <- lookupEnvIO sid env
                case mOp of
                  Just opVal -> peDispatch fuelRef muts env locals depth headExpr txt opVal argsExpr expr
                  Nothing -> peCallResidual fuelRef muts env locals depth headExpr argsExpr
          SOp (OpEnv targetEnv) -> do
            escRef <- newIORef False
            peEnvCall fuelRef muts env locals depth targetEnv IntMap.empty escRef argsExpr expr
          SOp op ->
            peDispatch fuelRef muts env locals depth headExpr "" (SOp op) argsExpr expr
          -- Immediately-invoked lambda (IIFE): (($lambda (...) body) e1 e2 ...) or ((wrap ($vau (...) _ body)) e1 e2 ...)
          SPair lamHead (SPair lamParams (SPair lamBody SNil)) ->
            peIIFE fuelRef muts env locals depth lamHead lamParams lamBody argsExpr expr
          SPair (SSym (Sym _ "wrap")) (SPair (SPair (SSym (Sym _ "$vau")) (SPair lamParams (SPair _ (SPair lamBody SNil)))) SNil) ->
            peIIFEDirect fuelRef muts env locals depth lamParams lamBody argsExpr expr
          _ -> do
            pHead <- peExpr fuelRef muts env locals (depth + 1) headExpr
            case pHead of
              Static opVal@(SOp _) ->
                peDispatch fuelRef muts env locals depth headExpr "" opVal argsExpr expr
              StaticSym opVal@(SOp _) _ ->
                peDispatch fuelRef muts env locals depth headExpr "" opVal argsExpr expr
              _ -> do
                hAst <- reifyIO pHead
                peCallResidual fuelRef muts env locals depth hAst argsExpr
peExpr _ _ _ _ _ other = pure (Dynamic other)

-- | Partially evaluate an environment evaluation call `(env astExpr)` inside a $vau!
peEnvCall ::
  FuelRef ->
  IntSet.IntSet ->
  Env ->
  LocalMap ->
  Int ->
  Env ->
  LocalMap ->
  IORef Bool ->
  SExpr ->
  SExpr ->
  IO PEVal
peEnvCall fuelRef muts env locals depth cEnv cLocs escRef argsExpr origExpr =
  case argsExpr of
    SPair astExpr SNil -> do
      pAst <- peExpr fuelRef muts env locals (depth + 1) astExpr
      case getStatic pAst of
        Just targetAst ->
          -- Evaluate the target AST in the caller's compile-time environment!
          peExpr fuelRef muts cEnv cLocs (depth + 1) targetAst
        Nothing -> do
          -- The AST to evaluate itself depends on runtime/IO values: stop expanding this $vau!
          writeIORef escRef True
          pure (Dynamic origExpr)
    _ -> do
      writeIORef escRef True
      pure (Dynamic origExpr)

peCallResidual :: FuelRef -> IntSet.IntSet -> Env -> LocalMap -> Int -> SExpr -> SExpr -> IO PEVal
peCallResidual fuelRef muts env locals depth headExpr argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure (Dynamic (SPair headExpr argsExpr))
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef muts env locals (depth + 1)) argList
      argAsts <- mapM (reifyPE fuelRef (depth + 1)) peArgs
      pure $ Dynamic (SPair headExpr (listToSExpr argAsts))

peDispatch ::
  FuelRef ->
  IntSet.IntSet ->
  Env ->
  LocalMap ->
  Int ->
  SExpr ->
  Text ->
  SExpr ->
  SExpr ->
  SExpr ->
  IO PEVal
peDispatch fuelRef muts env locals depth headExpr name opVal argsExpr origExpr = case opVal of
  -- Tagged IO / control-effect primitives: NEVER execute at compile time, only partially evaluate args!
  SOp (OpIO _) -> peCallResidual fuelRef muts env locals depth headExpr argsExpr
  SOp OpCallCC -> peCallResidual fuelRef muts env locals depth headExpr argsExpr
  SOp (OpCont _) -> peCallResidual fuelRef muts env locals depth headExpr argsExpr

  -- $vau literal constructor: partially evaluate body with params & envParam marked Dynamic!
  SOp (OpVauCtor _) -> case argsExpr of
    SPair params (SPair envParam (SPair body SNil)) -> do
      let boundIds = collectParamIds params ++ collectParamIds envParam
          bodyLocs = foldl (\m sid -> IntMap.insert sid (Dynamic (mkSym "_")) m) locals boundIds
      pBody <- peExpr fuelRef muts env bodyLocs (depth + 1) body
      bodyAst <- reifyIO pBody
      pure $ Dynamic (listToSExpr [mkSym "$vau", params, envParam, bodyAst])
    _ -> pure (Dynamic origExpr)

  -- First-class environment value bound in scope (e.g. raw-root! used by car/cdr):
  SOp (OpEnv targetEnv) -> do
    escRef <- newIORef False
    peEnvCall fuelRef muts env locals depth targetEnv IntMap.empty escRef argsExpr origExpr

  -- $if: eliminate dead branch when condition is Static, and simplify redundant boolean wrappers in condition!
  SOp OpIf -> case argsExpr of
    SPair c (SPair t (SPair f SNil)) -> do
      pc <- peExpr fuelRef muts env locals (depth + 1) c
      case getStatic pc of
        Just (SBool False) -> peExpr fuelRef muts env locals (depth + 1) f
        Just _ -> peExpr fuelRef muts env locals (depth + 1) t
        Nothing -> do
          cAst <- stripCondBool <$> reifyIO pc
          pt <- peExpr fuelRef muts env locals (depth + 1) t
          pf <- peExpr fuelRef muts env locals (depth + 1) f
          tAst <- reifyIO pt
          fAst <- reifyIO pf
          pure $ Dynamic (listToSExpr [mkSym "$if", cAst, tAst, fAst])
    _ -> pure (Dynamic origExpr)

  -- $comptime!: explicitly authorized compile-time evaluation (including IO), frozen as a pure Static constant!
  SOp OpComptime -> case argsExpr of
    SPair inner SNil -> do
      pInner <- peExpr fuelRef muts env locals (depth + 1) inner
      innerAst <- reifyIO pInner
      res <- runEval env (eval innerAst)
      case res of
        Right v -> pure (Static v)
        Left _ -> pure (Dynamic innerAst)
    _ -> pure (Dynamic origExpr)

  -- $begin: drop pure discarded statements, propagate immutable local $define!s, flatten nested $begin!
  SOp OpBegin -> case sexprToList argsExpr of
    Nothing -> pure (Dynamic origExpr)
    Just [] -> pure (Static SNil)
    Just stmts -> peBegin fuelRef muts env locals depth stmts

  -- $define! / $set!: preserve side effect, partially evaluate RHS!
  SOp OpDef -> case argsExpr of
    SPair lhs (SPair rhs SNil) -> do
      prhs <- peExpr fuelRef muts env locals (depth + 1) rhs
      rhsAst <- reifyIO prhs
      pure $ Dynamic (listToSExpr [mkSym "$define!", lhs, rhsAst])
    _ -> pure (Dynamic origExpr)
  SOp OpSet -> case argsExpr of
    SPair lhs (SPair rhs SNil) -> do
      prhs <- peExpr fuelRef muts env locals (depth + 1) rhs
      rhsAst <- reifyIO prhs
      pure $ Dynamic (listToSExpr [mkSym "$set!", lhs, rhsAst])
    _ -> pure (Dynamic origExpr)

  -- Pure binary primitives (+, -, *, /, cons, =, <)
  SOp (OpBin b) -> case argsExpr of
    SPair l (SPair r SNil) -> do
      pl <- peExpr fuelRef muts env locals (depth + 1) l
      pr <- peExpr fuelRef muts env locals (depth + 1) r
      case (getStatic pl, getStatic pr) of
        (Just vl, Just vr) -> do
          res <- runEval env (apply (SOp (OpBin b)) (listToSExpr [quoteVal vl, quoteVal vr]))
          case res of
            Right v -> pure (Static v)
            Left _ -> do
              lAst <- reifyIO pl
              rAst <- reifyIO pr
              pure $ Dynamic (listToSExpr [binSym b, lAst, rAst])
        _ -> do
          lAst <- reifyIO pl
          rAst <- reifyIO pr
          pure $ Dynamic (listToSExpr [binSym b, lAst, rAst])
    _ -> peCallResidual fuelRef muts env locals depth headExpr argsExpr

  -- $quote: ($vau (x) _ x) -> returns Static AST immediately!
  SOp OpProj1 -> case argsExpr of
    SPair x SNil -> pure (Static x)
    _ -> pure (Dynamic origExpr)

  -- $car / $cdr operative projections: ($vau (x . _) _ x) / ($vau (_ . x) _ x)
  SOp OpProjHead -> case argsExpr of
    SPair x _ -> pure (Static x)
    _ -> pure (Dynamic origExpr)
  SOp OpProjTail -> case argsExpr of
    SPair _ x -> pure (Static x)
    _ -> pure (Dynamic origExpr)

  -- $lambda in value position: keep readable ($lambda params body'), partially evaluating body!
  SOp (OpVau _ _ _ _) | name == "$lambda" -> case argsExpr of
    SPair params (SPair body SNil) -> do
      let paramLocs = foldl (\m sid -> IntMap.insert sid (Dynamic (mkSym "_")) m) locals (collectParamIds params)
      pBody <- peExpr fuelRef muts env paramLocs (depth + 1) body
      bodyAst <- reifyIO pBody
      pure $ Dynamic (listToSExpr [mkSym "$lambda", params, bodyAst])
    _ -> pure (Dynamic origExpr)

  -- Arbitrary $vau (regardless of name! Even $defn!, $async!, $when, $choose, $repeat):
  -- partially evaluate its body with StaticEnv; any OpIO/OpDef inside naturally stops as Dynamic!
  SOp (OpVau vauParent vauSpec mEnvSid vauBody) ->
    peVau fuelRef muts env locals depth vauParent vauSpec mEnvSid vauBody argsExpr origExpr

  -- User-defined applicatives (OpApp0/1/2/3/N):
  -- NO naming check! When all args are Static, symbolically trace the body via peExpr.
  -- If it hits zero OpIO tags -> folds to Static! If it hits any OpIO tag -> safely stays Dynamic!
  SOp (OpApp0 cloEnv body _) ->
    peAppCall fuelRef muts env locals depth headExpr cloEnv [] body argsExpr
  SOp (OpApp1 cloEnv s1 body _) ->
    peAppCall fuelRef muts env locals depth headExpr cloEnv [s1] body argsExpr
  SOp (OpApp2 cloEnv s1 s2 body _) ->
    peAppCall fuelRef muts env locals depth headExpr cloEnv [s1, s2] body argsExpr
  SOp (OpApp3 cloEnv s1 s2 s3 body _) ->
    peAppCall fuelRef muts env locals depth headExpr cloEnv [s1, s2, s3] body argsExpr
  SOp (OpAppN cloEnv sids _ body _) ->
    peAppCall fuelRef muts env locals depth headExpr cloEnv sids body argsExpr

  -- Pure native Op (show, string-append, string-split, pair?, list/@, wrap, ...):
  -- guaranteed untagged (effect-free) by SExpr.Op construction!
  SOp (Op _)
    | name == "string-append" ->
        peStringAppend fuelRef muts env locals depth headExpr argsExpr
    | otherwise ->
        case argsExpr of
          SPair (SPair (SOp (OpVauCtor _)) (SPair params (SPair (SSym (Sym _ "_")) (SPair body SNil)))) SNil -> do
            let paramLocs = foldl (\m sid -> IntMap.insert sid (Dynamic (mkSym "_")) m) locals (collectParamIds params)
            pBody <- peExpr fuelRef muts env paramLocs (depth + 1) body
            bodyAst <- reifyIO pBody
            pure $ Dynamic (listToSExpr [mkSym "$lambda", params, bodyAst])
          SPair (SPair (SSym (Sym _ "$vau")) (SPair params (SPair (SSym (Sym _ "_")) (SPair body SNil)))) SNil -> do
            let paramLocs = foldl (\m sid -> IntMap.insert sid (Dynamic (mkSym "_")) m) locals (collectParamIds params)
            pBody <- peExpr fuelRef muts env paramLocs (depth + 1) body
            bodyAst <- reifyIO pBody
            pure $ Dynamic (listToSExpr [mkSym "$lambda", params, bodyAst])
          _ -> pePureNativeCall fuelRef muts env locals depth headExpr opVal argsExpr

  -- Any other value (e.g. first-class SThread future call `(t)`): IO-tainted -> Dynamic!
  _ ->
    peCallResidual fuelRef muts env locals depth headExpr argsExpr

-- | General partial evaluation of any $vau body with compile-time first-class StaticEnv!
peVau ::
  FuelRef ->
  IntSet.IntSet ->
  Env ->
  LocalMap ->
  Int ->
  Env ->
  ParamSpec ->
  Maybe Int ->
  SExpr ->
  SExpr ->
  SExpr ->
  IO PEVal
peVau fuelRef muts callerEnv callerLocals depth vauParent vauSpec mEnvSid vauBody argsExpr origExpr =
  case bindParamSpec vauSpec argsExpr IntMap.empty of
    Nothing -> pure (Dynamic origExpr)
    Just paramLocals -> do
      escRef <- newIORef False
      let vauLocals = case mEnvSid of
            Just envSid -> IntMap.insert envSid (StaticEnv callerEnv callerLocals escRef) paramLocals
            Nothing -> paramLocals
      res <- peExpr fuelRef muts vauParent vauLocals (depth + 1) vauBody
      escaped <- readIORef escRef
      if escaped
        then pure (Dynamic origExpr)
        else case res of
          -- If the $vau returned its caller's StaticEnv as a first-class value (e.g. `(env)`), keep origExpr!
          StaticEnv _ _ _ -> pure (Dynamic origExpr)
          _ -> pure res

-- | Symbolically trace a user-defined OpApp call when all arguments are untainted (Static).
-- If the body completes without encountering any OpIO/effect tag, returns Static v.
-- If any IO/effect tag is encountered anywhere in the call graph, safely leaves the call as Dynamic!
peAppCall ::
  FuelRef ->
  IntSet.IntSet ->
  Env ->
  LocalMap ->
  Int ->
  SExpr ->
  Env ->
  [Int] ->
  SExpr ->
  SExpr ->
  IO PEVal
peAppCall fuelRef muts env locals depth headExpr cloEnv paramIds body argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure (Dynamic (SPair headExpr argsExpr))
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef muts env locals (depth + 1)) argList
      if length argList /= length paramIds
        then do
          asts <- mapM reifyIO peArgs
          pure $ Dynamic (SPair headExpr (listToSExpr asts))
        else case traverse getStatic peArgs of
          Just staticVals -> do
            let appLocals = IntMap.fromList (zip paramIds (map Static staticVals))
            bodyRes <- peExpr fuelRef IntSet.empty cloEnv appLocals (depth + 1) body
            case getStatic bodyRes of
              Just v -> pure (Static v)
              Nothing -> do
                asts <- mapM reifyIO peArgs
                pure $ Dynamic (SPair headExpr (listToSExpr asts))
          Nothing -> do
            asts <- mapM (reifyPE fuelRef (depth + 1)) peArgs
            shouldLift <- case headExpr of
              SSym (Sym sid _)
                | depth < 24 -> case cloEnv of
                    EnvChild _ _ -> do
                      fd <- readIORef (envFrame cloEnv)
                      pure $ case frameLookup sid fd of
                        Just _ -> True
                        Nothing -> False
                    _ -> pure False
                | otherwise -> pure False
              _ | depth < 24 -> pure True
              _ -> pure False
            if shouldLift
              then do
                lamAst <- peSpecializeClosure fuelRef depth cloEnv paramIds body
                pure $ Dynamic (SPair lamAst (listToSExpr asts))
              else pure $ Dynamic (SPair headExpr (listToSExpr asts))

-- | General closure lifting/specialization: turns any Static OpApp closure
-- (whether from $import/$export, an OOP env, or a closure factory) into a
-- self-contained residual $lambda AST with all captured static values folded!
peSpecializeClosure :: FuelRef -> Int -> Env -> [Int] -> SExpr -> IO SExpr
peSpecializeClosure fuelRef depth cloEnv paramIds body = do
  let paramSyms = [mkSym (T.pack ("__p" ++ show i ++ "_" ++ show depth)) | i <- [0 .. length paramIds - 1]]
      dynLocals = IntMap.fromList (zip paramIds (map Dynamic paramSyms))
  bodyRes <- peExpr fuelRef IntSet.empty cloEnv dynLocals (depth + 1) body
  bodyAst <- reifyPE fuelRef (depth + 1) bodyRes
  pure $ listToSExpr [mkSym "$lambda", listToSExpr paramSyms, bodyAst]

reifyPE :: FuelRef -> Int -> PEVal -> IO SExpr
reifyPE fuelRef depth (Static (SOp (OpApp0 cloEnv body _))) | depth < 24 =
  peSpecializeClosure fuelRef depth cloEnv [] body
reifyPE fuelRef depth (Static (SOp (OpApp1 cloEnv s1 body _))) | depth < 24 =
  peSpecializeClosure fuelRef depth cloEnv [s1] body
reifyPE fuelRef depth (Static (SOp (OpApp2 cloEnv s1 s2 body _))) | depth < 24 =
  peSpecializeClosure fuelRef depth cloEnv [s1, s2] body
reifyPE fuelRef depth (Static (SOp (OpApp3 cloEnv s1 s2 s3 body _))) | depth < 24 =
  peSpecializeClosure fuelRef depth cloEnv [s1, s2, s3] body
reifyPE fuelRef depth (Static (SOp (OpAppN cloEnv sids _ body _))) | depth < 24 =
  peSpecializeClosure fuelRef depth cloEnv sids body
reifyPE _ _ other = reifyIO other

-- | Symbolically trace an immutable local $lambda defined in the same $begin block!
peLocalLambdaCall ::
  FuelRef ->
  IntSet.IntSet ->
  Env ->
  LocalMap ->
  Int ->
  SExpr ->
  Env ->
  LocalMap ->
  [Sym] ->
  SExpr ->
  SExpr ->
  IO PEVal
peLocalLambdaCall fuelRef muts env locals depth headExpr lamEnv lamLocs paramSyms body argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure (Dynamic (SPair headExpr argsExpr))
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef muts env locals (depth + 1)) argList
      if length argList /= length paramSyms
        then do
          asts <- mapM reifyIO peArgs
          pure $ Dynamic (SPair headExpr (listToSExpr asts))
        else case traverse getStatic peArgs of
          Just staticVals -> do
            let selfLocs = case headExpr of
                  SSym (Sym hsid _) -> IntMap.insert hsid (StaticLambda lamEnv lamLocs paramSyms body headExpr) lamLocs
                  _ -> lamLocs
                callLocals = foldl (\m (Sym sid _, v) -> IntMap.insert sid (Static v) m) selfLocs (zip paramSyms staticVals)
            bodyRes <- peExpr fuelRef muts lamEnv callLocals (depth + 1) body
            case getStatic bodyRes of
              Just v -> pure (Static v)
              Nothing -> do
                asts <- mapM reifyIO peArgs
                pure $ Dynamic (SPair headExpr (listToSExpr asts))
          Nothing -> do
            asts <- mapM reifyIO peArgs
            pure $ Dynamic (SPair headExpr (listToSExpr asts))

peStringAppend :: FuelRef -> IntSet.IntSet -> Env -> LocalMap -> Int -> SExpr -> SExpr -> IO PEVal
peStringAppend fuelRef muts env locals depth headExpr argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure $ Dynamic (SPair headExpr argsExpr)
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef muts env locals (depth + 1)) argList
      let flattened = concatMap flattenArg peArgs
          merged = mergeAdj flattened
      case merged of
        [] -> pure (Static SNil)
        [Static s] -> pure (Static s)
        [Dynamic d] -> pure (Dynamic d)
        xs -> do
          asts <- mapM reifyIO xs
          pure $ Dynamic (SPair (mkSym "string-append") (listToSExpr asts))
  where
    flattenArg (Dynamic (SPair (SSym (Sym _ "string-append")) innerArgs)) =
      case sexprToList innerArgs of
        Just xs -> map toPE xs
        Nothing -> [Dynamic (SPair (mkSym "string-append") innerArgs)]
    flattenArg other = [other]

    toPE (SPair (SSym (Sym _ "$quote")) (SPair v SNil)) = Static v
    toPE SNil = Static SNil
    toPE x = Dynamic x

    mergeAdj [] = []
    mergeAdj (Static a : Static b : rest) =
      case (asStr a, asStr b) of
        (Just sa, Just sb) -> mergeAdj (Static (foldr (SPair . SChar) SNil (sa ++ sb)) : rest)
        _ -> Static a : mergeAdj (Static b : rest)
    mergeAdj (x : rest) = x : mergeAdj rest

    asStr SNil = Just ""
    asStr (SPair (SChar c) r) = (c :) <$> asStr r
    asStr _ = Nothing

-- | Evaluate a pure (untagged) native primitive when all arguments are untainted (Static).
pePureNativeCall :: FuelRef -> IntSet.IntSet -> Env -> LocalMap -> Int -> SExpr -> SExpr -> SExpr -> IO PEVal
pePureNativeCall fuelRef muts env locals depth headExpr opVal argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure $ Dynamic (SPair headExpr argsExpr)
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef muts env locals (depth + 1)) argList
      case traverse getStatic peArgs of
        Just staticVals -> do
          res <- runEval env (apply opVal (listToSExpr (map quoteVal staticVals)))
          case res of
            Right v -> pure (Static v)
            Left _ -> do
              asts <- mapM reifyIO peArgs
              pure $ Dynamic (SPair headExpr (listToSExpr asts))
        Nothing -> do
          asts <- mapM reifyIO peArgs
          pure $ Dynamic (SPair headExpr (listToSExpr asts))

-- | Partially evaluate an immediately-invoked lambda (($lambda (x y ...) body) e1 e2 ...):
--   - Static arguments are substituted directly into the body (eliminated from residual code!)
--   - Dynamic (IO-tainted / runtime) arguments are kept as a residual $let binding so IO is NEVER duplicated!
peIIFE :: FuelRef -> IntSet.IntSet -> Env -> LocalMap -> Int -> SExpr -> SExpr -> SExpr -> SExpr -> SExpr -> IO PEVal
peIIFE fuelRef muts env locals depth lamHead lamParams lamBody argsExpr origExpr = do
  mLamVal <- case lamHead of
    SSym (Sym sid _) -> lookupEnvIO sid env
    SOp _ -> pure (Just lamHead)
    _ -> pure Nothing
  case mLamVal of
    Just (SOp (OpVau vp vs (Just es) vb)) -> do
      mExp <- tryMacroExpand vp vs es vb (listToSExpr [lamParams, lamBody])
      case mExp of
        Just (SPair _ (SPair (SPair _ (SPair p' (SPair _ (SPair b' SNil)))) SNil)) ->
          peIIFEDirect fuelRef muts env locals depth p' b' argsExpr origExpr
        _ -> pure (Dynamic origExpr)
    _ -> pure (Dynamic origExpr)

peIIFEDirect :: FuelRef -> IntSet.IntSet -> Env -> LocalMap -> Int -> SExpr -> SExpr -> SExpr -> SExpr -> IO PEVal
peIIFEDirect fuelRef muts env locals depth p' b' argsExpr origExpr =
  case (extractParamSyms p', sexprToList argsExpr) of
    (Just paramSyms, Just argList) | length paramSyms == length argList -> do
      peArgs <- mapM (peExpr fuelRef muts env locals (depth + 1)) argList
      let pairs = zip paramSyms peArgs
          addLocal m (Sym sid txt, pv) = case pv of
            Static v -> IntMap.insert sid (Static v) m
            StaticSym v s -> IntMap.insert sid (StaticSym v s) m
            StaticLambda e l ps b s -> IntMap.insert sid (StaticLambda e l ps b s) m
            StaticEnv e l r -> IntMap.insert sid (StaticEnv e l r) m
            Dynamic _ -> IntMap.insert sid (Dynamic (SSym (Sym sid txt))) m
          locals' = foldl addLocal locals pairs
          dynBindings = [(SSym s, ast) | (s, Dynamic ast) <- pairs]
      bodyRes <- peExpr fuelRef muts env locals' (depth + 1) b'
      case dynBindings of
        [] -> pure bodyRes
        _ -> do
          bAst <- reifyIO bodyRes
          let letPairs = listToSExpr [listToSExpr [k, v] | (k, v) <- dynBindings]
           in pure $ Dynamic (listToSExpr [mkSym "$let", letPairs, bAst])
    _ -> pure (Dynamic origExpr)

peBegin :: FuelRef -> IntSet.IntSet -> Env -> LocalMap -> Int -> [SExpr] -> IO PEVal
peBegin fuelRef muts env locals depth stmts = go locals [] stmts
  where
    go _ acc [] = wrapAcc (reverse acc) (Static SNil)
    go locs acc [lastE] = do
      r <- peExpr fuelRef muts env locs (depth + 1) lastE
      wrapAcc (reverse acc) r
    go locs acc (e : rest) = case e of
      SPair (SSym (Sym _ "$define!")) (SPair sym@(SSym (Sym sid _)) (SPair rhs SNil))
        | not (IntSet.member sid muts) -> do
            prhs <- peExpr fuelRef muts env locs (depth + 1) rhs
            case prhs of
              Static v@(SOp _) -> do
                let locs' = IntMap.insert sid (Static v) locs
                go locs' acc rest
              _ -> do
                rhsAst <- reifyIO prhs
                let defAst = listToSExpr [mkSym "$define!", sym, rhsAst]
                    locs' = propagateDef locs (Dynamic defAst)
                go locs' (defAst : acc) rest
      _ -> do
        r <- peExpr fuelRef muts env locs (depth + 1) e
        let locs' = propagateDef locs r
        case r of
          -- Pure discarded expression before final value -> dead code eliminated!
          Static _ -> go locs' acc rest
          StaticSym _ _ -> go locs' acc rest
          StaticLambda _ _ _ _ _ -> go locs' acc rest
          StaticEnv _ _ _ -> go locs' acc rest
          Dynamic (SPair (SSym (Sym _ "$begin")) inner) ->
            case sexprToList inner of
              Just innerList -> go locs' (reverse innerList ++ acc) rest
              Nothing -> go locs' (SPair (mkSym "$begin") inner : acc) rest
          Dynamic ast -> go locs' (ast : acc) rest

    -- Propagate immutable $define! constants and lambdas to subsequent statements in the same $begin!
    propagateDef locs (Dynamic (SPair (SSym (Sym _ "$define!")) (SPair sym@(SSym (Sym sid _)) (SPair rhsAst SNil))))
      | not (IntSet.member sid muts) =
          case extractStaticRhs rhsAst of
            Just v -> IntMap.insert sid (Static v) locs
            Nothing -> case rhsAst of
              SPair (SSym (Sym _ "$lambda")) (SPair params (SPair body SNil)) ->
                case extractParamSyms params of
                  Just paramSyms ->
                    IntMap.insert sid (StaticLambda env locs paramSyms body sym) locs
                  Nothing -> IntMap.insert sid (Dynamic sym) locs
              _ -> IntMap.insert sid (Dynamic sym) locs
      | otherwise = IntMap.insert sid (Dynamic sym) locs
    propagateDef locs (Dynamic (SPair (SSym (Sym _ "$set!")) (SPair sym@(SSym (Sym sid _)) _))) =
      IntMap.insert sid (Dynamic sym) locs
    propagateDef locs _ = locs

    extractStaticRhs v@(SInt _) = Just v
    extractStaticRhs v@(SNum _) = Just v
    extractStaticRhs v@(SBool _) = Just v
    extractStaticRhs v@(SChar _) = Just v
    extractStaticRhs SNil = Just SNil
    extractStaticRhs (SPair (SSym (Sym _ "$quote")) (SPair v SNil)) = Just v
    extractStaticRhs _ = Nothing

    wrapAcc [] finalVal = pure finalVal
    wrapAcc dynPrefix finalVal = do
      case finalVal of
        Dynamic (SPair (SSym (Sym _ "$begin")) inner) ->
          case sexprToList inner of
            Just innerList -> pure $ Dynamic (SPair (mkSym "$begin") (listToSExpr (dynPrefix ++ innerList)))
            Nothing -> pure $ Dynamic (SPair (mkSym "$begin") (listToSExpr (dynPrefix ++ [SPair (mkSym "$begin") inner])))
        _ -> do
          fAst <- reifyIO finalVal
          pure $ Dynamic (SPair (mkSym "$begin") (listToSExpr (dynPrefix ++ [fAst])))

-- | Simplify redundant boolean wrappers inside a $if condition position.
-- In Opus, only `false` is falsy; all other values are truthy, so:
--   ($if c true false)  has identical truthiness to c
--   ($if a b false)     has identical truthiness to ($if (strip a) (strip b) false)
--   ($if a true b)      has identical truthiness to ($if (strip a) true (strip b))
stripCondBool :: SExpr -> SExpr
stripCondBool (SPair (SSym (Sym _ "$if")) (SPair c (SPair (SBool True) (SPair (SBool False) SNil)))) =
  stripCondBool c
stripCondBool (SPair (SSym (Sym _ "$if")) (SPair a (SPair b (SPair (SBool False) SNil)))) =
  listToSExpr [mkSym "$if", stripCondBool a, stripCondBool b, SBool False]
stripCondBool (SPair (SSym (Sym _ "$if")) (SPair a (SPair (SBool True) (SPair b SNil)))) =
  listToSExpr [mkSym "$if", stripCondBool a, SBool True, stripCondBool b]
stripCondBool other = other

binSym :: BinOp -> SExpr
binSym BAdd = mkSym "+"
binSym BSub = mkSym "-"
binSym BMul = mkSym "*"
binSym BDiv = mkSym "/"
binSym BCons = mkSym "cons"
binSym BEq = mkSym "="
binSym BLt = mkSym "<"
