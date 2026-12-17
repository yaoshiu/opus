{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}

module PartialEval
  ( partialEval,
  )
where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.Text (Text)
import qualified Data.Text as T
import Eval (apply, lookupEnvIO, runEval, tryMacroExpand)
import SExpr
  ( BinOp (..),
    Env (..),
    Op (..),
    PTree (..),
    ParamSpec (..),
    SExpr (..),
    Sym (..),
    mkSym,
  )

-- | Binding-time / Effect-tracked value during partial evaluation:
--   Static v             : pure compile-time known value (zero IO / mutation)
--   StaticSym v symAst   : pure compile-time known value (e.g. pure Op) that reifies cleanly as its symbol
--   StaticEnv e l escRef : compile-time first-class caller environment for arbitrary $vau partial evaluation
--   Dynamic ast          : residual Opus AST depending on IO, mutation, or unknown runtime input
data PEVal
  = Static !SExpr
  | StaticSym !SExpr !SExpr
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
quoteVal v@(SBool _) = v
quoteVal v@(SChar _) = v
quoteVal SNil = SNil
quoteVal v = SPair (mkSym "$quote") (SPair v SNil)

listToSExpr :: [SExpr] -> SExpr
listToSExpr = foldr SPair SNil

sexprToList :: SExpr -> Maybe [SExpr]
sexprToList SNil = Just []
sexprToList (SPair h t) = (h :) <$> sexprToList t
sexprToList _ = Nothing

-- | Check if a symbol name is effectful under Opus's strict `!` naming convention.
isImpureName :: Text -> Bool
isImpureName txt = T.isSuffixOf "!" txt || txt == "call/cc"

-- | Known pure built-in / prelude primitives safe to fold when all arguments are Static.
isPureBuiltinName :: Text -> Bool
isPureBuiltinName txt =
  txt
    `elem` [ "+",
             "-",
             "*",
             "/",
             "cons",
             "=",
             "<",
             "car",
             "cdr",
             "list",
             "@",
             "null?",
             "not",
             "pair?",
             "sym?",
             "int?",
             "char?",
             "bool?",
             "sym->string",
             "string->sym",
             "show",
             "string-append",
             "string-split",
             "string-starts-with?",
             "string-length",
             "string->int",
             "char->int",
             "int->char",
             "vec-len"
           ]

-- | Check whether an AST expression is syntactically free of IO / mutation.
isPureAst :: Env -> SExpr -> IO Bool
isPureAst _ (SInt _) = pure True
isPureAst _ (SNum _) = pure True
isPureAst _ (SBool _) = pure True
isPureAst _ SNil = pure True
isPureAst _ (SChar _) = pure True
isPureAst _ (SSym _) = pure True
isPureAst env (SPair (SSym (Sym _ txt)) args)
  | txt == "$quote" = pure True
  | isImpureName txt = pure False
  | otherwise = case sexprToList args of
      Nothing -> pure False
      Just as -> and <$> mapM (isPureAst env) as
isPureAst env (SPair (SOp op) args) = case op of
  OpDef -> pure False
  OpSet -> pure False
  OpCallCC -> pure False
  OpCont _ -> pure False
  _ -> case sexprToList args of
    Nothing -> pure False
    Just as -> and <$> mapM (isPureAst env) as
isPureAst env (SPair h args) = do
  hp <- isPureAst env h
  if not hp
    then pure False
    else case sexprToList args of
      Nothing -> pure False
      Just as -> and <$> mapM (isPureAst env) as
isPureAst _ _ = pure False

-- | Check whether a runtime SExpr value (from env lookup) is pure and safe to pass as StaticSym.
isPureOpVal :: Env -> Text -> SExpr -> IO Bool
isPureOpVal env txt val = case val of
  SOp (OpBin _) -> pure True
  SOp OpIf -> pure True
  SOp OpBegin -> pure True
  SOp OpProj1 -> pure True
  SOp OpProjHead -> pure True
  SOp OpProjTail -> pure True
  SOp (OpApp0 _ body _) -> pure (isPureBuiltinName txt) >>= \b -> if b then pure True else isPureAst env body
  SOp (OpApp1 _ _ body _) -> pure (isPureBuiltinName txt) >>= \b -> if b then pure True else isPureAst env body
  SOp (OpApp2 _ _ _ body _) -> pure (isPureBuiltinName txt) >>= \b -> if b then pure True else isPureAst env body
  SOp (OpApp3 _ _ _ _ body _) -> pure (isPureBuiltinName txt) >>= \b -> if b then pure True else isPureAst env body
  SOp (OpAppN _ _ _ body _) -> pure (isPureBuiltinName txt) >>= \b -> if b then pure True else isPureAst env body
  SOp (OpVau _ _ _ _) -> pure (not (isImpureName txt))
  SOp (Op _) -> pure (isPureBuiltinName txt || txt == "wrap" || txt == "$vau")
  _ -> pure False

-- | Collect all symbols mutated by $define! or $set! in an AST so we treat them as Dynamic.
collectMutated :: SExpr -> [Int]
collectMutated (SPair (SSym (Sym _ txt)) (SPair (SSym (Sym sid _)) rest))
  | txt == "$define!" || txt == "$set!" = sid : collectMutated rest
collectMutated (SPair h t) = collectMutated h ++ collectMutated t
collectMutated _ = []

-- | Collect all symbol IDs bound in a parameter tree (for $lambda body PE).
collectParamIds :: SExpr -> [Int]
collectParamIds SNil = []
collectParamIds (SSym (Sym sid txt))
  | txt == "_" = []
  | otherwise = [sid]
collectParamIds (SPair a b) = collectParamIds a ++ collectParamIds b
collectParamIds _ = []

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

-- | Run partial evaluation on an Opus AST in the given environment.
-- Evaluates all pure sub-computations and expands arbitrary pure $vau forms at compile time
-- up to the exact point where environment evaluation yields an IO / Dynamic value.
partialEval :: Env -> SExpr -> IO SExpr
partialEval env ast = do
  fuelRef <- newIORef 100000
  let mutated = IntMap.fromList [(sid, Dynamic (mkSym "_")) | sid <- collectMutated ast]
  res <- peExpr fuelRef env mutated 0 ast
  reifyIO res

peExpr :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> IO PEVal
peExpr _ _ _ _ v@(SInt _) = pure (Static v)
peExpr _ _ _ _ v@(SNum _) = pure (Static v)
peExpr _ _ _ _ v@(SBool _) = pure (Static v)
peExpr _ _ _ _ SNil = pure (Static SNil)
peExpr _ _ _ _ v@(SChar _) = pure (Static v)
peExpr _ _ _ _ v@(SOp _) = pure (Static v)
peExpr _ env locals _ sym@(SSym (Sym sid txt)) =
  case IntMap.lookup sid locals of
    Just pv@(Static _) -> pure pv
    Just pv@(StaticSym _ _) -> pure pv
    Just pv@(StaticEnv _ _ _) -> pure pv
    Just (Dynamic _) -> pure (Dynamic sym)
    Nothing ->
      if isImpureName txt
        then pure (Dynamic sym)
        else do
          mVal <- lookupEnvIO sid env
          case mVal of
            Just v@(SInt _) -> pure (Static v)
            Just v@(SNum _) -> pure (Static v)
            Just v@(SBool _) -> pure (Static v)
            Just SNil -> pure (Static SNil)
            Just v@(SChar _) -> pure (Static v)
            Just (SPair (SChar c) rest) -> pure (Static (SPair (SChar c) rest))
            Just v@(SOp _) -> do
              pureOp <- isPureOpVal env txt v
              if pureOp
                then pure (StaticSym v sym)
                else pure (Dynamic sym)
            _ -> pure (Dynamic sym)
peExpr fuelRef env locals !depth expr@(SPair headExpr argsExpr)
  | depth > 128 = pure (Dynamic expr)
  | otherwise = do
      ok <- consumeFuel fuelRef
      if not ok
        then pure (Dynamic expr)
        else case headExpr of
          SSym (Sym sid txt) ->
            case IntMap.lookup sid locals of
              -- Compile-time first-class environment call: (env astExpr) inside a $vau!
              Just (StaticEnv cEnv cLocs escRef) ->
                peEnvCall fuelRef env locals depth cEnv cLocs escRef argsExpr expr
              Just (Static opVal@(SOp _)) ->
                peDispatch fuelRef env locals depth headExpr txt opVal argsExpr expr
              Just (StaticSym opVal@(SOp _) _) ->
                peDispatch fuelRef env locals depth headExpr txt opVal argsExpr expr
              Just _ -> peCallResidual fuelRef env locals depth headExpr argsExpr
              Nothing -> do
                mOp <- lookupEnvIO sid env
                case mOp of
                  Just opVal -> peDispatch fuelRef env locals depth headExpr txt opVal argsExpr expr
                  Nothing -> peCallResidual fuelRef env locals depth headExpr argsExpr
          SOp (OpEnv targetEnv) -> do
            escRef <- newIORef False
            peEnvCall fuelRef env locals depth targetEnv IntMap.empty escRef argsExpr expr
          SOp op ->
            peDispatch fuelRef env locals depth headExpr "" (SOp op) argsExpr expr
          -- Immediately-invoked lambda (IIFE): (($lambda (...) body) e1 e2 ...) or ((wrap ($vau (...) _ body)) e1 e2 ...)
          SPair lamHead (SPair lamParams (SPair lamBody SNil)) ->
            peIIFE fuelRef env locals depth lamHead lamParams lamBody argsExpr expr
          SPair (SSym (Sym _ "wrap")) (SPair (SPair (SSym (Sym _ "$vau")) (SPair lamParams (SPair _ (SPair lamBody SNil)))) SNil) ->
            peIIFEDirect fuelRef env locals depth lamParams lamBody argsExpr expr
          _ -> peCallResidual fuelRef env locals depth headExpr argsExpr
peExpr _ _ _ _ other = pure (Static other)

-- | Partially evaluate an environment evaluation call `(env astExpr)` inside a $vau!
peEnvCall :: FuelRef -> Env -> LocalMap -> Int -> Env -> LocalMap -> IORef Bool -> SExpr -> SExpr -> IO PEVal
peEnvCall fuelRef env locals depth cEnv cLocs escRef argsExpr origExpr =
  case argsExpr of
    SPair astExpr SNil -> do
      pAst <- peExpr fuelRef env locals (depth + 1) astExpr
      case getStatic pAst of
        Just targetAst ->
          -- Evaluate the target AST in the caller's compile-time environment!
          peExpr fuelRef cEnv cLocs (depth + 1) targetAst
        Nothing -> do
          -- The AST to evaluate itself depends on runtime/IO values: cannot expand this $vau call!
          writeIORef escRef True
          pure (Dynamic origExpr)
    _ -> do
      writeIORef escRef True
      pure (Dynamic origExpr)

peCallResidual :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> SExpr -> IO PEVal
peCallResidual fuelRef env locals depth headExpr argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure (Dynamic (SPair headExpr argsExpr))
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef env locals (depth + 1)) argList
      argAsts <- mapM reifyIO peArgs
      pure $ Dynamic (SPair headExpr (listToSExpr argAsts))

peDispatch :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> Text -> SExpr -> SExpr -> SExpr -> IO PEVal
peDispatch fuelRef env locals depth headExpr name opVal argsExpr origExpr = case opVal of
  -- $if: eliminate dead branch when condition is Static!
  SOp OpIf -> case argsExpr of
    SPair c (SPair t (SPair f SNil)) -> do
      pc <- peExpr fuelRef env locals (depth + 1) c
      case getStatic pc of
        Just (SBool False) -> peExpr fuelRef env locals (depth + 1) f
        Just _ -> peExpr fuelRef env locals (depth + 1) t
        Nothing -> do
          cAst <- reifyIO pc
          pt <- peExpr fuelRef env locals (depth + 1) t
          pf <- peExpr fuelRef env locals (depth + 1) f
          tAst <- reifyIO pt
          fAst <- reifyIO pf
          pure $ Dynamic (listToSExpr [mkSym "$if", cAst, tAst, fAst])
    _ -> pure (Dynamic origExpr)

  -- $begin: drop pure discarded statements, flatten nested $begin, preserve IO statements in order!
  SOp OpBegin -> case sexprToList argsExpr of
    Nothing -> pure (Dynamic origExpr)
    Just [] -> pure (Static SNil)
    Just stmts -> peBegin fuelRef env locals depth stmts

  -- $define! / $set!: preserve side effect, but partially evaluate RHS!
  SOp OpDef -> case argsExpr of
    SPair lhs (SPair rhs SNil) -> do
      prhs <- peExpr fuelRef env locals (depth + 1) rhs
      rhsAst <- reifyIO prhs
      pure $ Dynamic (listToSExpr [mkSym "$define!", lhs, rhsAst])
    _ -> pure (Dynamic origExpr)
  SOp OpSet -> case argsExpr of
    SPair lhs (SPair rhs SNil) -> do
      prhs <- peExpr fuelRef env locals (depth + 1) rhs
      rhsAst <- reifyIO prhs
      pure $ Dynamic (listToSExpr [mkSym "$set!", lhs, rhsAst])
    _ -> pure (Dynamic origExpr)

  -- Pure binary primitives (+, -, *, /, cons, =, <)
  SOp (OpBin b) -> case argsExpr of
    SPair l (SPair r SNil) -> do
      pl <- peExpr fuelRef env locals (depth + 1) l
      pr <- peExpr fuelRef env locals (depth + 1) r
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
    _ -> peCallResidual fuelRef env locals depth headExpr argsExpr

  -- $quote: ($vau (x) _ x) -> returns Static AST immediately!
  SOp OpProj1 -> case argsExpr of
    SPair x SNil -> pure (Static x)
    _ -> pure (Dynamic origExpr)

  -- car / cdr projections
  SOp OpProjHead -> pePureCall fuelRef env locals depth headExpr opVal argsExpr
  SOp OpProjTail -> pePureCall fuelRef env locals depth headExpr opVal argsExpr

  -- $lambda in value position: keep readable ($lambda params body'), partially evaluating body!
  SOp (OpVau _ _ _ _) | name == "$lambda" -> case argsExpr of
    SPair params (SPair body SNil) -> do
      let paramLocs = foldl (\m sid -> IntMap.insert sid (Dynamic (mkSym "_")) m) locals (collectParamIds params)
      pBody <- peExpr fuelRef env paramLocs (depth + 1) body
      bodyAst <- reifyIO pBody
      pure $ Dynamic (listToSExpr [mkSym "$lambda", params, bodyAst])
    _ -> pure (Dynamic origExpr)

  -- Arbitrary pure $vau (single-env macros, multi-env control flow like $when/$unless/$choose,
  -- recursive $vau unrolling like $repeat, PTree destructuring, and env-less $vau)!
  SOp (OpVau vauParent vauSpec mEnvSid vauBody) | not (isImpureName name) ->
    peVau fuelRef env locals depth vauParent vauSpec mEnvSid vauBody argsExpr origExpr

  -- Known pure built-in applicatives (checked BEFORE OpApp* so car/cdr with raw-root! are recognized!)
  _
    | name == "string-append" ->
        peStringAppend fuelRef env locals depth headExpr argsExpr
    | name == "$vau" ->
        -- Never evaluate raw parameter trees of $vau literal forms!
        pure (Dynamic origExpr)
    | isPureBuiltinName name ->
        pePureCall fuelRef env locals depth headExpr opVal argsExpr

  -- Pure user-defined lambdas (OpApp0/1/2/3/N): fold when all args Static and body is pure!
  SOp (OpApp0 _ body _) | not (isImpureName name) -> do
    pureBody <- isPureAst env body
    if pureBody
      then pePureCall fuelRef env locals depth headExpr opVal argsExpr
      else peCallResidual fuelRef env locals depth headExpr argsExpr
  SOp (OpApp1 _ _ body _) | not (isImpureName name) -> do
    pureBody <- isPureAst env body
    if pureBody
      then pePureCall fuelRef env locals depth headExpr opVal argsExpr
      else peCallResidual fuelRef env locals depth headExpr argsExpr
  SOp (OpApp2 _ _ _ body _) | not (isImpureName name) -> do
    pureBody <- isPureAst env body
    if pureBody
      then pePureCall fuelRef env locals depth headExpr opVal argsExpr
      else peCallResidual fuelRef env locals depth headExpr argsExpr
  SOp (OpApp3 _ _ _ _ body _) | not (isImpureName name) -> do
    pureBody <- isPureAst env body
    if pureBody
      then pePureCall fuelRef env locals depth headExpr opVal argsExpr
      else peCallResidual fuelRef env locals depth headExpr argsExpr
  SOp (OpAppN _ _ _ body _) | not (isImpureName name) -> do
    pureBody <- isPureAst env body
    if pureBody
      then pePureCall fuelRef env locals depth headExpr opVal argsExpr
      else peCallResidual fuelRef env locals depth headExpr argsExpr

  -- Impure / IO primitive: never execute at compile time, only partially evaluate its args!
  _ ->
    peCallResidual fuelRef env locals depth headExpr argsExpr

-- | General partial evaluation of any $vau body with compile-time first-class StaticEnv!
peVau ::
  FuelRef ->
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
peVau fuelRef callerEnv callerLocals depth vauParent vauSpec mEnvSid vauBody argsExpr origExpr =
  case bindParamSpec vauSpec argsExpr IntMap.empty of
    Nothing -> pure (Dynamic origExpr)
    Just paramLocals -> do
      escRef <- newIORef False
      let vauLocals = case mEnvSid of
            Just envSid -> IntMap.insert envSid (StaticEnv callerEnv callerLocals escRef) paramLocals
            Nothing -> paramLocals
      res <- peExpr fuelRef vauParent vauLocals (depth + 1) vauBody
      escaped <- readIORef escRef
      if escaped
        then pure (Dynamic origExpr)
        else case res of
          -- If the $vau returned its caller's StaticEnv as a first-class value (e.g. `(env)`), keep origExpr!
          StaticEnv _ _ _ -> pure (Dynamic origExpr)
          _ -> pure res

peStringAppend :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> SExpr -> IO PEVal
peStringAppend fuelRef env locals depth headExpr argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure $ Dynamic (SPair headExpr argsExpr)
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef env locals (depth + 1)) argList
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

pePureCall :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> SExpr -> SExpr -> IO PEVal
pePureCall fuelRef env locals depth headExpr opVal argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure $ Dynamic (SPair headExpr argsExpr)
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef env locals (depth + 1)) argList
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
--   - Dynamic (IO / runtime) arguments are kept as a residual $let binding so IO is NEVER duplicated!
peIIFE :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> SExpr -> SExpr -> SExpr -> SExpr -> IO PEVal
peIIFE fuelRef env locals depth lamHead lamParams lamBody argsExpr origExpr = do
  mLamVal <- case lamHead of
    SSym (Sym sid _) -> lookupEnvIO sid env
    SOp _ -> pure (Just lamHead)
    _ -> pure Nothing
  case mLamVal of
    Just (SOp (OpVau vp vs (Just es) vb)) -> do
      mExp <- tryMacroExpand vp vs es vb (listToSExpr [lamParams, lamBody])
      case mExp of
        Just (SPair _ (SPair (SPair _ (SPair p' (SPair _ (SPair b' SNil)))) SNil)) ->
          peIIFEDirect fuelRef env locals depth p' b' argsExpr origExpr
        _ -> pure (Dynamic origExpr)
    _ -> pure (Dynamic origExpr)

peIIFEDirect :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> SExpr -> SExpr -> SExpr -> IO PEVal
peIIFEDirect fuelRef env locals depth p' b' argsExpr origExpr =
  case (extractParamSyms p', sexprToList argsExpr) of
    (Just paramSyms, Just argList) | length paramSyms == length argList -> do
      peArgs <- mapM (peExpr fuelRef env locals (depth + 1)) argList
      let pairs = zip paramSyms peArgs
          addLocal m (Sym sid txt, pv) = case pv of
            Static v -> IntMap.insert sid (Static v) m
            StaticSym v s -> IntMap.insert sid (StaticSym v s) m
            StaticEnv e l r -> IntMap.insert sid (StaticEnv e l r) m
            Dynamic _ -> IntMap.insert sid (Dynamic (SSym (Sym sid txt))) m
          locals' = foldl addLocal locals pairs
          dynBindings = [(SSym s, ast) | (s, Dynamic ast) <- pairs]
      bodyRes <- peExpr fuelRef env locals' (depth + 1) b'
      case dynBindings of
        [] -> pure bodyRes
        _ -> do
          bAst <- reifyIO bodyRes
          let letPairs = listToSExpr [listToSExpr [k, v] | (k, v) <- dynBindings]
           in pure $ Dynamic (listToSExpr [mkSym "$let", letPairs, bAst])
    _ -> pure (Dynamic origExpr)
  where
    extractParamSyms SNil = Just []
    extractParamSyms (SPair (SSym s) rest) = (s :) <$> extractParamSyms rest
    extractParamSyms _ = Nothing

peBegin :: FuelRef -> Env -> LocalMap -> Int -> [SExpr] -> IO PEVal
peBegin fuelRef env locals depth stmts = go locals [] stmts
  where
    go _ acc [] = wrapAcc (reverse acc) (Static SNil)
    go locs acc [lastE] = do
      r <- peExpr fuelRef env locs (depth + 1) lastE
      wrapAcc (reverse acc) r
    go locs acc (e : rest) = do
      r <- peExpr fuelRef env locs (depth + 1) e
      let locs' = case e of
            SPair (SSym (Sym _ txt)) (SPair (SSym (Sym sid _)) _)
              | txt == "$define!" || txt == "$set!" ->
                  IntMap.insert sid (Dynamic (mkSym "_")) locs
            _ -> locs
      case r of
        -- Pure discarded expression before final value -> dead code eliminated!
        Static _ -> go locs' acc rest
        StaticSym _ _ -> go locs' acc rest
        StaticEnv _ _ _ -> go locs' acc rest
        Dynamic (SPair (SSym (Sym _ "$begin")) inner) ->
          case sexprToList inner of
            Just innerList -> go locs' (reverse innerList ++ acc) rest
            Nothing -> go locs' (SPair (mkSym "$begin") inner : acc) rest
        Dynamic ast -> go locs' (ast : acc) rest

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

binSym :: BinOp -> SExpr
binSym BAdd = mkSym "+"
binSym BSub = mkSym "-"
binSym BMul = mkSym "*"
binSym BDiv = mkSym "/"
binSym BCons = mkSym "cons"
binSym BEq = mkSym "="
binSym BLt = mkSym "<"
