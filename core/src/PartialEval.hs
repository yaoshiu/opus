{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}

module PartialEval
  ( partialEval,
  )
where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import Data.Text (Text)
import qualified Data.Text as T
import Eval (apply, lookupEnvIO, runEval, tryMacroExpand)
import SExpr
  ( BinOp (..),
    Env (..),
    Op (..),
    SExpr (..),
    Sym (..),
    mkSym,
  )

-- | Binding-time / Effect-tracked value during partial evaluation:
--   Static v    : pure compile-time known value (zero IO / mutation)
--   Dynamic ast : residual Opus AST depending on IO, mutation, or unknown runtime input
data PEVal
  = Static !SExpr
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
reify :: PEVal -> SExpr
reify (Dynamic ast) = ast
reify (Static v) = quoteVal v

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

-- | Known pure built-in primitives safe to fold when all arguments are Static.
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

-- | Collect all symbols mutated by $define! or $set! in an AST so we treat them as Dynamic.
collectMutated :: SExpr -> [Int]
collectMutated (SPair (SSym (Sym _ txt)) (SPair (SSym (Sym sid _)) rest))
  | txt == "$define!" || txt == "$set!" = sid : collectMutated rest
collectMutated (SPair h t) = collectMutated h ++ collectMutated t
collectMutated _ = []

-- | Run partial evaluation on an Opus AST in the given environment.
-- Evaluates all pure sub-computations and expands pure $vau macros at compile time,
-- while preserving all IO / impure calls and runtime-dependent branches intact.
partialEval :: Env -> SExpr -> IO SExpr
partialEval env ast = do
  fuelRef <- newIORef 100000
  let mutated = IntMap.fromList [(sid, Dynamic (mkSym "_")) | sid <- collectMutated ast]
  res <- peExpr fuelRef env mutated 0 ast
  pure (reify res)

peExpr :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> IO PEVal
peExpr _ _ _ _ v@(SInt _) = pure (Static v)
peExpr _ _ _ _ v@(SNum _) = pure (Static v)
peExpr _ _ _ _ v@(SBool _) = pure (Static v)
peExpr _ _ _ _ SNil = pure (Static SNil)
peExpr _ _ _ _ v@(SChar _) = pure (Static v)
peExpr _ _ _ _ v@(SOp _) = pure (Static v)
peExpr _ env locals _ sym@(SSym (Sym sid txt)) =
  case IntMap.lookup sid locals of
    Just (Static v) -> pure (Static v)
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
            _ -> pure (Dynamic sym)
peExpr fuelRef env locals !depth expr@(SPair headExpr argsExpr)
  | depth > 64 = pure (Dynamic expr)
  | otherwise = do
      ok <- consumeFuel fuelRef
      if not ok
        then pure (Dynamic expr)
        else case headExpr of
          SSym (Sym sid txt) ->
            case IntMap.lookup sid locals of
              Just _ -> peCallResidual fuelRef env locals depth headExpr argsExpr
              Nothing -> do
                mOp <- lookupEnvIO sid env
                case mOp of
                  Just opVal -> peDispatch fuelRef env locals depth headExpr txt opVal argsExpr
                  Nothing -> peCallResidual fuelRef env locals depth headExpr argsExpr
          SOp op ->
            peDispatch fuelRef env locals depth headExpr "" (SOp op) argsExpr
          -- Immediately-invoked lambda (IIFE), e.g. from $let / $let* expansion!
          SPair lamHead (SPair lamParams (SPair lamBody SNil)) ->
            peIIFE fuelRef env locals depth lamHead lamParams lamBody argsExpr expr
          _ -> peCallResidual fuelRef env locals depth headExpr argsExpr
peExpr _ _ _ _ other = pure (Static other)

peCallResidual :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> SExpr -> IO PEVal
peCallResidual fuelRef env locals depth headExpr argsExpr =
  case sexprToList argsExpr of
    Nothing -> pure (Dynamic (SPair headExpr argsExpr))
    Just argList -> do
      peArgs <- mapM (peExpr fuelRef env locals (depth + 1)) argList
      pure $ Dynamic (SPair headExpr (listToSExpr (map reify peArgs)))

peDispatch :: FuelRef -> Env -> LocalMap -> Int -> SExpr -> Text -> SExpr -> SExpr -> IO PEVal
peDispatch fuelRef env locals depth headExpr name opVal argsExpr = case opVal of
  -- $if: eliminate dead branch when condition is Static!
  SOp OpIf -> case argsExpr of
    SPair c (SPair t (SPair f SNil)) -> do
      pc <- peExpr fuelRef env locals (depth + 1) c
      case pc of
        Static (SBool False) -> peExpr fuelRef env locals (depth + 1) f
        Static _ -> peExpr fuelRef env locals (depth + 1) t
        Dynamic cAst -> do
          pt <- peExpr fuelRef env locals (depth + 1) t
          pf <- peExpr fuelRef env locals (depth + 1) f
          pure $ Dynamic (listToSExpr [mkSym "$if", cAst, reify pt, reify pf])
    _ -> pure $ Dynamic (SPair headExpr argsExpr)

  -- $begin: drop pure discarded statements, preserve IO statements in order!
  SOp OpBegin -> case sexprToList argsExpr of
    Nothing -> pure $ Dynamic (SPair headExpr argsExpr)
    Just [] -> pure (Static SNil)
    Just stmts -> peBegin fuelRef env locals depth stmts

  -- $define! / $set!: preserve side effect, but partially evaluate RHS!
  SOp OpDef -> case argsExpr of
    SPair lhs (SPair rhs SNil) -> do
      prhs <- peExpr fuelRef env locals (depth + 1) rhs
      pure $ Dynamic (listToSExpr [mkSym "$define!", lhs, reify prhs])
    _ -> pure $ Dynamic (SPair headExpr argsExpr)
  SOp OpSet -> case argsExpr of
    SPair lhs (SPair rhs SNil) -> do
      prhs <- peExpr fuelRef env locals (depth + 1) rhs
      pure $ Dynamic (listToSExpr [mkSym "$set!", lhs, reify prhs])
    _ -> pure $ Dynamic (SPair headExpr argsExpr)

  -- Pure binary primitives (+, -, *, /, cons, =, <)
  SOp (OpBin b) -> case argsExpr of
    SPair l (SPair r SNil) -> do
      pl <- peExpr fuelRef env locals (depth + 1) l
      pr <- peExpr fuelRef env locals (depth + 1) r
      case (pl, pr) of
        (Static vl, Static vr) -> do
          res <- runEval env (apply (SOp (OpBin b)) (listToSExpr [quoteVal vl, quoteVal vr]))
          case res of
            Right v -> pure (Static v)
            Left _ -> pure $ Dynamic (listToSExpr [binSym b, reify pl, reify pr])
        _ -> pure $ Dynamic (listToSExpr [binSym b, reify pl, reify pr])
    _ -> peCallResidual fuelRef env locals depth headExpr argsExpr

  -- $quote: ($vau (x) _ x) -> returns Static AST immediately!
  SOp OpProj1 -> case argsExpr of
    SPair x SNil -> pure (Static x)
    _ -> pure $ Dynamic (SPair headExpr argsExpr)

  -- Pure $vau macros (e.g. $let, $let*, $and, $or, $cond, $when, $unless, user $vau macros!)
  SOp (OpVau vauParent vauSpec (Just envSid) vauBody) | not (isImpureName name) -> do
    mExp <- tryMacroExpand vauParent vauSpec envSid vauBody argsExpr
    case mExp of
      Just expanded -> peExpr fuelRef env locals (depth + 1) expanded
      Nothing -> pure $ Dynamic (SPair headExpr argsExpr)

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

  -- Known pure built-in applicatives (string-append, show, string-length, ...)
  _
    | name == "string-append" ->
        peStringAppend fuelRef env locals depth headExpr argsExpr
    | isPureBuiltinName name ->
        pePureCall fuelRef env locals depth headExpr opVal argsExpr
    | otherwise ->
        -- Impure / IO primitive: never execute at compile time, only partially evaluate its args!
        peCallResidual fuelRef env locals depth headExpr argsExpr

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
        xs -> pure $ Dynamic (SPair (mkSym "string-append") (listToSExpr (map reify xs)))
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
            Left _ -> pure $ Dynamic (SPair headExpr (listToSExpr (map reify peArgs)))
        Nothing ->
          pure $ Dynamic (SPair headExpr (listToSExpr (map reify peArgs)))
  where
    getStatic (Static v) = Just v
    getStatic (Dynamic _) = Nothing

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
          case (extractParamSyms p', sexprToList argsExpr) of
            (Just paramSyms, Just argList) | length paramSyms == length argList -> do
              peArgs <- mapM (peExpr fuelRef env locals (depth + 1)) argList
              let pairs = zip paramSyms peArgs
                  -- Split into Static (compile-time folded) vs Dynamic (residual $let bindings)
                  addLocal m (Sym sid txt, pv) = case pv of
                    Static v -> IntMap.insert sid (Static v) m
                    Dynamic _ -> IntMap.insert sid (Dynamic (SSym (Sym sid txt))) m
                  locals' = foldl addLocal locals pairs
                  dynBindings = [(SSym s, ast) | (s, Dynamic ast) <- pairs]
              bodyRes <- peExpr fuelRef env locals' (depth + 1) b'
              case dynBindings of
                [] -> pure bodyRes
                _ ->
                  let letPairs = listToSExpr [listToSExpr [k, v] | (k, v) <- dynBindings]
                   in pure $ Dynamic (listToSExpr [mkSym "$let", letPairs, reify bodyRes])
            _ -> pure (Dynamic origExpr)
        _ -> pure (Dynamic origExpr)
    _ -> pure (Dynamic origExpr)
  where
    extractParamSyms SNil = Just []
    extractParamSyms (SPair (SSym s) rest) = (s :) <$> extractParamSyms rest
    extractParamSyms _ = Nothing

peBegin :: FuelRef -> Env -> LocalMap -> Int -> [SExpr] -> IO PEVal
peBegin fuelRef env locals depth stmts = go locals [] stmts
  where
    go _ acc [] = pure $ wrapAcc (reverse acc) (Static SNil)
    go locs acc [lastE] = do
      r <- peExpr fuelRef env locs (depth + 1) lastE
      pure $ wrapAcc (reverse acc) r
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
        Dynamic ast -> go locs' (ast : acc) rest

    wrapAcc [] finalVal = finalVal
    wrapAcc dynPrefix finalVal =
      Dynamic (SPair (mkSym "$begin") (listToSExpr (dynPrefix ++ [reify finalVal])))

binSym :: BinOp -> SExpr
binSym BAdd = mkSym "+"
binSym BSub = mkSym "-"
binSym BMul = mkSym "*"
binSym BDiv = mkSym "/"
binSym BCons = mkSym "cons"
binSym BEq = mkSym "="
binSym BLt = mkSym "<"
