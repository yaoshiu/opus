{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

module SExpr
  ( SExpr (..),
    OpusVec (..),
    Sym (..),
    intern,
    mkSym,
    underscoreId,
    bumpDefVersion,
    bumpSetVersion,
    getSymVersion,
    getDefVersion,
    Env (..),
    envFrame,
    Frame,
    FrameData (..),
    Slot (..),
    tableSize,
    mkTable,
    emptyFrame,
    frameInsert,
    frameUpdate,
    frameLookup,
    envSymbols,
    Eval (..),
    Op (..),
    BinOp (..),
    CExpr (..),
    CExprIO (..),
    CompiledOp (..),
    CacheEntry (..),
    AppCache,
    PTree (..),
    ParamSpec (..),
    unicodeSize,
    EvalError (..),
    EvalResult,
    renderVal,
    displayError,
    asString,
    strToSExpr,
  )
where

import Control.Concurrent.Chan (Chan)
import Control.Concurrent.MVar (MVar)
import Control.Monad.Cont (MonadCont (..))
import Control.Monad.Except (MonadError (..))
import Control.Monad.Reader (MonadIO (..), MonadReader (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Exts
  ( Int (..),
    MutableArray#,
    RealWorld,
    SmallArray#,
    indexSmallArray#,
    newSmallArray#,
    sameMutableArray#,
    thawSmallArray#,
    unsafeFreezeSmallArray#,
    writeSmallArray#,
    (+#),
    (<#),
    (>=#),
  )
import GHC.ST (ST (..), runST)
import System.IO.Unsafe (unsafePerformIO)

unicodeSize :: Int
unicodeSize = 1114112

data Sym = Sym
  { symId :: !Int,
    symText :: !Text
  }

instance Eq Sym where
  {-# INLINE (==) #-}
  Sym a _ == Sym b _ = a == b

instance Ord Sym where
  {-# INLINE compare #-}
  compare (Sym _ a) (Sym _ b) = compare a b

symTable :: IORef (Int, Map.Map Text Sym, IntMap.IntMap Text)
symTable = unsafePerformIO $ newIORef (0, Map.empty, IntMap.empty)
{-# NOINLINE symTable #-}

intern :: Text -> Sym
intern t = unsafePerformIO $ atomicModifyIORef' symTable $ \st@(!nextId, m, rev) ->
  case Map.lookup t m of
    Just s -> (st, s)
    Nothing ->
      let !s = Sym nextId t
       in ((nextId + 1, Map.insert t s m, IntMap.insert nextId t rev), s)

{-# INLINE mkSym #-}
mkSym :: Text -> SExpr
mkSym = SSym . intern

underscoreId :: Int
underscoreId = symId (intern "_")
{-# NOINLINE underscoreId #-}

symVersionsRef :: IORef (IntMap.IntMap Int)
symVersionsRef = unsafePerformIO $ newIORef IntMap.empty
{-# NOINLINE symVersionsRef #-}

defVersionsRef :: IORef (IntMap.IntMap Int)
defVersionsRef = unsafePerformIO $ newIORef IntMap.empty
{-# NOINLINE defVersionsRef #-}

{-# INLINE bumpDefVersion #-}
bumpDefVersion :: Int -> IO ()
bumpDefVersion !sid = do
  atomicModifyIORef' symVersionsRef $ \m -> (IntMap.insertWith (+) sid 1 m, ())
  atomicModifyIORef' defVersionsRef $ \m -> (IntMap.insertWith (+) sid 1 m, ())

{-# INLINE bumpSetVersion #-}
bumpSetVersion :: Int -> IO ()
bumpSetVersion !sid =
  atomicModifyIORef' symVersionsRef $ \m -> (IntMap.insertWith (+) sid 1 m, ())

{-# INLINE getSymVersion #-}
getSymVersion :: Int -> IO Int
getSymVersion !sid = IntMap.findWithDefault 0 sid <$> readIORef symVersionsRef

{-# INLINE getDefVersion #-}
getDefVersion :: Int -> IO Int
getDefVersion !sid = IntMap.findWithDefault 0 sid <$> readIORef defVersionsRef

data OpusVec = OpusVec !Int (MutableArray# RealWorld SExpr)

instance Eq OpusVec where
  OpusVec _ a == OpusVec _ b = case sameMutableArray# a b of
    1# -> True
    _ -> False

data SExpr
  = SNil
  | SSym !Sym
  | SBool !Bool
  | SInt !Int
  | SNum !Integer
  | SPair !SExpr !SExpr
  | SOp !Op
  | SChar !Char
  | SThread !(MVar EvalResult)
  | SChan !(Chan SExpr)
  | SMVar !(MVar SExpr)
  | SRef !(IORef SExpr)
  | SVec !OpusVec
  | SDict !(IORef (Map.Map SExpr SExpr))
  | SText !Text
  | SFloat !Double

instance Eq SExpr where
  SNil == SNil = True
  SSym a == SSym b = a == b
  SBool a == SBool b = a == b
  SInt a == SInt b = a == b
  SInt a == SNum b = toInteger a == b
  SNum a == SInt b = a == toInteger b
  SNum a == SNum b = a == b
  SFloat a == SFloat b = a == b
  SFloat a == SInt b = a == fromIntegral b
  SInt a == SFloat b = fromIntegral a == b
  SFloat a == SNum b = a == fromInteger b
  SNum a == SFloat b = fromInteger a == b
  SPair a1 a2 == SPair b1 b2 = a1 == b1 && a2 == b2
  SChar a == SChar b = a == b
  SRef a == SRef b = a == b
  SVec a == SVec b = a == b
  SDict a == SDict b = a == b
  SText a == SText b = a == b
  _ == _ = False

instance Ord SExpr where
  compare SNil SNil = EQ
  compare SNil _ = LT
  compare _ SNil = GT
  compare (SSym a) (SSym b) = compare a b
  compare (SSym _) _ = LT
  compare _ (SSym _) = GT
  compare (SBool a) (SBool b) = compare a b
  compare (SBool _) _ = LT
  compare _ (SBool _) = GT
  compare (SInt a) (SInt b) = compare a b
  compare (SInt a) (SNum b) = compare (toInteger a) b
  compare (SNum a) (SInt b) = compare a (toInteger b)
  compare (SNum a) (SNum b) = compare a b
  compare (SFloat a) (SFloat b) = compare a b
  compare (SFloat a) (SInt b) = compare a (fromIntegral b)
  compare (SInt a) (SFloat b) = compare (fromIntegral a) b
  compare (SFloat a) (SNum b) = compare a (fromInteger b)
  compare (SNum a) (SFloat b) = compare (fromInteger a) b
  compare (SInt _) _ = LT
  compare _ (SInt _) = GT
  compare (SNum _) _ = LT
  compare _ (SNum _) = GT
  compare (SFloat _) _ = LT
  compare _ (SFloat _) = GT
  compare (SPair a1 a2) (SPair b1 b2) = compare a1 b1 <> compare a2 b2
  compare (SPair _ _) _ = LT
  compare _ (SPair _ _) = GT
  compare (SOp _) (SOp _) = GT
  compare (SOp _) _ = LT
  compare _ (SOp _) = GT
  compare (SChar a) (SChar b) = compare a b
  compare (SChar _) _ = LT
  compare _ (SChar _) = GT
  compare (SText a) (SText b) = compare a b
  compare (SText _) _ = LT
  compare _ (SText _) = GT
  compare _ _ = GT

data PTree
  = PWild
  | PSym !Int
  | PNil
  | PPair !PTree !PTree

data ParamSpec
  = PExact ![Maybe Int] !Int
  | PVar ![Maybe Int] !Int !(Maybe Int)
  | PTreeSpec !PTree

data BinOp
  = BAdd
  | BSub
  | BMul
  | BDiv
  | BCons
  | BEq
  | BLt

data CExpr
  = CLit !SExpr
  | CLocal0
  | CLocal1
  | CLocal2
  | CLocal !Int
  | CLet !Int !CExpr !CExpr
  | CIf !CExpr !CExpr !CExpr
  | CIfEq !CExpr !CExpr !CExpr !CExpr
  | CIfLt !CExpr !CExpr !CExpr !CExpr
  | CIfNull !CExpr !CExpr !CExpr
  | CBin !BinOp !CExpr !CExpr
  | CAddInt !CExpr !Int
  | CSubInt !CExpr !Int
  | CCar !CExpr
  | CCdr !CExpr
  | CCallLocal0_1 !CExpr
  | CCallLocal0_2 !CExpr !CExpr
  | CSelfCall0
  | CSelfCall1 !CExpr
  | CSelfCall2 !CExpr !CExpr
  | CSelfCall3 !CExpr !CExpr !CExpr
  | CSelfCallN ![CExpr]
  | CSelfTail0
  | CSelfTail1 !CExpr
  | CSelfTail2 !CExpr !CExpr
  | CSelfTail3 !CExpr !CExpr !CExpr
  | CSelfTailN ![CExpr]

data CExprIO
  = CIOLit !SExpr
  | CIOLocal0
  | CIOLexGet !Frame !Int
  | CIOSet !Frame !Int !CExprIO
  | CIOBegin !CExprIO !CExprIO
  | CIOIfEq !CExprIO !CExprIO !CExprIO !CExprIO
  | CIOAddInt !CExprIO !Int
  | CIOSubInt !CExprIO !Int
  | CIOCall0 !(IO EvalResult)
  | CIOSelfTail1 !CExprIO

data CompiledOp
  = COp0 !(() -> (# SExpr | EvalError #))
  | COp1 !(SExpr -> (# SExpr | EvalError #))
  | COp2 !(SExpr -> SExpr -> (# SExpr | EvalError #))
  | COp3 !(SExpr -> SExpr -> SExpr -> (# SExpr | EvalError #))
  | COpN !([SExpr] -> (# SExpr | EvalError #))
  | COp2HO !(CExpr)
  | COp3HO !(CExpr)
  | CIOOp0 !(IO EvalResult)
  | CIOOp1 !(SExpr -> IO EvalResult)

data CacheEntry = CacheEntry
  { ceSymDeps :: ![(Int, Int)],
    ceDefDeps :: ![(Int, Int)],
    ceCompiled :: !(Maybe CompiledOp),
    ceTier :: !Int,
    ceTier2Pending :: !(Maybe (Int, CExpr, Text, IORef Int, IORef Bool))
  }

type AppCache = IORef (Maybe CacheEntry)

data Op
  = Op !(SExpr -> Eval SExpr)
  | OpIO !(SExpr -> Eval SExpr)
  | OpVauCtor !(SExpr -> Eval SExpr)
  | OpVau !Env !ParamSpec !(Maybe Int) !SExpr
  | OpIf
  | OpBegin
  | OpDef
  | OpSet
  | OpComptime
  | OpCallCC
  | OpCont !(SExpr -> IO EvalResult)
  | OpEnv !Env
  | OpProj1
  | OpProjHead
  | OpProjTail
  | OpBin !BinOp
  | OpApp0 !Env !SExpr !AppCache
  | OpApp1 !Env !Int !SExpr !AppCache
  | OpApp2 !Env !Int !Int !SExpr !AppCache
  | OpApp3 !Env !Int !Int !Int !SExpr !AppCache
  | OpAppN !Env ![Int] !Int !SExpr !AppCache

instance Eq Op where
  _ == _ = False

instance Ord Op where
  _ <= _ = False

data Slot
  = SEmpty
  | SVal !SExpr

tableSize :: Int
tableSize = 64

data FrameData
  = FEmpty
  | F1 !Int !SExpr
  | F2 !Int !SExpr !Int !SExpr
  | F3 !Int !SExpr !Int !SExpr !Int !SExpr
  | FTable (SmallArray# Slot) !(IntMap.IntMap SExpr)

type Frame = IORef FrameData

emptyFrame :: IO Frame
emptyFrame = newIORef FEmpty

mkTable :: [(Int, SExpr)] -> FrameData
mkTable entries = runST $ ST $ \s0 ->
  case newSmallArray# 64# SEmpty s0 of
    (# s1, marr #) -> go entries IntMap.empty marr s1
  where
    go [] !overflow marr s =
      case unsafeFreezeSmallArray# marr s of
        (# s', arr #) -> (# s', FTable arr overflow #)
    go ((I# k#, v) : rest) !overflow marr s
      | 1# <- k# >=# 0#,
        1# <- k# <# 64# =
          case writeSmallArray# marr k# (SVal v) s of
            s' -> go rest overflow marr s'
      | otherwise = go rest (IntMap.insert (I# k#) v overflow) marr s

tableSet :: Int -> SExpr -> SmallArray# Slot -> SmallArray# Slot
tableSet (I# k#) v arr = case runST $ ST $ \s0 ->
  case thawSmallArray# arr 0# 64# s0 of
    (# s1, marr #) ->
      case writeSmallArray# marr k# (SVal v) s1 of
        s2 ->
          case unsafeFreezeSmallArray# marr s2 of
            (# s3, arr' #) -> (# s3, SmallArrBox arr' #)
  of
  SmallArrBox arr' -> arr'

data SmallArrBox = SmallArrBox (SmallArray# Slot)

{-# INLINE frameLookup #-}
frameLookup :: Int -> FrameData -> Maybe SExpr
frameLookup _ FEmpty = Nothing
frameLookup !k (F1 k1 v1)
  | k == k1 = Just v1
  | otherwise = Nothing
frameLookup !k (F2 k1 v1 k2 v2)
  | k == k1 = Just v1
  | k == k2 = Just v2
  | otherwise = Nothing
frameLookup !k (F3 k1 v1 k2 v2 k3 v3)
  | k == k1 = Just v1
  | k == k2 = Just v2
  | k == k3 = Just v3
  | otherwise = Nothing
frameLookup (I# k#) (FTable arr m)
  | 1# <- k# >=# 0#,
    1# <- k# <# 64# =
      case indexSmallArray# arr k# of
        (# SVal v #) -> Just v
        (# SEmpty #) -> Nothing
  | otherwise = IntMap.lookup (I# k#) m

frameInsert :: Int -> SExpr -> FrameData -> FrameData
frameInsert !k !v FEmpty = F1 k v
frameInsert !k !v (F1 k1 v1)
  | k == k1 = F1 k v
  | otherwise = F2 k1 v1 k v
frameInsert !k !v (F2 k1 v1 k2 v2)
  | k == k1 = F2 k v k2 v2
  | k == k2 = F2 k1 v1 k v
  | otherwise = F3 k1 v1 k2 v2 k v
frameInsert !k !v (F3 k1 v1 k2 v2 k3 v3)
  | k == k1 = F3 k v k2 v2 k3 v3
  | k == k2 = F3 k1 v1 k v k3 v3
  | k == k3 = F3 k1 v1 k2 v2 k v
  | otherwise = mkTable [(k1, v1), (k2, v2), (k3, v3), (k, v)]
frameInsert !k !v (FTable arr m)
  | k >= 0 && k < tableSize = FTable (tableSet k v arr) m
  | otherwise = FTable arr (IntMap.insert k v m)

frameUpdate :: Int -> SExpr -> FrameData -> Maybe FrameData
frameUpdate _ _ FEmpty = Nothing
frameUpdate !k !v (F1 k1 _)
  | k == k1 = Just (F1 k v)
  | otherwise = Nothing
frameUpdate !k !v (F2 k1 v1 k2 v2)
  | k == k1 = Just (F2 k v k2 v2)
  | k == k2 = Just (F2 k1 v1 k v)
  | otherwise = Nothing
frameUpdate !k !v (F3 k1 v1 k2 v2 k3 v3)
  | k == k1 = Just (F3 k v k2 v2 k3 v3)
  | k == k2 = Just (F3 k1 v1 k v k3 v3)
  | k == k3 = Just (F3 k1 v1 k2 v2 k v)
  | otherwise = Nothing
frameUpdate k@(I# k#) !v (FTable arr m)
  | 1# <- k# >=# 0#,
    1# <- k# <# 64# =
      case indexSmallArray# arr k# of
        (# SVal _ #) -> Just (FTable (tableSet k v arr) m)
        (# SEmpty #) -> Nothing
  | IntMap.member k m = Just (FTable arr (IntMap.insert k v m))
  | otherwise = Nothing

frameKeys :: FrameData -> [Int]
frameKeys FEmpty = []
frameKeys (F1 k1 _) = [k1]
frameKeys (F2 k1 _ k2 _) = [k1, k2]
frameKeys (F3 k1 _ k2 _ k3 _) = [k1, k2, k3]
frameKeys (FTable arr m) = go 0# (IntMap.keys m)
  where
    go i# acc
      | 1# <- i# <# 64# = case indexSmallArray# arr i# of
          (# SVal _ #) -> go (i# +# 1#) (I# i# : acc)
          (# SEmpty #) -> go (i# +# 1#) acc
      | otherwise = acc

envSymbols :: Env -> IO [Text]
envSymbols env = do
  (_, _, rev) <- readIORef symTable
  let go (EnvRoot frameRef) = do
        fd <- readIORef frameRef
        pure $ mapMaybe (`IntMap.lookup` rev) (frameKeys fd)
      go (EnvChild p frameRef) = do
        fd <- readIORef frameRef
        let cur = mapMaybe (`IntMap.lookup` rev) (frameKeys fd)
        (cur ++) <$> go p
  go env

data Env
  = EnvRoot !Frame
  | EnvChild !Env !Frame

{-# INLINE envFrame #-}
envFrame :: Env -> Frame
envFrame (EnvRoot f) = f
envFrame (EnvChild _ f) = f

instance Eq Env where
  _ == _ = False

instance Ord Env where
  _ <= _ = False

data EvalError
  = TypeError !Text
  | ArityError !Int !Int
  | RuntimeError !Text

type EvalResult = Either EvalError SExpr

newtype Eval a = Eval
  { unEval :: Env -> (a -> IO EvalResult) -> IO EvalResult
  }

instance Functor Eval where
  {-# INLINE fmap #-}
  fmap f (Eval m) = Eval $ \env k -> m env (k . f)

instance Applicative Eval where
  {-# INLINE pure #-}
  pure x = Eval $ \_ k -> k x
  {-# INLINE (<*>) #-}
  Eval mf <*> Eval mx = Eval $ \env k -> mf env (\f -> mx env (k . f))

instance Monad Eval where
  {-# INLINE (>>=) #-}
  Eval m >>= f = Eval $ \env k -> m env (\a -> unEval (f a) env k)

instance MonadIO Eval where
  {-# INLINE liftIO #-}
  liftIO io = Eval $ \_ k -> io >>= k

instance MonadReader Env Eval where
  {-# INLINE ask #-}
  ask = Eval $ \env k -> k env
  {-# INLINE local #-}
  local f (Eval m) = Eval $ \env k -> m (f env) k

instance MonadError EvalError Eval where
  {-# INLINE throwError #-}
  throwError e = Eval $ \_ _ -> pure (Left e)
  {-# INLINE catchError #-}
  catchError (Eval m) h = Eval $ \env k -> do
    res <- m env k
    case res of
      Left e -> unEval (h e) env k
      Right v -> pure (Right v)

instance MonadCont Eval where
  {-# INLINE callCC #-}
  callCC f = Eval $ \env k -> unEval (f (\a -> Eval $ \_ _ -> k a)) env k

asString :: SExpr -> Maybe String
asString SNil = Just ""
asString (SPair (SChar c) rest) =
  case asString rest of
    Just s -> Just (c : s)
    Nothing -> Nothing
asString _ = Nothing

strToSExpr :: String -> SExpr
strToSExpr = foldr (SPair . SChar) SNil

renderVal :: Bool -> SExpr -> Text
renderVal _ (SInt n) = T.show n
renderVal _ (SNum n) = T.show n
renderVal _ (SFloat d) = T.pack (show d)
renderVal _ SNil = "()"
renderVal _ (SBool True) = "true"
renderVal _ (SBool False) = "false"
renderVal render (SSym (Sym _ s)) = (if render then "'" else "") <> s
renderVal _ (SOp {}) = "#<operative>"
renderVal _ (SThread _) = "#<thread>"
renderVal _ (SChan _) = "#<chan>"
renderVal _ (SMVar _) = "#<mvar>"
renderVal _ (SRef _) = "#<ref>"
renderVal _ (SVec (OpusVec n _)) = "#<vec:" <> T.show n <> ">"
renderVal _ (SDict _) = "#<dict>"
renderVal render (SText t) = if render then T.show t else t
renderVal render lst@(SPair l r) =
  case asString lst of
    Just s -> if render then T.show s else T.pack s
    Nothing ->
      let showTail SNil = ""
          showTail (SPair left right) =
            " " <> renderVal render left <> showTail right
          showTail right = " . " <> renderVal render right
       in "(" <> renderVal render l <> showTail r <> ")"
renderVal True (SChar c) = case c of
  ' ' -> "#\\w"
  '\n' -> "#\\n"
  '\t' -> "#\\t"
  _ -> T.pack $ '#' : [c]
renderVal False (SChar c) = T.pack [c]

displayError :: EvalError -> Text
displayError (TypeError msg) = "TypeError: " <> msg
displayError (ArityError l r) =
  "ArityError: expected "
    <> T.show l
    <> " got "
    <> T.show r
displayError (RuntimeError msg) = "RuntimeError: " <> msg
