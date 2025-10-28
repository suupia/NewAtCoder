-- toy-lib: https://github.com/toyboot4e/toy-lib
{- ORMOLU_DISABLE -}
{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-top-binds -Wno-orphans #-}
{-# LANGUAGE BlockArguments        #-}
{-# LANGUAGE CPP                   #-}
{-# LANGUAGE DataKinds             #-}
{-# LANGUAGE DefaultSignatures     #-}
{-# LANGUAGE DerivingVia           #-}
{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE MagicHash             #-}
{-# LANGUAGE MultiWayIf            #-}
{-# LANGUAGE NumDecimals           #-}
{-# LANGUAGE PatternSynonyms       #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RecordWildCards       #-}
{-# LANGUAGE StandaloneDeriving    #-}
{-# LANGUAGE StrictData            #-}
{-# LANGUAGE TypeFamilies          #-}
import           Control.Applicative
import           Control.DeepSeq
import           Control.Exception                 (assert)
import           Control.Monad
import           Control.Monad.Extra               hiding (loop)
import           Control.Monad.Fix
import           Control.Monad.IO.Class
import           Control.Monad.Primitive
import           Control.Monad.ST
import           Control.Monad.State.Class
import           Control.Monad.Trans               (MonadTrans, lift)
import           Control.Monad.Trans.Cont
import           Control.Monad.Trans.Maybe
import           Control.Monad.Trans.State.Strict  (State, StateT (..),
                                                    evalState, evalStateT,
                                                    execState, execStateT,
                                                    runState, runStateT)
import qualified Data.Array                        as A
import           Data.Array.IArray
import           Data.Array.IO
import           Data.Array.MArray
import           Data.Array.ST
import           Data.Array.Unboxed                (UArray)
import           Data.Array.Unsafe
import           Data.Bifunctor
import           Data.Bit
import           Data.Bits
import           Data.Bool                         (bool)
import           Data.Bool.HT
import qualified Data.ByteString.Builder           as BSB
import qualified Data.ByteString.Char8             as BS
import qualified Data.ByteString.Unsafe            as BSU
import           Data.Char
import           Data.Coerce
import           Data.Either
import           Data.Foldable
import           Data.Function                     (on)
import           Data.Functor
import           Data.Functor.Identity
import           Data.Hashable
import qualified Data.HashMap.Strict               as HM
import qualified Data.HashSet                      as HS
import qualified Data.Heap                         as H
import qualified Data.IntMap.Strict                as IM
import qualified Data.IntSet                       as IS
import           Data.IORef
import           Data.IORef.Extra
import qualified Data.Ix.Enum                      as HT
import           Data.Kind
import           Data.List.Extra                   hiding (merge, nubOn)
import qualified Data.List.HT                      as HT
import qualified Data.Map.Strict                   as M
import           Data.Maybe
import           Data.Ord
import           Data.Primitive.MutVar
import           Data.Proxy
import           Data.Ratio
import           Data.Semigroup
import qualified Data.Sequence                     as Seq
import qualified Data.Set                          as S
import           Data.STRef
import           Data.Tuple.Extra                  hiding (first, second)
import qualified Data.Vector                       as V
import qualified Data.Vector.Algorithms.Intro      as VAI
import qualified Data.Vector.Algorithms.Merge      as VAM
import qualified Data.Vector.Algorithms.Radix      as VAR
import qualified Data.Vector.Algorithms.Search     as VAS
import qualified Data.Vector.Fusion.Bundle         as FB
import qualified Data.Vector.Fusion.Bundle.Monadic as MB
import qualified Data.Vector.Fusion.Bundle.Size    as MB
import qualified Data.Vector.Fusion.Stream.Monadic as MS
import qualified Data.Vector.Generic               as G
import qualified Data.Vector.Generic.Mutable       as GM
import qualified Data.Vector.Mutable               as VM
import qualified Data.Vector.Primitive             as P
import qualified Data.Vector.Unboxed               as U
import qualified Data.Vector.Unboxed.Base          as U
import qualified Data.Vector.Unboxed.Mutable       as UM
import           Data.Word
import           Debug.Trace
import           GHC.Exts                          (proxy#)
import           GHC.Float                         (int2Float)
import           GHC.Ix                            (unsafeIndex)
import           GHC.Stack                         (HasCallStack)
import           GHC.TypeLits
import           Numeric.Extra
import           System.Exit                       (exitSuccess)
import           System.IO
import           System.Random
import           System.Random.Stateful
import qualified Test.QuickCheck                   as QC
import           Text.Printf
import           Unsafe.Coerce
class (Ix i, U.Unbox i) => Unindex i where { unindex :: (i, i) -> Int -> i};instance Unindex Int where { {-# INLINE unindex #-}; unindex _ !v = v};instance Unindex (Int, Int) where { {-# INLINE unindex #-}; unindex ((!y0, !x0), (!_, !x1)) !yx = let { !w = x1 - x0 + 1; (!dy, !dx) = yx `quotRem` w} in (y0 + dy, x0 + dx)};instance Unindex (Int, Int, Int) where { {-# INLINE unindex #-}; unindex ((!z0, !y0, !x0), (!_, !y1, !x1)) !zyx = let { !h = y1 - y0 + 1; !w = x1 - x0 + 1; (!dz, !yx) = zyx `quotRem` (h * w); (!dy, !dx) = yx `quotRem` w} in (z0 + dz, y0 + dy, x0 + dx)};instance Unindex (Int, Int, Int, Int) where { {-# INLINE unindex #-}; unindex ((!b3, !b2, !b1, !b0), (!_, !x2, !x1, !x0)) !pos3 = let { !w2 = x2 - b2 + 1; !w1 = x1 - b1 + 1; !w0 = x0 - b0 + 1; (!y3, !pos2) = pos3 `quotRem` (w2 * w1 * w0); (!y2, !pos1) = pos2 `quotRem` (w1 * w0); (!y1, !y0) = pos1 `quotRem` w0} in (b3 + y3, b2 + y2, b1 + y1, b0 + y0)};instance Unindex ((Int, Int), (Int, Int)) where { {-# INLINE unindex #-}; unindex (((!b3, !b2), (!b1, !b0)), ((!_, !x2), (!x1, !x0))) !pos3 = let { !w2 = x2 - b2 + 1; !w1 = x1 - b1 + 1; !w0 = x0 - b0 + 1; (!y3, !pos2) = pos3 `quotRem` (w2 * w1 * w0); (!y2, !pos1) = pos2 `quotRem` (w1 * w0); (!y1, !y0) = pos1 `quotRem` w0} in ((b3 + y3, b2 + y2), (b1 + y1, b0 + y0))};{-# INLINE endlBSB #-};endlBSB :: BSB.Builder;endlBSB = BSB.char7 '\n';{-# INLINE putBSB #-};putBSB :: (MonadIO m) => BSB.Builder -> m ();putBSB = liftIO . BSB.hPutBuilder stdout;{-# INLINE putLnBSB #-};putLnBSB :: (MonadIO m) => BSB.Builder -> m ();putLnBSB = liftIO . BSB.hPutBuilder stdout . (<> endlBSB);{-# INLINE wsBSB #-};wsBSB :: BSB.Builder;wsBSB = BSB.char7 ' ';class ShowBSB a where { showBSB :: a -> BSB.Builder; {-# INLINE showBSB #-}; default showBSB :: (Show a) => a -> BSB.Builder; showBSB = BSB.string8 . show};instance ShowBSB Int where { {-# INLINE showBSB #-}; showBSB = BSB.intDec};instance ShowBSB Integer where { {-# INLINE showBSB #-}; showBSB = BSB.integerDec};instance ShowBSB Float where { {-# INLINE showBSB #-}; showBSB = BSB.floatDec};instance ShowBSB Double where { {-# INLINE showBSB #-}; showBSB = BSB.doubleDec};instance ShowBSB Char where { {-# INLINE showBSB #-}; showBSB = BSB.char7};instance ShowBSB String where { {-# INLINE showBSB #-}; showBSB = BSB.string8};instance ShowBSB BS.ByteString where { {-# INLINE showBSB #-}; showBSB = BSB.byteString};instance ShowBSB BSB.Builder where { {-# INLINE showBSB #-}; showBSB = id};instance (ShowBSB a, ShowBSB b) => ShowBSB (a, b) where { {-# INLINE showBSB #-}; showBSB (!a, !b) = showBSB a <> BSB.string7 " " <> showBSB b};instance (ShowBSB a, ShowBSB b, ShowBSB c) => ShowBSB (a, b, c) where { {-# INLINE showBSB #-}; showBSB (!a, !b, !c) = showBSB a <> BSB.string7 " " <> showBSB b <> BSB.string7 " " <> showBSB c};instance (ShowBSB a, ShowBSB b, ShowBSB c, ShowBSB d) => ShowBSB (a, b, c, d) where { {-# INLINE showBSB #-}; showBSB (!a, !b, !c, !d) = showBSB a <> BSB.string7 " " <> showBSB b <> BSB.string7 " " <> showBSB c <> BSB.string7 " " <> showBSB d};{-# INLINE showLnBSB #-};showLnBSB :: (ShowBSB a) => a -> BSB.Builder;showLnBSB = (<> endlBSB) . showBSB;{-# INLINE printBSB #-};printBSB :: (ShowBSB a, MonadIO m) => a -> m ();printBSB = putBSB . showLnBSB;{-# INLINE concatBSB #-};concatBSB :: (G.Vector v a, ShowBSB a) => v a -> BSB.Builder;concatBSB = G.foldMap showBSB;{-# INLINE intersperseBSB #-};intersperseBSB :: (G.Vector v a, ShowBSB a) => BSB.Builder -> v a -> BSB.Builder;intersperseBSB = intersperseWithBSB showBSB;{-# INLINE intersperseWithBSB #-};intersperseWithBSB :: (G.Vector v a) => (a -> BSB.Builder) -> BSB.Builder -> v a -> BSB.Builder;intersperseWithBSB showF del vec | G.null vec = mempty | otherwise = showF (G.head vec) <> G.foldMap ((del <>) . showF) (G.tail vec);{-# INLINE unwordsBSB #-};unwordsBSB :: (ShowBSB a, G.Vector v a) => v a -> BSB.Builder;unwordsBSB = intersperseBSB wsBSB;{-# INLINE unlinesBSB #-};unlinesBSB :: (ShowBSB a, G.Vector v a) => v a -> BSB.Builder;unlinesBSB = intersperseBSB endlBSB;{-# INLINE yn #-};yn :: Bool -> String;yn = bool "No" "Yes";{-# INLINE ynBSB #-};ynBSB :: Bool -> BSB.Builder;ynBSB = bool (BSB.string8 "No") (BSB.string8 "Yes");{-# INLINE printYn #-};printYn :: (MonadIO m) => Bool -> m ();printYn = putLnBSB . ynBSB;{-# INLINE printList #-};printList :: (ShowBSB a, U.Unbox a, MonadIO m) => [a] -> m ();printList = putLnBSB . unwordsBSB . U.fromList;{-# INLINE putList #-};putList :: (ShowBSB a, U.Unbox a, MonadIO m) => [a] -> m ();putList = putBSB . unwordsBSB . U.fromList;{-# INLINE printVec #-};printVec :: (ShowBSB a, G.Vector v a, MonadIO m) => v a -> m ();printVec = putLnBSB . unwordsBSB;{-# INLINE putVec #-};putVec :: (ShowBSB a, G.Vector v a, MonadIO m) => v a -> m ();putVec = putBSB . unwordsBSB;dbg :: (Show a) => a -> ();dbg x | debug = let { !_ = traceShow x ()} in () | otherwise = ();dbgM :: (Monad m, Show a) => m a -> m ();dbgM m | debug = do { !s <- m; let { !_ = traceShow s ()}; pure ()} | otherwise = pure ();dbgS :: String -> ();dbgS s | debug = let { !_ = trace s ()} in () | otherwise = ();dbgSM :: (Monad m) => m String -> m ();dbgSM m | debug = do { !s <- m; let { !_ = trace s ()}; pure ()} | otherwise = pure ();dbgId :: (Show a) => a -> a;dbgId x | debug = let { !_ = traceShow x ()} in x | otherwise = x;note :: (Show s, Show a) => s -> a -> a;note s x | debug = let { !_ = trace (show s ++ ": " ++ show x) ()} in x | otherwise = x;dbgAssert :: (HasCallStack) => Bool -> String -> ();dbgAssert b s | debug && not b = error $ "assertion failed!: " ++ s | otherwise = ();asserted :: (HasCallStack) => Bool -> a -> a;asserted b x | debug && not b = error "assertion failed!" | otherwise = x;($$) :: (Show a) => (a -> b) -> a -> b;($$) lhs rhs = lhs (dbgId rhs);infixr 0 $$;(.$) :: (Show b) => (b -> c) -> (a -> b) -> a -> c;g .$ f = \ a -> let { !b = dbgId (f a)} in g b;infixr 9 .$;dbgVec :: (Show (v a), G.Vector v a, PrimMonad m) => (G.Mutable v) (PrimState m) a -> m ();dbgVec vec | debug = do { !xs' <- G.unsafeFreeze vec; let { !_ = dbg xs'}; pure ()} | otherwise = pure ();{-# INLINE csum1D #-};csum1D :: (Num a, U.Unbox a) => U.Vector a -> U.Vector a;csum1D = U.scanl' (+) 0;{-# INLINE (+!) #-};(+!) :: (HasCallStack, Num a, U.Unbox a) => U.Vector a -> (Int, Int) -> a;(+!) csum (!l, !r) = csum G.! (r + 1) - csum G.! l where { _ | debug = let { n = U.length csum - 1; !_ = dbgAssert (inRange (0, n - 1) l && inRange (0, n - 1) r) $ "(+!) invalid range: " ++ show (l, r)} in () | otherwise = ()};{-# INLINE newCSumU #-};newCSumU :: (PrimMonad m, Num a, U.Unbox a) => Int -> m (UM.MVector (PrimState m) a);newCSumU n = UM.replicate (n + 1) 0;{-# INLINE readCSum #-};readCSum :: (PrimMonad m, Num a, GM.MVector v a) => v (PrimState m) a -> Int -> Int -> m a;readCSum vec l r = (-) <$> GM.read vec (r + 1) <*> GM.read vec l;{-# INLINE appendCSum #-};appendCSum :: (PrimMonad m, Num a, GM.MVector v a) => v (PrimState m) a -> Int -> a -> m ();appendCSum vec len dx = do { x <- GM.read vec len; GM.write vec (len + 1) $! x + dx};{-# INLINE runIO #-};runIO :: StateT BS.ByteString IO a -> IO a;runIO = (BS.getContents >>=) . evalStateT;{-# INLINE runFileIO #-};runFileIO :: StateT BS.ByteString IO a -> String -> IO a;runFileIO f path = evalStateT f =<< BS.readFile path;{-# INLINE int' #-};int' :: (MonadState BS.ByteString m) => m Int;int' = state $ fromJust . BS.readInt . BS.dropSpace;{-# INLINE int1' #-};int1' :: (MonadState BS.ByteString m) => m Int;int1' = subtract 1 <$> int';{-# INLINE char' #-};char' :: (MonadState BS.ByteString m) => m Char;char' = state $ fromJust . BS.uncons . BS.dropSpace;{-# INLINE word' #-};word' :: (MonadState BS.ByteString m) => m BS.ByteString;word' = state $ BS.break isSpace . BS.dropSpace;double' :: (MonadState BS.ByteString m) => m Double;double' = read . BS.unpack <$> word';{-# INLINE ints2' #-};ints2' :: (MonadState BS.ByteString m) => m (Int, Int);ints2' = (,) <$> int' <*> int';{-# INLINE ints11' #-};ints11' :: (MonadState BS.ByteString m) => m (Int, Int);ints11' = (,) <$> int1' <*> int1';{-# INLINE ints3' #-};ints3' :: (MonadState BS.ByteString m) => m (Int, Int, Int);ints3' = (,,) <$> int' <*> int' <*> int';{-# INLINE ints110' #-};ints110' :: (MonadState BS.ByteString m) => m (Int, Int, Int);ints110' = (,,) <$> int1' <*> int1' <*> int';{-# INLINE ints011' #-};ints011' :: (MonadState BS.ByteString m) => m (Int, Int, Int);ints011' = (,,) <$> int' <*> int1' <*> int1';{-# INLINE ints111' #-};ints111' :: (MonadState BS.ByteString m) => m (Int, Int, Int);ints111' = (,,) <$> int1' <*> int1' <*> int1';{-# INLINE ints4' #-};ints4' :: (MonadState BS.ByteString m) => m (Int, Int, Int, Int);ints4' = (,,,) <$> int' <*> int' <*> int' <*> int';{-# INLINE ints5' #-};ints5' :: (MonadState BS.ByteString m) => m (Int, Int, Int, Int, Int);ints5' = (,,,,) <$> int' <*> int' <*> int' <*> int' <*> int';{-# INLINE ints6' #-};ints6' :: (MonadState BS.ByteString m) => m (Int, Int, Int, Int, Int, Int);ints6' = (,,,,,) <$> int' <*> int' <*> int' <*> int' <*> int' <*> int';{-# INLINE line' #-};line' :: (MonadState BS.ByteString m) => m BS.ByteString;line' = state $ BS.span (/= '\n') . BS.dropSpace;{-# INLINE lineU' #-};lineU' :: (MonadState BS.ByteString m) => m (U.Vector Char);lineU' = do { s <- line'; pure $ U.fromListN (BS.length s) $ BS.unpack s};{-# INLINE withLine' #-};withLine' :: (MonadState BS.ByteString m) => State BS.ByteString a -> m a;withLine' f = evalState f <$> line';{-# INLINE ints' #-};ints' :: (MonadState BS.ByteString m) => m [Int];ints' = unfoldr (BS.readInt . BS.dropSpace) <$> line';{-# INLINE intsU' #-};intsU' :: (MonadState BS.ByteString m) => m (U.Vector Int);intsU' = U.unfoldr (BS.readInt . BS.dropSpace) <$> line';{-# INLINE intsN' #-};intsN' :: (MonadState BS.ByteString m) => Int -> m (U.Vector Int);intsN' n = U.replicateM n int';{-# INLINE digitsU' #-};digitsU' :: (MonadState BS.ByteString m) => m (U.Vector Int);digitsU' = U.unfoldr (fmap (first digitToInt) . BS.uncons) <$> line';{-# INLINE rleOf #-};rleOf :: BS.ByteString -> [(Char, Int)];rleOf = map (\ s -> (BS.head s, BS.length s)) . BS.group;{-# INLINE rleOfU #-};rleOfU :: BS.ByteString -> U.Vector (Char, Int);rleOfU = U.fromList . rleOf;{-# INLINE square #-};square :: (Num a) => a -> a;square !x = x * x;{-# INLINE isqrt #-};isqrt :: Int -> Int;isqrt = round @Double . sqrt . fromIntegral;{-# INLINE (.:) #-};(.:) :: (b -> c) -> (a1 -> a2 -> b) -> (a1 -> a2 -> c);(.:) = (.) . (.);{-# INLINE swapDupeU #-};swapDupeU :: U.Vector (Int, Int) -> U.Vector (Int, Int);swapDupeU = U.concatMap (\ (!u, !v) -> U.fromListN 2 [(u, v), (v, u)]);{-# INLINE swapDupeW #-};swapDupeW :: (U.Unbox w) => U.Vector (Int, Int, w) -> U.Vector (Int, Int, w);swapDupeW = U.concatMap (\ (!u, !v, !d) -> U.fromListN 2 [(u, v, d), (v, u, d)]);{-# INLINE ortho4 #-};ortho4 :: U.Vector (Int, Int);ortho4 = U.fromList [(0, 1), (0, -1), (1, 0), (-1, 0)];{-# INLINE ortho4' #-};ortho4' :: ((Int, Int), (Int, Int)) -> (Int, Int) -> U.Vector (Int, Int);ortho4' bnd base = U.filter (inRange bnd) $ U.map (add2 base) ortho4;{-# INLINE orthoWith #-};orthoWith :: ((Int, Int), (Int, Int)) -> ((Int, Int) -> Bool) -> (Int -> U.Vector Int);orthoWith bnd p v1 = U.map (index bnd) . U.filter ((&&) <$> inRange bnd <*> p) $ U.map (add2 (unindex bnd v1)) ortho4;{-# INLINE diag4 #-};diag4 :: U.Vector (Int, Int);diag4 = U.fromList [(-1, 1), (1, 1), (1, -1), (-1, -1)];{-# INLINE slice #-};slice :: (G.Vector v a) => Int -> Int -> v a -> v a;slice !l !r !vec = G.slice l (max 0 (r - l + 1)) vec;{-# INLINE zero2 #-};zero2 :: Int -> Int -> ((Int, Int), (Int, Int));zero2 n1 n2 = ((0, 0), (n1 - 1, n2 - 1));{-# INLINE zero3 #-};zero3 :: Int -> Int -> Int -> ((Int, Int, Int), (Int, Int, Int));zero3 n1 n2 n3 = ((0, 0, 0), (n1 - 1, n2 - 1, n3 - 1));{-# INLINE rangeG #-};rangeG :: (G.Vector v Int) => Int -> Int -> v Int;rangeG !i !j = G.enumFromN i (succ j - i);{-# INLINE rangeV #-};rangeV :: Int -> Int -> V.Vector Int;rangeV = rangeG;{-# INLINE rangeU #-};rangeU :: Int -> Int -> U.Vector Int;rangeU = rangeG;{-# INLINE rangeGR #-};rangeGR :: (G.Vector v Int) => Int -> Int -> v Int;rangeGR !i !j = G.enumFromStepN j (-1) (succ j - i);{-# INLINE rangeVR #-};rangeVR :: Int -> Int -> V.Vector Int;rangeVR = rangeGR;{-# INLINE rangeUR #-};rangeUR :: Int -> Int -> U.Vector Int;rangeUR = rangeGR;{-# INLINE times #-};times :: Int -> (a -> a) -> a -> a;times !n !f = inner 0 where { inner i !s | i >= n = s | otherwise = inner (i + 1) $! f s};interleave :: [a] -> [a] -> [a];interleave xs [] = xs; interleave [] ys = ys; interleave (x : xs) (y : ys) = x : y : interleave xs ys;combs :: Int -> [a] -> [[a]];combs _ [] = []; combs k as@(!(_ : xs)) | k == 0 = [[]] | k == 1 = map pure as | k == l = pure as | k > l = [] | otherwise = run (l - 1) (k - 1) as $ combs (k - 1) xs where { l = length as; run :: Int -> Int -> [a] -> [[a]] -> [[a]]; run n k ys cs | n == k = map (ys ++) cs | otherwise = map (q :) cs ++ run (n - 1) k qs (drop dc cs) where { (!(q : qs)) = take (n - k + 1) ys; dc = product [(n - k + 1) .. (n - 1)] `div` product [1 .. (k - 1)]}};{-# INLINE swapDupe #-};swapDupe :: (a, a) -> [(a, a)];swapDupe (!x1, !x2) = [(x1, x2), (x2, x1)];{-# INLINE add2 #-};add2 :: (Int, Int) -> (Int, Int) -> (Int, Int);add2 (!y, !x) = bimap (y +) (x +);{-# INLINE sub2 #-};sub2 :: (Int, Int) -> (Int, Int) -> (Int, Int);sub2 (!y, !x) = bimap (y -) (x -);{-# INLINE mul2 #-};mul2 :: Int -> (Int, Int) -> (Int, Int);mul2 !m = both (m *);{-# INLINE add3 #-};add3 :: (Int, Int, Int) -> (Int, Int, Int) -> (Int, Int, Int);add3 (!z1, !y1, !x1) (!z2, !y2, !x2) = (z1 + z2, y1 + y2, x1 + x2);{-# INLINE sub3 #-};sub3 :: (Int, Int, Int) -> (Int, Int, Int) -> (Int, Int, Int);sub3 (!z1, !y1, !x1) (!z2, !y2, !x2) = (z1 - z2, y1 - y2, x1 - x2);{-# INLINE mul3 #-};mul3 :: (Int, Int, Int) -> (Int, Int, Int) -> (Int, Int, Int);mul3 (!z1, !y1, !x1) (!z2, !y2, !x2) = (z1 - z2, y1 - y2, x1 - x2);{-# INLINE toRadian #-};toRadian :: Double -> Double;toRadian degree = degree / 180.0 * pi;{-# INLINE toDegree #-};toDegree :: Double -> Double;toDegree rad = rad / pi * 180.0;{-# INLINE fst4 #-};fst4 :: (a, b, c, d) -> a;fst4 (!a, !_, !_, !_) = a;{-# INLINE snd4 #-};snd4 :: (a, b, c, d) -> b;snd4 (!_, !b, !_, !_) = b;{-# INLINE thd4 #-};thd4 :: (a, b, c, d) -> c;thd4 (!_, !_, !c, !_) = c;{-# INLINE fth4 #-};fth4 :: (a, b, c, d) -> d;fth4 (!_, !_, !_, !d) = d;{-# INLINE first4 #-};first4 :: (a -> x) -> (a, b, c, d) -> (x, b, c, d);first4 f (!a, !b, !c, !d) = (f a, b, c, d);{-# INLINE second4 #-};second4 :: (b -> x) -> (a, b, c, d) -> (a, x, c, d);second4 f (!a, !b, !c, !d) = (a, f b, c, d);{-# INLINE third4 #-};third4 :: (c -> x) -> (a, b, c, d) -> (a, b, x, d);third4 f (!a, !b, !c, !d) = (a, b, f c, d);{-# INLINE fourth4 #-};fourth4 :: (d -> x) -> (a, b, c, d) -> (a, b, c, x);fourth4 f (!a, !b, !c, !d) = (a, b, c, f d);fix1 :: a -> ((a -> b) -> a -> b) -> b;fix1 a f = fix f a;fix2 :: a -> b -> ((a -> b -> c) -> a -> b -> c) -> c;fix2 a b f = fix f a b;fix3 :: a -> b -> c -> ((a -> b -> c -> d) -> a -> b -> c -> d) -> d;fix3 a b c f = fix f a b c;
{-# RULES "Force inline VAI.sort" VAI.sort = VAI.sortBy compare #-}
#ifdef DEBUG
debug :: Bool ; debug = True
#else
debug :: Bool ; debug = False
#endif
{- ORMOLU_ENABLE -}

solve :: StateT BS.ByteString IO ()
solve = do
  !n <- int'
  !xs <- intsU'
  let !freq = U.accumulate (+) (U.replicate (n + 1) (0 :: Int)) $ U.map (,1) xs
  let eval f
        | f < 2 = 0
        | otherwise = f * (f - 1) `div` 2 * (n - f)

  printBSB . U.sum $ U.map eval freq

-- verification-helper: PROBLEM https://atcoder.jp/contests/abc429/tasks/abc429_c
main :: IO ()
main = runIO solve
