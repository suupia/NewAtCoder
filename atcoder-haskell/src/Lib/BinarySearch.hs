module Lib.BinarySearch where

import qualified Data.Array.IArray as A
import           Data.Ix           (Ix)

-- | 左が false / 右が true で境界を引く
bisect :: (Integral a) => (a, a) -> (a -> Bool) -> (a, a)
bisect (ng, ok) f
  | abs (ok - ng) == 1 = (ng, ok)
  | f m = bisect (ng, m) f
  | otherwise = bisect (m, ok) f
  where
    m = (ok + ng) `div` 2

-- | 左が true / 右が false で境界を引く
bisect2 :: (Integral a) => (a, a) -> (a -> Bool) -> (a, a)
bisect2 (ok, ng) f
  | abs (ng - ok) == 1 = (ok, ng)
  | f m = bisect2 (m, ng) f
  | otherwise = bisect2 (ok, m) f
  where
    m = (ok + ng) `div` 2

-- | 左が false / 右が true で境界を引く
bisectM :: (Monad m, Integral a) => (a, a) -> (a -> m Bool) -> m (a, a)
bisectM (ng, ok) f
  | abs (ok - ng) == 1 = return (ng, ok)
  | otherwise = do
      x <- f mid
      if x
        then bisectM (ng, mid) f
        else bisectM (mid, ok) f
  where
    mid = (ok + ng) `div` 2

lookupGE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupGE x xs = do
  idx <- boundGE x xs
  return (xs A.! idx)

lookupGT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupGT x xs = do
  idx <- boundGT x xs
  return (xs A.! idx)

lookupLT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupLT x xs = do
  idx <- boundLT x xs
  return (xs A.! idx)

lookupLE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe e
lookupLE x xs = do
  idx <- boundLE x xs
  return (xs A.! idx)

boundGE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundGE x xs =
  let (lb, ub) = A.bounds xs
      (_, !ok) = bisect (pred lb, succ ub) (\i -> xs A.! i >= x)
   in if ok > ub then Nothing else Just ok

boundGT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundGT x xs =
  let (lb, ub) = A.bounds xs
      (_, !ok) = bisect (pred lb, succ ub) (\i -> xs A.! i > x)
   in if ok > ub then Nothing else Just ok

boundLT :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundLT x xs =
  let (lb, ub) = A.bounds xs
      (!ng, _) = bisect (pred lb, succ ub) (\i -> xs A.! i >= x)
   in if ng < lb then Nothing else Just ng

boundLE :: (A.IArray a e, Ix i, Integral i, Ord e) => e -> a i e -> Maybe i
boundLE x xs =
  let (lb, ub) = A.bounds xs
      (!ng, _) = bisect (pred lb, succ ub) (\i -> xs A.! i > x)
   in if ng < lb then Nothing else Just ng
