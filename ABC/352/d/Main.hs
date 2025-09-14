{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.IntMap.Strict qualified as IM
import Data.Sequence (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import Data.Sequence qualified as Seq

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

pushFrontSeq :: a -> Seq a -> Seq a
pushFrontSeq x xs = x <| xs
{-# INLINE pushFrontSeq #-}

pushBackSeq :: Seq a -> a -> Seq a
pushBackSeq xs x = xs |> x
{-# INLINE pushBackSeq #-}

viewFrontSeq :: Seq a -> Maybe a
viewFrontSeq Empty = Nothing
viewFrontSeq (x :<| _) = Just x
{-# INLINE viewFrontSeq #-}

viewBackSeq :: Seq a -> Maybe a
viewBackSeq Empty = Nothing
viewBackSeq (_ :|> x) = Just x
{-# INLINE viewBackSeq #-}

popFrontSeq :: Seq a -> Maybe (a, Seq a)
popFrontSeq Empty = Nothing
popFrontSeq (x :<| xs) = Just (x, xs)
{-# INLINE popFrontSeq #-}

popBackSeq :: Seq b -> Maybe (Seq b, b)
popBackSeq Empty = Nothing
popBackSeq (xs :|> x) = Just (xs, x)
{-# INLINE popBackSeq #-}

headSeq :: Seq p -> p
headSeq xs = case viewFrontSeq xs of
  Just x -> x
  Nothing -> error "empty sequence"
{-# INLINE headSeq #-}

lastSeq :: Seq p -> p
lastSeq xs = case viewBackSeq xs of
  Just x -> x
  Nothing -> error "empty sequence"
{-# INLINE lastSeq #-}

main :: IO ()
main = do
  [n, k] <- getInts
  ps <- getInts
  let iMap = IM.fromList $ zip ps [1..] 
  let xs = map (iMap IM.!) [1..n]
  let initVs = Seq.fromList $ take k xs
      initMaxV = maximum initVs
      initMinV = minimum initVs
  let remainXs = drop k xs
  let f (x: xs) vs curAns 
        | Seq.null vs = (curAns, curAns, curAns)
        | otherwise =
          let vs' = case popFrontSeq vs of
                      Just (_, vs'') -> pushBackSeq vs'' x
                      Nothing -> pushBackSeq vs x
              maxV = maximum vs'
              minV = minimum vs'
              newAns = min curAns (maxV - minV)
          in f xs vs' newAns
      f [] vs curAns = 
        let maxV = maximum vs
            minV = minimum vs
            newAns = min curAns (maxV - minV)
        in (maxV, minV, newAns)
  let (maxV, minV, ans) = f remainXs initVs (initMaxV - initMinV)
  print ans
