{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Sequence (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import Data.Sequence qualified as Seq

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Data.Sequence --}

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
  [q] <- getInts
  qs <- replicateM q getInts
  foldM_ (\(que :: Seq Int) query -> 
    case query of
      [1, x] -> do
        return (pushFrontSeq x que)
      [2, x] -> do
        return (pushBackSeq que x)
      [3, x] -> do
        let ans = que `Seq.index` (x - 1)
        print ans
        return que
      _ -> error "Invalid query")
    (Seq.fromList []) qs


sub :: IO ()
sub = do 
  [q] <- getInts
  qs <- replicateM q getInts

  foldM_ (\(que :: Seq Int, acc :: Seq Int, diff) query -> 
    case query of
      [1, l] -> do
        let lastPoint = if not (null acc) then lastSeq acc else 0
        return (pushBackSeq que l, pushBackSeq acc (lastPoint + l), diff)
      [2] -> do
        case (popFrontSeq acc, popFrontSeq que) of
          (Just (_, nextQue), Just (y, nextpQue)) -> do
            let nextDiff = if null nextpQue then 0 else diff + y
            return (nextpQue, nextQue, nextDiff)
          _ -> error "Unexpected empty sequence"
      [3, k] -> do
        -- length acc >= k は成り立つ
        let ans = if k - 1 - 1 >= 0 then (acc `Seq.index` (k - 1 - 1)) - diff else 0
        print ans
        return (que, acc, diff)
      _ -> error "Invalid query")
    (Seq.fromList [], Seq.fromList [], 0) qs

