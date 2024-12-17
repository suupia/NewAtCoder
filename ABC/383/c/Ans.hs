{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE CPP #-}
import Control.Monad
import Control.Monad.ST
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray
import Data.Array.Unboxed (UArray)
import Data.Array.ST
import Data.Sequence (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import Data.Sequence qualified as Seq

{-- Utilities --}

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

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

headSeq :: Seq p -> p
headSeq xs = case viewFrontSeq xs of
  Just x -> x
  Nothing -> error "empty sequence"
{-# INLINE headSeq #-}

{-- Main --}

findArrayIndices :: (IArray a e, Ix i) => (e -> Bool) -> a i e -> [i]
findArrayIndices predicate as = [i | (i, e) <- assocs as, predicate e]
{-# INLINE findArrayIndices #-}

bfsWithSequence :: (Ix v) => (v -> [v]) -> Int -> (v, v) -> [(v, Int)] -> UArray v Int
bfsWithSequence nextStates initial b v0s = runSTUArray $ do
  dist <- newArray b initial
  let queue = Seq.fromList v0s

  forM_ v0s $ \(v0, d0) -> writeArray dist v0 d0

  aux queue dist
  return dist
  where
    aux Empty _ = return ()
    aux ((v, d) :<| queue) dist = do
      us <- filterM (fmap (== initial) . readArray dist) (nextStates v)

      forM_ us $ \u -> do
        writeArray dist u $! d + 1
        let queue' = queue |> (u, d + 1)
        aux queue' dist

lrud@[left, right, up, down] = [(0, -1), (0, 1), (-1, 0), (1, 0)] :: [(Int, Int)]

main :: IO ()
main = do
  [h, w, d] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))

  let v0s = findArrayIndices (== 'H') grid

      dist = bfsWithSequence f (-1) (bounds grid) [(v0, 0) | v0 <- v0s]
        where
          f v = [u | (dr, dc) <- lrud, 
           let u = (fst v + dr, snd v + dc), 
           inRange (bounds grid) u, 
           grid ! u /= '#']

      res = [x | x <- elems dist, inRange (0, d) x]

  print $ length res

