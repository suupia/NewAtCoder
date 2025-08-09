{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)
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

indexSeqFromBack :: Seq a -> Int -> a
indexSeqFromBack xs i = Seq.index xs (Seq.length xs - i)

nextpos :: (Int, Int) -> String -> (Int, Int)
nextpos pos "U" = (fst pos, snd pos + 1)
nextpos pos "D" = (fst pos, snd pos - 1)
nextpos pos "L" = (fst pos - 1, snd pos)
nextpos pos "R" = (fst pos + 1, snd pos)
nextpos _ _ = error "Invalid direction"

main :: IO ()
main = do
  [n, q] <- getInts
  qs <- replicateM q getLine
  let initial = Seq.fromList [(n - i + 1, 0) | i <- [1 .. n]]
  foldM_ 
    (\seq line -> do
      let queryType = read $ head $ words line :: Int
      case queryType of
        1 -> do
          let dir = last $ words line :: String
          let curPos = case viewBackSeq seq of
                         Just p  -> p
                         Nothing -> error "Empty sequence"
          let nextPos = nextpos curPos dir
          let newSeq = pushBackSeq seq nextPos
          return newSeq
        2 -> do
          let readIndex = read $ last $ words line :: Int
          let readPos = indexSeqFromBack seq readIndex
          putStrLn $ unwords [show (fst readPos), show (snd readPos)]
          return seq
        _ -> return seq
    )
    initial
    qs

