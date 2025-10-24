{-# LANGUAGE CPP #-}

import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Sequence (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import Data.Sequence qualified as Seq

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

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


getPair ch = case ch of
    "(" ->  ")"
    ")" ->  "("
    otherwise -> "-"

main :: IO ()
main = do
  [q] <- getInts
  qs <- replicateM q getLine
  foldM_ 
    (\(checkF, checkB ,curSeq) line -> do
      let queryType = read $ head $ words line :: Int
      case queryType of
        1 -> do
          let ch = last $ words line :: String
          let popedRes = popBackSeq checkF
          let popedSeq = maybe Seq.Empty fst popedRes
          let popedCh = maybe "-" snd popedRes
          let isClear = popedCh == getPair ch

          let nextCheckF = if isClear then popedSeq else pushBackSeq checkF ch
          let isGood = if nextCheckF == Seq.fromList [] then "Yes" else "No"
          let nextCurSeq = pushBackSeq curSeq ch
          let !_ = dbg ("1: ", "nextCheckF: ", nextCheckF)
          let !_ = dbg ("1: ", "nextCheckB: ", checkB)
          let !_ = dbg ("1: ", "nextCurSeq: ", nextCurSeq)
          let !_ = dbg "---"
          putStrLn isGood
          return (nextCheckF, checkB, nextCurSeq)
        2 -> do
          let popedRes = popBackSeq curSeq
          let ch = maybe "-" snd popedRes
          let popedSeq = maybe Seq.Empty fst popedRes
          let popedCh = maybe "-" snd (popBackSeq checkB)
          let isClear = popedCh == getPair ch

          let nextCheckB = if isClear then popedSeq else pushBackSeq checkB ch
          let nextCurSeq = maybe Seq.Empty fst popedRes
          let popedLastCh = fromMaybe "-" $ viewBackSeq nextCurSeq
          let isGood = if checkF == Seq.fromList [] && nextCheckB == Seq.fromList [] then "Yes" else "No"
          let !_ = dbg ("2: ", "nextCheckF: ", checkF)
          let !_ = dbg ("2: ", "nextCheckB: ", nextCheckB)
          let !_ = dbg ("2: ", "nextCurSeq: ", nextCurSeq)
          let !_ = dbg "---"
          putStrLn isGood
          return (checkF, nextCheckB, nextCurSeq)
        _ -> return (checkF, checkB, curSeq)
    )
    (Seq.Empty, Seq.Empty, Seq.Empty)
    qs
