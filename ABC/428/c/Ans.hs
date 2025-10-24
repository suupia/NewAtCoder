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

popBackSeq :: Seq a -> Maybe (Seq a, a)
popBackSeq Empty = Nothing
popBackSeq (xs :|> x) = Just (xs, x)
{-# INLINE popBackSeq #-}

viewBackSeq :: Seq a -> Maybe a
viewBackSeq Empty = Nothing
viewBackSeq (_ :|> x) = Just x
{-# INLINE viewBackSeq #-}

getPair :: Char -> Char
getPair '(' = ')'
getPair ')' = '('
getPair _   = '-'

main :: IO ()
main = do
  [q] <- getInts
  qs <- replicateM q getLine
  foldM_
    (\(checkF, checkB, curSeq) line -> do
      let ws = words line
          queryType = read (head ws) :: Int
      case queryType of
        1 -> do
          let c = head (ws !! 1)  -- '(' or ')'
          -- 追加処理
          let nextCheckF = case viewBackSeq checkF of
                Just top | top == '(' && c == ')' -> fromMaybe Seq.Empty (fst <$> popBackSeq checkF)
                _ -> checkF |> c

          let nextCurSeq = curSeq |> c
          let isGood = if Seq.null nextCheckF && Seq.null checkB then "Yes" else "No"
          putStrLn isGood
          return (nextCheckF, checkB, nextCurSeq)

        2 -> do
          -- 末尾削除
          let (Just (nextCurSeq, c)) = popBackSeq curSeq
          let nextCheckB = case viewBackSeq checkB of
                Just top | top == ')' && c == '(' -> fromMaybe Seq.Empty (fst <$> popBackSeq checkB)
                _ -> checkB |> c

          let isGood = if Seq.null checkF && Seq.null nextCheckB then "Yes" else "No"
          putStrLn isGood
          return (checkF, nextCheckB, nextCurSeq)
        _ -> return (checkF, checkB, curSeq)
    )
    (Seq.Empty, Seq.Empty, Seq.Empty)
    qs
