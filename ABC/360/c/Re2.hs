{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Function (on)
import           Data.List
import           Data.Maybe
import           Data.Ord
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- | 降順に並べて最大を捨て、残りを合計
sumAllButMax :: [Int] -> Int
sumAllButMax = sum . drop 1 . sortOn Down

main :: IO ()
main = do
  [_n] <- getInts
  as   <- getInts
  ws   <- getInts

  -- (a,w) を a でソート → a が等しいもの同士でグルーピング
  let pairs  = zip as ws
      groups = groupBy (on (==) fst) . sortOn fst $ pairs

  -- 各グループで w だけ取り出し、最大以外の合計を計算
  let perKeySums = map (sumAllButMax . map snd) groups
      ans        = sum perKeySums

  print ans
