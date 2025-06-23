{-# LANGUAGE CPP #-}
import qualified Data.ByteString.Char8 as BS
import Data.Char        (isSpace)
import Data.List        (unfoldr, group)
import Data.Int         (Int64)
import Debug.Trace      (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

rle :: Eq a => [a] -> [(a, Int)]
rle = map (\xs -> (head xs, length xs)) . group

main :: IO ()
main = do
  n : _ <- getInts
  ps    <- getInts

  -- 隣接ペアの大小関係を '<' '>' で表す長さ n-1 の文字列
  let signs = zipWith (\a b -> if a < b then '<' else '>') ps (tail ps)

  let runs = rle signs

  -- runs = …, (<,a) , (>,mid) , (<,b) , …
  -- 真ん中 (>,mid) を全探索し 左右が '<' なら a*b を加算
  let ans :: Int64
      ans = sum
            [ fromIntegral (lCnt * rCnt)
            | ((lCh,lCnt),(midCh,_),(rCh,rCnt))
                <- zip3 runs (tail runs) (drop 2 runs)
            , lCh == '<', midCh == '>', rCh == '<'
            ]

  print ans
