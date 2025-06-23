{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray
import Data.Maybe

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

accumArrayDP ::
  ( IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数
  (e -> e' -> e) -> -- 緩和
  e -> -- 初期値
  (v, v) -> -- 空間
  [(v, e')] -> -- 初期状態
  t x -> -- 入力
  a v e
accumArrayDP f op initial (l, u) v0s xs = do
  let dp = accumArray op initial (l, u) v0s
  foldl' transition dp xs
  where
    transition dp x =
      accumArray op initial (l, u) $
        filter (inRange (bounds dp) . fst) $
          concatMap (`f` x) (assocs dp)

main :: IO ()
main = do
  [n, h, m] <- getInts
  abPairs <- replicateM n getInts
  let f (mp, hp) [a, b] = catMaybes [
          if hp >= a then Just (mp, hp - a) else Nothing,
          if mp >= b then Just (mp - b, hp) else Nothing
        ]
      initial = -1
      bounds = (0, m)
      dp0 = [(m, h)]
      step dp ab = accumArray @UArray max initial bounds $ concatMap (`f` ab) (assocs dp)
      dpAll = scanl step (accumArray max initial bounds dp0) abPairs
      ans = maximum [i | (i, dp) <- zip [0..] dpAll, maximum (elems dp) >= 0]
  print ans
