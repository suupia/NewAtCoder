{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.Unboxed
import Data.Array.IArray

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 畳み込みDP
-- 時間的遷移時に、状態空間が前の状態を引き継ぐ (accum)
-- ex) accumDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumDP ::
  ( IArray a e,
    Ix v,
    Eq e,
    Show e,
    Show v,
    Show (a v e),
    Foldable t
  ) =>
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
accumDP f op initial (l, u) v0s xs = do
  let dp = accumArray op initial (l, u) v0s
  foldl' transition dp xs
  where
    transition dp x =
      accum op dp
        $ concatMap (filter (inRange (bounds dp) . fst) . (`f` x)) (assocs dp)
      where
        !_ = dbg ("dp", filter ((/= initial) . snd) $ assocs dp)

{-- Main --}

getFront flag = if flag then fst else snd

main :: IO ()
main = do
  let !_ = dbg "start"
  n <- getInt
  infos <- replicateM n $ do
    [a, b] <- getInts
    pure (a, b)
  let !_ = dbg infos
  let abPairs = listArray (0, n - 1) infos :: Array Int (Int, Int)
  let !_ = dbg abPairs

  let dp = accumDP @UArray f (+) minBound ((0, False), (n - 1, False)) [((0, True), 0), ((0, False), 0)] abPairs
             where
               f :: ((Int, Bool), Int) -> (Int, Int) -> [((Int, Bool), Int)]
               f ((i, flag), acc) (a, b)
                | acc == minBound = []
                | not $ inRange (0, n - 1) i = dbg ("out of range", i) `seq` []
                | otherwise =
                    let nextI = i + 1
                        !_ = dbg ("processing", i, "next", nextI)
                        transitions = [((nextI, t), acc) | t <- [True, False] , getFront flag (abPairs ! i) /= getFront t (a, b)]
                        !_ = dbg ("transitions", transitions)
                    in transitions

  let !_ = dbg ("final dp", filter ((/= minBound) . snd) $ assocs dp)

  print $ (dp ! (n, False)) + (dp ! (n, True))
