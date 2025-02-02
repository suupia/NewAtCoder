{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShowId)
import Data.Array.Unboxed
import Data.Array.IArray

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> a; dbg x = traceShowId x
#else
dbg :: Show a => a -> a; dbg = id
#endif

-- ex) accumArrayDP @UArray f max minBound (0, wx) [(0, 0)] wvs
accumArrayDP ::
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
accumArrayDP f op initial (l, u) v0s xs = do
  let dp = accumArray op initial (l, u) v0s
  let !_ = dbg ("initial dp", dp)
  foldl' transition dp xs
  where
    transition dp x =
      let newDP =
            accumArray op initial (l, u) $
              concatMap
                (filter (inRange (bounds dp) . fst) . (`f` x))
                (assocs dp)
          -- !_ = dbg ("dp", filter ((/= initial) . snd) (assocs dp))
          -- !_ = dbg ("newDP", filter ((/= initial) . snd) (assocs newDP))
      in newDP

getFront :: Bool -> (Int, Int) -> Int
getFront flag = if flag then fst else snd

modAdd :: Int -> Int -> Int
modAdd x y = (x + y) `mod` 998244353


main :: IO ()
main = do
  n <- getInt
  infos <- replicateM n $ do
    [a, b] <- getInts
    pure (a, b)
  let abPairs = listArray (0, n - 1) infos :: Array Int (Int, Int)
  let tailAbPairs = listArray (0, n - 2) (tail infos) :: Array Int (Int, Int)

  let dp = accumArrayDP @UArray f modAdd 0 ((0, False), (n - 1, True)) [((0, True), 1), ((0, False), 1)] tailAbPairs
             where
               f :: ((Int, Bool), Int) -> (Int, Int) -> [((Int, Bool), Int)]
               f ((i, flag), acc) x 
                  = [((i + 1, t), acc) | t <- [True, False], 
                  -- let !_ = dbg ("i", i, "t", t, "flag", flag, "acc", acc, "x", x),
                  -- let !_ = dbg ("getFront flag", getFront flag (abPairs ! i) ),
                  -- let !_ = dbg ("getFront t x", getFront t x),
                  getFront flag (abPairs ! i) /= getFront t x]
  let !_ = dbg ("last dp", dp)

  print $ (dp ! (n - 1, False)) + (dp ! (n - 1, True))
