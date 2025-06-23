{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray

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
  ((v, e) -> x -> [(v, e')]) -> -- 状態遷移関数 f v / x をみて v の次の遷移可能性を返す
  (e -> e' -> e) -> -- 緩和の二項演算
  e -> -- 初期値 (0, minBound, maxBound, False など)
  (v, v) -> -- 状態空間の下界、上界
  [(v, e')] -> -- 開始時点の状態
  t x -> -- 入力 (時間遷移)
  a v e -- Array or UArray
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
  abPairs <- replicateM m $ do
    [a, b] <- getInts
    return (a, b)
  let dpStep (hpAcc, mpAcc) (hp, mp) =
        let hp' = max hpAcc (hp + mpAcc)
            mp' = max mpAcc (mp + hpAcc)
        in (hp', mp')
      finalHpMp = foldl' dpStep (0, 0) abPairs
      (finalHp, finalMp) = finalHpMp
  return ()
