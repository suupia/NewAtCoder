{-# LANGUAGE BangPatterns, CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char                      (isSpace)
import Data.List                      (unfoldr)
import Control.Monad
import Control.Monad.ST
import Data.Bits                      ((.&.))
import Data.Int                       (Int64)
import qualified Data.Vector.Unboxed         as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Debug.Trace                    (traceShow)

-- 1 行の整数列を読む
getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  as   <- getInts
  let !_ = dbg (n, take 10 as)
  print $ solve n as

-- O(N) で解く本体
solve :: Int -> [Int] -> Int64
solve n xs = runST $ do
  let mx = n                               -- A_i ≤ N
  left  <- UM.replicate (mx + 1) (0 :: Int64)
  right <- UM.replicate (mx + 1) (0 :: Int64)

  -- 右側の初期個数を数える
  forM_ xs $ \v -> do
    UM.unsafeModify right (+1) v

  -- 可変の累積値
  let loop !j !totalPairs !acc [] = pure acc
      loop !j !totalPairs !acc (a:as') = do
        -- ------ ① j を真ん中に固定する前準備 ------
        leftAj  <- UM.unsafeRead left  a        -- lef[A_j]
        rOld    <- UM.unsafeRead right a        -- rig[A_j] (含む j)
        let !rNew = rOld - 1                    -- j を除外
        UM.unsafeWrite right a rNew

        -- totalPairs から lef[A_j] * Δrig を引く (Δrig = 1)
        let !totalPairs1 = totalPairs - leftAj

        -- ------ ② この j が作る組を数える ------
        let !triplesJ = totalPairs1 - leftAj * rNew
            !acc'     = acc + triplesJ

        -- ------ ③ j を左側へ移動し、状態を更新 ------
        let !totalPairs2 = totalPairs1 + rNew   -- 増分 = rig[A_j] (除外後)
        UM.unsafeWrite left a (leftAj + 1)

        loop (j+1) totalPairs2 acc' as'

  loop 0 0 0 xs
