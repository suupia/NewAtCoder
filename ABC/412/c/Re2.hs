{-# LANGUAGE BangPatterns #-}
import qualified Data.ByteString.Char8 as BS
import           Data.Char              (isSpace)
import qualified Data.IntSet           as IS
import qualified Data.Vector           as V
import           Data.List              (foldl')
import           Control.Monad          (replicateM_)

---------------------------------------------------------------------
--  高速入力
---------------------------------------------------------------------
readInt :: BS.ByteString -> Int
readInt = fst . fromJustInt . BS.readInt
  where fromJustInt (Just x) = x
        fromJustInt _        = error "unexpected non-int"

readIntegerList :: IO [Integer]
readIntegerList = do
  bs <- BS.getLine
  return $ unfoldr (BS.readInteger . BS.dropWhile isSpace) bs
  where
    unfoldr f s = case f s of
      Just (x, rest) -> x : unfoldr f rest
      Nothing        -> []

---------------------------------------------------------------------
--  本質部分
---------------------------------------------------------------------
solve :: V.Vector Integer -> Int
solve vec =
  let n         = V.length vec
      goalSize  = vec V.! (n - 1)
      ----------------------------------------------------------------
      go :: Int           -- 現在一番右に置いたドミノの添字
         -> IS.IntSet     -- 既に置いたドミノ集合
         -> Int           -- これまで置いた個数
         -> Int
      go lastIdx used !acc
        | vec V.! lastIdx * 2 >= goalSize = acc + 1          -- ドミノ N を置いて終了
        | otherwise =
            let (bestIdx, bestSize) =
                  foldl' (\(!idx, !mx) i ->
                            if i == lastIdx || i == n - 1 || IS.member i used
                               then (idx, mx)
                               else let s = vec V.! i
                                    in if s <= vec V.! lastIdx * 2 && s > mx
                                          then (i, s) else (idx, mx))
                         (-1, -1) [1 .. n - 2]
            in if bestIdx == -1 || bestSize <= vec V.! lastIdx
                  then -1                                     -- これ以上置けず失敗
                  else go bestIdx (IS.insert bestIdx used) (acc + 1)
  in go 0 IS.empty 1     -- ドミノ 1 を最初に置いた状態で開始

---------------------------------------------------------------------
--  Driver
---------------------------------------------------------------------
main :: IO ()
main = do
  t <- readInt <$> BS.getLine
  replicateM_ t $ do
    n  <- readInt <$> BS.getLine
    xs <- readIntegerList             -- 1 行に収まる想定
    print $ solve (V.fromList xs)
