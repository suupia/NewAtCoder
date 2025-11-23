{-# LANGUAGE BangPatterns     #-}
{-# LANGUAGE CPP              #-}
{-# LANGUAGE TypeApplications #-}

import           Control.Monad
import           Control.Monad.ST
import qualified Data.Array.IArray            as A
import           Data.Array.Unboxed           (UArray)
import           Data.Bool
import qualified Data.ByteString.Char8        as BS
import           Data.Char
import           Data.HashMap.Strict          (HashMap)
import qualified Data.HashMap.Strict          as HashMap
import           Data.Ix                      (Ix)
import qualified Data.List                    as L
import           Data.Map.Strict              (Map)
import qualified Data.Map.Strict              as Map
import           Data.Maybe
import           Data.Set                     (Set)
import qualified Data.Set                     as Set
import qualified Data.Vector                  as V
import qualified Data.Vector.Algorithms.Intro as VAIT
import qualified Data.Vector.Unboxed          as VU
import           Debug.Trace                  (traceShow)

-- {{{ IO
-- (ここは元のコードのまま変更ありません)
getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = do
  [a, b] <- getInts
  return (a, b)

getArray :: (A.IArray a e) => (BS.ByteString -> Maybe (e, BS.ByteString)) -> IO (a Int e)
getArray reader = do
  bs <- BS.getLine
  let parsed = L.unfoldr reader bs
  let n = length parsed
  return $ A.listArray (0, n - 1) parsed

getIntArray :: (A.IArray a Int) => IO (a Int Int)
getIntArray = getArray (BS.readInt . BS.dropWhile isSpace)

getIntegerArray :: (A.IArray a Integer) => IO (a Int Integer)
getIntegerArray = getArray (BS.readInteger . BS.dropWhile isSpace)

getIntGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Int)
getIntGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) getInts
  return (A.listArray b $ concat xs)

getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (A.listArray @UArray b $ BS.unpack $ BS.concat xs)

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

printTuple :: (Show a) => (a, a) -> IO ()
printTuple (i, j) = printList [i, j]

printYn :: Bool -> IO ()
printYn = putStrLn . bool "No" "Yes"

-- }}}

-- {{{ Debug
#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif
-- }}}

main :: IO ()
main = do
  [n, m] <- getInts
  as <- getInts

  -- 1. 前処理: 各数値について (桁数, 余り) を計算
  --    showは少し重いが N=2*10^5 なら許容範囲。高速化するなら対数計算などを使用。
  let infos = map (\x -> let s = show x in (length s, x `rem` m)) as

  -- 2. 集計: 桁数ごとの出現頻度マップを作成
  --    lookupTable ! k は「桁数が k である数の、余りの頻度分布 (HashMap)」
  --    Int は64bit環境なら最大19桁程度なので余裕を見て1~20まで確保
  let lookupTable =
        A.accumArray
          (\hm (remVal, count) -> HashMap.insertWith (+) remVal count hm)
          HashMap.empty
          (1, 20)
          [(len, (r, 1)) | (len, r) <- infos] ::
          A.Array Int (HashMap Int Int)

  -- 3. 10の累乗の事前計算 (10^k mod m)
  --    毎回 modPow すると定数倍がかさむため配列化
  let pow10 = A.listArray (0, 20) $ take 21 $ iterate (\x -> (x * 10) `rem` m) 1 :: UArray Int Int

  -- 4. 答えの計算
  --    各 Ai について、相方 (桁数 k) を 1~19 まで試し、
  --    条件を満たす Aj の個数をテーブルから引いて足し合わせる
  let ans =
        foldr
          ( \ai acc ->
              let -- Ai を固定したときの計算
                  calcForAi total k = total + count
                    where
                      -- 式: (Ai * 10^k + Aj) % M == 0
                      -- つまり Aj % M == (-Ai * 10^k) % M
                      aiMod = ai `rem` m
                      p10 = pow10 A.! k
                      targetRem = (m - (aiMod * p10) `rem` m) `rem` m

                      -- 桁数 k のグループの中に、余りが targetRem であるものはいくつあるか？
                      count = HashMap.findWithDefault 0 targetRem (lookupTable A.! k)
               in acc + L.foldl' calcForAi 0 [1 .. 19]
          )
          0
          as

  print ans
