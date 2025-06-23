{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IO
import Data.Array.Unboxed

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


getCharGrid :: ((Int, Int), (Int, Int)) -> IO (UArray (Int, Int) Char)
getCharGrid b@((s, _), (h, _)) = do
  xs <- replicateM (h + 1 - s) BS.getLine
  return (listArray @UArray b $ BS.unpack $ BS.concat xs)

gridNeighbors :: UArray (Int, Int) Char -> (Int, Int) -> [(Int, Int)]
gridNeighbors grid (y, x) = filter isPassable neighbors
  where
    isPassable (ny, nx) = inRange (bounds grid) (ny, nx) && grid ! (ny, nx) == '#'
    neighbors = [(y + dy, x + dx) | (dy, dx) <- dir8]
    dir8 = [(0, 1), (0, -1), (1, 0), (-1, 0), (1, 1), (-1, 1), (1, -1), (-1, -1)]

main :: IO ()
main = do
  -- 入力
  [h, w] <- getInts
  grid   <- getCharGrid ((0, 0), (h - 1, w - 1))

  -- 訪問管理用の配列
  visited <- newArray ((0, 0), (h - 1, w - 1)) False :: IO (IOUArray (Int, Int) Bool)

  let next     = gridNeighbors grid                      -- 隣接マス列挙関数
      sensors  = [(i, j) | i <- [0 .. h - 1], j <- [0 .. w - 1], grid ! (i, j) == '#']

      -- 連結成分を塗りつぶす（DFS）
      flood :: (Int, Int) -> IO ()
      flood start = do
        writeArray visited start True
        let dfs []     = pure ()
            dfs (v:vs) = do
              let ns = next v
              unvis <- filterM (fmap not . readArray visited) ns
              forM_ unvis $ \u -> writeArray visited u True
              dfs (unvis ++ vs)                           -- 8 近傍なので O(1)
        dfs [start]

      -- すべてのセンサを走査して連結成分数を数える
      traverseSensors :: [(Int, Int)] -> Int -> IO Int
      traverseSensors []     acc = pure acc
      traverseSensors (v:vs) acc = do
        done <- readArray visited v
        if done
          then traverseSensors vs acc
          else flood v >> traverseSensors vs (acc + 1)

  ans <- traverseSensors sensors 0
  print ans
