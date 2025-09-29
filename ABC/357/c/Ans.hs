{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- 1段階レベルを上げる（レベルk -> レベルk+1）
step :: [[Char]] -> [[Char]]
step prev =
  let l = length prev
      whiteBlock = replicate l (replicate l '.') -- 中央の l×l を '.' で埋める
      tile x y
        | x == 1 && y == 1 = whiteBlock
        | otherwise = prev
   in -- 3×3 ブロックを上中下の順に並べ、それぞれ l 行ずつ積む
      concat
        [ [ concat
              [ tile x y !! i | y <- [0 .. 2] -- タイル列
              ]
            | i <- [0 .. l - 1] -- タイル内の行
          ]
          | x <- [0 .. 2] -- タイル行
        ]

main :: IO ()
main = do
  [n] <- getInts
  let carpet = iterate step ["#"] !! n
  mapM_ putStrLn carpet
