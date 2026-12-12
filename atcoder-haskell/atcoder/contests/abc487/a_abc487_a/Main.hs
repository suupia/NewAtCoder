{-# LANGUAGE CPP #-}

module Main where

import           Control.Monad
import           Lib.IO
-- import           Lib.BFS
-- import           Lib.BinarySearch
-- import           Lib.Combination
-- import           Lib.Debug
-- import           Lib.Dijkstra
-- import           Lib.DP
-- import           Lib.FenwickTree
-- import           Lib.Grid
-- import           Lib.IOArray
-- import           Lib.ModInt
-- import           Lib.Number
-- import           Lib.Seq
-- import           Lib.Shakutori
-- import           Lib.UnionFind

main :: IO ()
main = do
  [a, b] <- getInts
  putStrLn $ if a * 254 > b * 100 then "A" else "B"
