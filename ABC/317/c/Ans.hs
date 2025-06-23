{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

import           Control.Monad        (replicateM)
import           Data.Array.IArray
import           Data.Bits            (bit, setBit, testBit)
import qualified Data.ByteString.Char8 as BS
import           Data.Char            (isSpace)
import           Data.List            (unfoldr)
#ifndef ATCODER
import           Debug.Trace          (traceShow)
#endif

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> ()
dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> ()
dbg = const ()
#endif

longestPath :: Array Int [(Int,Int)]  -- ^ adjacency list (0‑based)
            -> Int                    -- ^ number of vertices
            -> Int                    -- ^ maximum path length
longestPath graph n =
  maximum [ dfs v (bit v) 0 | v <- [0..n-1] ]
  where
    dfs :: Int -> Int -> Int -> Int
    dfs v visited acc =
      let nexts = [ (u,c) | (u,c) <- graph ! v
                          , not (testBit visited u) ]
          best  = [ dfs u (setBit visited u) (acc + c) | (u,c) <- nexts ]
      in  if null best then acc else maximum best

main :: IO ()
main = do
  [n, m] <- getInts
  edges  <- fmap concat . replicateM m $ do
               [a, b, c] <- getInts
               -- store both directions (0-indexed)
               let a' = a - 1
                   b' = b - 1
               pure [(a',(b',c)), (b',(a',c))]

  -- adjacency list as Array (0-indexed)
  let graph :: Array Int [(Int,Int)]
      graph = accumArray (flip (:)) [] (0, n-1) edges
      !_ = dbg graph

  print $ longestPath graph n

