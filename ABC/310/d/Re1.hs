{-# LANGUAGE CPP #-}

import           Control.Monad
import           Data.Array
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, t, m] <- getInts
  bads <- fmap concat $ replicateM m $ do
    [a, b] <- getInts
    return [(a, b), (b, a)]
  let badList = accumArray (flip (:)) [] (1, n) bads
  print $ f 1 (elems badList) [] t

f :: Int -> [[Int]] -> [[Int]] -> Int -> Int
f _ [] _ 0 = 1
f _ [] _ _ = 0
f c (a0 : a) v t
  | t == 0 =
      sum [f (c + 1) a ((c : x) : delete x v) 0 | x <- v, null [() | y <- a0, y `elem` x]]
  | otherwise =
      sum [f (c + 1) a ((c : x) : delete x v) t | x <- v, null [() | y <- a0, y `elem` x]]
        + f (c + 1) a ([c] : v) (t - 1)
