{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group


f :: Eq a => [(a, Int)] -> [(a, Int)]
f [] = []
f ((c0, i) : []) = [(c0, i)]
f ((c0, i) : (c1, j) : xs)
  | c0 == c1 = f ((c0, max i j) : xs)
  | otherwise = (c0, i) : f ((c1, j) : xs)

total n = n * (n + 1) `div` 2

main :: IO ()
main = do
  [n] <- getInts
  s <- getLine
  let res = sort . rle $ s
  let ans = sum . map snd $ f res
  print ans
