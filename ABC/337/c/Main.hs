{-# LANGUAGE CPP #-}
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

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  let edges = zip as [1..] 
  let !_ = edges
  let graph = accumArray @Array (flip (:)) [] (-1, n) edges :: Array Int [Int]
  let !_ = dbg graph
  let f :: Int -> [[Int]]
      f i
        | (i <= n) && (not . null $ graph ! i) = (graph ! i) : f (head $ graph ! i)
        | otherwise = []
  let paths = f (-1)
  let !_ = dbg paths
  let ans = concat paths
  putStrLn $ unwords $ map show ans
