{-# LANGUAGE CPP #-}
import Control.Monad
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

main :: IO ()
main = do
  [n] <- getInts
  let ans = sort [(x, y, z) | x <- [0..n], y <- [0..n], z <- [0..n], x + y + z <= n]
  foldM_ printTuple () ans
    where 
      printTuple :: () -> (Int, Int, Int) -> IO ()
      printTuple _ (x, y, z) = putStrLn $ unwords [show x, show y, show z]
