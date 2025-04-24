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

solve :: [Int] -> Int -> IO [Int] 
solve [] parent = return [parent]
solve xs parent = do
  putStrLn $ '?' : ' ' : unwords (map show xs)
  [a] <- getInts
  let m = length xs `div` 2
  fstList <- solve (take m xs) a
  sndList <- solve (drop m xs) (parent `or` a)
  return $ fstList ++ sndList

main :: IO ()
main = do
  [n, k] <- getInts
  ans <- solve [1..n] 0 
  print ans
