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

solve :: String -> Bool
solve [_] = False
solve (x:y:xs)
  | x == 'a' && y == 'b' = True
  | x == 'b' && y == 'a' = True
  | otherwise = solve (y:xs)

main :: IO ()
main = do
  [n] <- getInts
  s <- getLine
  let ans = solve s
  putStrLn $ if ans then "Yes" else "No"
