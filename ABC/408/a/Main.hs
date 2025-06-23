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

main :: IO ()
main = do
  [n, s] <- getInts
  ts' <- getInts
  let ts = 0 : ts'
  let ans = all (\d -> d <= s) $ zipWith (-) (tail ts) ts
  let !_ = dbg $ zipWith (-) (tail ts) ts
  putStrLn $ if ans then "Yes" else "No" 
