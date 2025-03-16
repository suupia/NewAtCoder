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

diffOnlyOne :: String -> String -> Bool
diffOnlyOne s1 s2 = length (filter id $ zipWith (/=) s1 s2) == 1

valid :: [String] -> Bool
valid ss = and [diffOnlyOne s1 s2 | (s1, s2) <- zip ss (tail ss)]

main :: IO ()
main = do
  [n, m] <- getInts
  ss <- replicateM n getLine
  let sss = permutations ss
  let ans = or [valid ss | ss <- sss] 
  putStrLn $ if ans then "Yes" else "No" 
