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

-- 素朴な回文判定
isPalindrome :: Eq a => [a] -> Bool
isPalindrome xs = xs == reverse xs

main :: IO ()
main = do
  s <- getLine
  let n = length s
      sp = head [i | i <- [0..n-1], isPalindrome (drop i s)]
      rev = reverse (take sp s)
  putStrLn $ s ++ rev
