{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.List.Extra

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, l, r] <- getInts
  let xs = [1..n]
  let a1 = take (l-1) xs
      a2 = drop (l-1) (dropEnd (n - r) xs)
      a3 = drop r xs
      !_ = dbg ("a1", a1, "a2", a2, "a3", a3)
      ans = a1 ++ reverse a2 ++ a3
  putStrLn $ unwords $ map show ans
