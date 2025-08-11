{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Integer)]
rle = map (\x -> (head x, fromIntegral . length $ x)) . group

main :: IO ()
main = do
  s <- getLine
  let res = rle . sort $ s
  let !_ = dbg res
  let n = fromIntegral . length $ res 
  let !_ = dbg n
  let ans = foldl' (\acc ((c, cnt), i) -> acc + (n - (i+1)) * cnt) 0 (zip res [0..]) :: Integer
  print $ if ans == 0 then 1 else ans
