{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [x, y] <- words <$> getLine
  let ans = (x == "Ocelot" && (y == "Serval" || y == "Lynx")) || (x == "Serval" && y == "Lynx")
  putStrLn $ if ans then "No" else "Yes"
