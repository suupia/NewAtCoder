{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Ix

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
  xs <- replicateM n $ do
    [w, x] <- getInts
    return (w, x)

  let res = [sum [w | (w, x) <- xs, inRange (9, 17) ((t + x) `mod` 24)] | t <- [0 .. 23]]

  print $ maximum res
