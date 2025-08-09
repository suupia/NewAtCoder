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


recursiveRead :: IO [Int]
recursiveRead = do
  [a] <- getInts
  let !_ = dbg a
  if a == 0
    then return [0]
    else do
      rest <- recursiveRead
      return (a : rest)

main :: IO ()
main = do
  as <- recursiveRead
  mapM_ print (reverse as)
