{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [q] <- getInts
  qs <- replicateM q getInts
  foldM_
    ( \xs query -> do
      case query of
        [1, x] -> do
          let xs' = x : xs
          let !_ = dbg xs'
          return xs'
        [2, k] -> do
          print (xs !! (k - 1))
          return xs
        _ -> error "Invalid query"
    )
    [] 
    qs
