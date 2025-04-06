{-# LANGUAGE CPP #-}

import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import qualified Data.Set              as Set
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

solve ss = go Set.empty ss
  where
    go dangos (s : ss) =
      if Set.member s dangos
        then go dangos ss
        else 1 + go (Set.insert (reverse s) $ Set.insert s dangos) ss
    go _ [] = 0

main :: IO ()
main = do
  [n] <- getInts
  ss <- replicateM n getLine
  print $ solve ss
