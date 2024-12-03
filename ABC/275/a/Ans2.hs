{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List as List
import           Data.Maybe
import           Debug.Trace (traceShow)
import           Data.Ord

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = List.unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


main :: IO ()
main = do 
  n <- getInt
  hs <- getInts
  let hs' = zip [1..] hs
  let highest = maximumBy (\a b -> compare (snd a) (snd b)) hs'
  print $ fst highest