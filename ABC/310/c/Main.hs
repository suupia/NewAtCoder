{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)
import qualified Data.Set as Set

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


{-- Main --}

-- Assuming `reverseDango` is a function defined elsewhere
f :: [String] -> Set.Set (Set.Set String) -> Int
f [] _ = 0
f (s:ss) set =
    if any (`Set.member` set) [Set.singleton s, Set.singleton (reverse s)]
        then f ss set
        else 1 + f ss (Set.insert (Set.singleton s) $ Set.insert (Set.singleton (reverse s)) set)

main :: IO ()
main = do 
  n <- getInt
  ss <- replicateM n getLine
  let ans = f ss Set.empty
  print ans 

