{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)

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

main :: IO ()
main = do 
  n <- getInt
  ss <- replicateM n getLine
  let condition1 = all (\s -> head s `elem` "HDCS") ss
  let condition2 = all (\s -> last s `elem` "A23456789TJQKS") ss
  let condition3 = and [ss !! i /= ss !! j | i <- [0..n-1], j <- [i+1..n-1]]
  putStrLn $ if condition1 && condition2 && condition3 then "Yes" else "No"

