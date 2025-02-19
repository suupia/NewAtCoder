{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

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

step' :: Int -> Int -> (Integer, Bool) -> (Integer, Bool)
step' x i (acc, done)
  | done = (acc, done)
  | otherwise = if i > x
                then (acc, True)
                else (acc + fromIntegral i, False)

step :: Int -> Int -> ((Integer, Bool) -> (Integer, Bool)) -> (Integer, Bool) -> (Integer, Bool)
step x i next (acc, done)
  | done = (acc, done)
  | otherwise = if i > x
                then (acc, True)
                else next (acc + fromIntegral i, False)

main :: IO ()
main = do
  [n, x] <- getInts
  let (ans , _) = foldr (step x) id [1..n] (0, False)
  print ans 
  let (ans', _) = foldr (step' x) (0, False) [1..n]
  print ans'
