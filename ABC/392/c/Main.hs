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

tSwap :: (a, b) -> (b, a)
tSwap (a, b) = (b, a)

main :: IO ()
main = do
  n <- getInt
  ps <- getInts
  qs <- getInts
  let xs1 = zip qs ps
  let !_ = dbg xs1
  let xs2 = sort $ map tSwap xs1
  let !_ = dbg xs2
  let xs3 = zipWith (\x y -> (snd x, y)) xs2 qs
  let !_ = dbg xs3
  let xs4 = sort xs3
  let !_ = dbg xs4
  let ans = map snd xs4
  putStrLn $ unwords $ map show ans 
