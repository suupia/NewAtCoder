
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

{-- Run Length --}

rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

{-- Main --}

main :: IO ()
main = do 
  s <- getLine
  let r = rle s
  let ans = sum [if c == '0' then ceiling (fromIntegral n / 2 :: Double) else n | (c, n) <- r ]
  print ans 
