{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Bool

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

solve t as bs = go as bs
  where
    go (a:as) (b:bs)
      | a <= b && b <= a + t = go as bs -- Sale takoyaki 'a' to customer 'b'
      | otherwise = go as (b:bs) -- Ignore takoyaki 'a' and try next takoayki 
    go _ [] = True -- All customers are served
    go _ _ = False -- There are some remaining customers
    
main :: IO ()
main = do
  t <- getInt
  n <- getInt
  as <- getInts
  m <- getInt
  bs <- getInts
  putStrLn . bool "no" "yes" $ solve t as bs
