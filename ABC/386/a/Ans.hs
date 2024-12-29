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

isFullHouse :: [Int] -> Bool
isFullHouse xs = 
  let xs' = sort xs
      gropCountOK = (==2) $ length $ group xs'
      groupOK = map ((>= 2) . length) (group xs')
  in gropCountOK && and groupOK 

main :: IO ()
main = do 
  [a, b, c, d] <- getInts
  let canFullHouse = or [isFullHouse [a, b, c, d, x] | x <- [a, b, c, d]]
  putStrLn $ if canFullHouse then "Yes" else "No"

