{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

intToChar :: Int -> Char
intToChar x 
    | x == 0 = '0'
    | x == 1 = '1'
    | x == 2 = '2'
    | x == 3 = '3'
    | x == 4 = '4'
    | x == 5 = '5'
    | x == 6 = '6'
    | x == 7 = '7'
    | x == 8 = '8'
    | x == 9 = '9'
    | otherwise = '-'



bar a b = b `mod` a == 0

main :: IO ()
main = do
  [n] <- getInts
  let js = [j | j <- [1..n], n `mod` j == 0]
  let xs = [si | i <- [0..n], let si = if (not . null) (ws i) then intToChar . minimum $ ws i else '-']
            where ws i = [j | j <- js, bar (n `div` j) i]
  let !_ = dbg xs
  putStrLn $ xs
