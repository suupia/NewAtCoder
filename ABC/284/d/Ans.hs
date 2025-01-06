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

squareRoot :: Int -> Int
squareRoot = floor . sqrt . fromIntegral

solve :: Int -> (Int, Int)
solve n =
  let mx = 3^3 * 10^6
      d = head [d | d <- [2..mx], n `mod` d == 0]
  in if (n `div` d) `mod` d == 0 then (d, n `div` d^2) else (floor . sqrt . fromIntegral $ (n `div` d), d) 

main :: IO ()
main = do
  t <- getInt
  forM_ [1..t] $ \_ -> do
    n <- getInt
    let (p, q) = solve n
    putStrLn $ unwords $ map show [p, q]
