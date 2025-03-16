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

almostEqual :: Char -> Char -> Bool
almostEqual x y 
  | x == y = True
  | x == 'o' && y == '0' = True
  | x == '0' && y == 'o' = True
  | x == 'l' && y == '1' = True
  | x == '1' && y == 'l' = True
  | otherwise = False

solve :: String -> String -> Bool
solve [] [] = True
solve (s:ss) (t:ts) = if almostEqual s t then solve ss ts else False

main :: IO ()
main = do
  n <- getInt
  s <- getLine
  t <- getLine
  putStrLn $ if solve s t then "Yes" else "No"
