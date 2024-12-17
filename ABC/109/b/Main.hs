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

continus :: [String] -> Bool
continus [] = True
continus [_] = True
continus (w:ws)
  | last w == head (head ws) = continus ws
  | otherwise = False

noDuplicate :: [String] -> Bool
noDuplicate ws = length ws == length (group $ sort ws)

main :: IO ()
main = do 
  n <- getInt
  ws <- replicateM n getLine
  let isShiritori = continus ws && noDuplicate ws 
  putStrLn $ if isShiritori then "Yes" else "No"
