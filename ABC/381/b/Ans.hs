{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List as List
import           Data.Maybe
import           Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = List.unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


{-- Main --}

chunk :: Int -> [a] -> [[a]]
chunk _ [] = []
chunk n xs = take n xs : chunk n (drop n xs)

main :: IO ()
main = do 
  s <- getLine
  let isSizeEven = even $ length s
  let isContinuousTwo = all (uncurry (==) . (\case [a, b] -> (a, b); _ -> error "Invalid")) (chunk 2 s)
  let isCountIsOnlyTwo = all ((== 2) . length) (group $ sort s)
  putStrLn $ if isSizeEven && isContinuousTwo && isCountIsOnlyTwo then "Yes" else "No"
