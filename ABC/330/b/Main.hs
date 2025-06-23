{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n, l, r] <- getInts
  as <- getInts
  let xs =
        [ x | a <- as, let x = case () of
                             _
                               | a < l -> l
                               | a > r -> r
                               | otherwise -> a
        ]
  putStrLn $ unwords $ map show xs
