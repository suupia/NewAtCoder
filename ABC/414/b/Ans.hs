{-# LANGUAGE CPP #-}
import Control.Monad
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

unRle :: [(a, Integer)] -> [a]
unRle = concatMap (\(x, n) -> replicate (fromInteger n) x)

main :: IO ()
main = do
  [n] <- getInts
  infos <- replicateM n getLine
  let infos' = map ((\ (s, c) -> (head s, read @Integer c)) . break (== ' ')) infos
  let charCount = sum . map snd $ infos'
  let isTooLong = charCount > 100
  let ans = if isTooLong
           then "Too Long"
           else unRle infos'
  putStrLn ans
