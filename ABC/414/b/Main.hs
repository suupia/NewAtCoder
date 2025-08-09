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


unRle :: [(a, Int)] -> [a]
unRle = concatMap (\(x, n) -> replicate n x)

main :: IO ()
main = do
  [n] <- getInts
  infos <- replicateM n getLine
  let snds = map ((:[])  . (!!1)) infos
  let infos' = map ((\ (s, c) -> (head s, read @Integer c)) . break (== ' ')) infos
  let infos'' = map ((\ (s, c) -> (head s, read @Int c)) . break (== ' ')) infos
  let !_ = dbg infos'
  let charCount = sum . map snd $ infos'
  let isTooLong = charCount > 100
  let ans = if isTooLong
           then "Too Long"
           else unRle infos''
  putStrLn ans
