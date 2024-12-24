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

main :: IO ()
main = do 
  [n, t] <- getInts
  as <- getInts
  let m = t `mod` sum as
  let ans = last $ takeWhile (\x -> snd x >= 0) $ zip [1..] $ scanl' (+) m $ map (*(-1)) as
  putStrLn . unwords . map show $ [fst ans, snd ans]