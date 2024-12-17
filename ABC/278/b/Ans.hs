{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IArray

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Digits --}

toDigits :: (Integral a) => a -> a -> [a]
toDigits _ 0 = [0]
toDigits n a = reverse $ unfoldr f a
  where
    f 0 = Nothing
    f x = Just (q, p)
      where
        (p, q) = divMod x n

fromDigits :: (Foldable t, Num a) => a -> t a -> a
fromDigits n = foldl' (\acc b -> acc * n + b) 0

{-- Main --}

isValid (h, m) = do
  let [a, b] = let hh = toDigits 10 h in if length hh == 1 then 0 : hh else hh
      [c, d] = let mm = toDigits 10 m in if length mm == 1 then 0 : mm else mm
      h' = fromDigits 10 [a, c]
      m' = fromDigits 10 [b, d]
  inRange (0, 23) h' && inRange (0, 59) m'

timeInc :: (Int, Int) -> (Int, Int)
timeInc (23, 59) = (0, 0)
timeInc (h, 59) = (h + 1, 0)
timeInc (h, m) = (h, m + 1)


main :: IO ()
main = do
  [h, m] <- getInts
  let (h', m') = until isValid timeInc (h, m)
  putStrLn $ unwords $ map show [h', m'] 

