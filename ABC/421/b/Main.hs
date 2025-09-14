{-# LANGUAGE CPP #-}

import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Debug.Trace (traceShow)
import Data.List 

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif


-- | Convert a number into its digits in a given base (most significant digit first)
digitsInBase :: Integer -> Int -> [Int]
digitsInBase 0 _    = [0]
digitsInBase n base = go n []
  where
    b = toInteger base
    go 0 acc = acc
    go x acc =
      let (q, r) = x `quotRem` b
       in go q (fromInteger r : acc)

-- | Convert a list of digits in a given base (most significant digit first) into a number
fromDigitsInBase :: (Foldable t, Num a) => a -> t a -> a
fromDigitsInBase n = foldl' (\acc b -> acc * n + b) 0

f :: Int -> Int
f x = fromDigitsInBase 10 (reverse (digitsInBase (toInteger x) 10))


main :: IO ()
main = do
  [x, y] <- getInts
  let af :: Int -> Int
      af 1 = x
      af 2 = y
      af i = f (af (i - 1) + af (i - 2))
  let ans = af 10
  print ans
