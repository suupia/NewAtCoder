{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

whenOdd :: Integer -> [Integer] -> Integer
whenOdd k bs
  | odd k    = minimum (total : oddCandidates)
  | otherwise = sumEven bs
  where
    total = sum bs
    -- d_i = (差の手前) + (差の後ろ)
    ds = zipWith (+) (0 : bs) (bs ++ [0])
    oddCandidates =
      [ total - d | (idx,d) <- zip [1..] ds, odd idx ]  -- 1-indexed

sumEven :: [Integer] -> Integer
sumEven xs = sum [x | (i,x) <- zip [0..] xs, even i]

main :: IO ()
main = do
  [n, k] <- getIntegers
  as <- getIntegers
  let bs = zipWith (-) (tail as) as
  let ans
        | even k    = sumEven bs
        | otherwise = whenOdd k bs
  print ans
