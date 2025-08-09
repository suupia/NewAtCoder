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

some :: IO ()
some = do
 let xs = [1] :: [Integer]
 let ys = zip [0 :: Int ..] xs
 return ()


sumEven :: [Integer] -> Integer
sumEven xs = foldl' (\acc (i, x) -> x + acc) 0 $ filter (\(i, _) -> even i ) $ (zip [0 ..] xs)


main :: IO ()
main = do
  [n, k] <- getIntegers
  as <- getIntegers
  let bs = zipWith (-) (tail as) as
      cs = 0 : bs ++ [0]
      !_ = dbg ("cs:", cs)
      ds = zipWith (+) (tail cs) cs
      !_ = dbg ("ds:", ds)
      total = if even . length $ bs then sum bs else sumEven bs
      !_ = dbg ("total:", total)
      !_ = dbg ("sumEven ds:", sumEven bs)
      es = map (total - ) ds
      !_ = dbg ("es:", es)
      ans = if even (2*n - k) then total else minimum es
  print ans
