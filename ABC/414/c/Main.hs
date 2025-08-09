{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

-- | Convert a number into its digits in a given base
toDigits :: (Integral a) => a -> a -> [a]
toDigits _ 0 = [0]
toDigits n a = reverse $ unfoldr f a
  where
    f 0 = Nothing
    f x = Just (q, p)
      where
        (p, q) = divMod x n

-- | Convert a list of digits in a given base back into a number
fromDigits :: (Foldable t, Num a) => a -> t a -> a
fromDigits n = foldl' (\acc b -> acc * n + b) 0

test :: IO ()
test = do
  let palindromicDigits = [1,2,1]
  let palindromic = fromDigits 10 palindromicDigits
  let baseA = 8
  let convertedDigits = toDigits baseA palindromic 
  let isPalindromic = convertedDigits == reverse convertedDigits
  let !_ = dbg ("palindromicDigits", palindromicDigits, "palindromic", palindromic, "convertedDigits", convertedDigits, "isPalindromic", isPalindromic)
  return ()

test1000 :: IO ()
test1000 = do
  let baseA = 8
  let n = 1000
  let len1 = [[a] | a <- [0..9]] :: [[Integer]]
  let len2 = [[a, a] | a <- [1..9]] :: [[Integer]]
  let len3 = [[a, b, a] | a <- [1..9], b <- [0..9]] :: [[Integer]]
  let palindromicDigitsList = len1 ++ len2 ++ len3
  let !_ = dbg ("palindromicDigitsList", palindromicDigitsList)
  let palindromicList = filter (<= n) $ map (fromDigits 10) palindromicDigitsList
  let !_ = dbg ("palindromicList", palindromicList)
  let ans = sum $ filter (\digit -> let converted = (toDigits baseA) digit in converted == reverse converted) $ palindromicList
  let !_ = dbg ("ans", ans)
  let isCorrect = ans == 2155
  let !_ = dbg ("isCorrect", isCorrect)
  return ()

main :: IO ()
main = do
  -- test
  -- test1000 
  [baseA] <- getIntegers
  [n] <- getIntegers
  let len1 = [[a] | a <- [0..9]] :: [[Integer]]
  let len2 = [[a, a] | a <- [1..9]] :: [[Integer]]
  let len3 = [[a, b, a] | a <- [1..9], b <- [0..9]] :: [[Integer]]
  let len4 = [[a, b, b, a] | a <- [1..9], b <- [0..9]] :: [[Integer]]
  let len5 = [[a, b, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9]] :: [[Integer]]
  let len6 = [[a, b, c, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9]] :: [[Integer]]
  let len7 = [[a, b, c, d, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9], d <- [0..9]] :: [[Integer]]
  let len8 = [[a, b, c, d, d, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9], d <- [0..9]] :: [[Integer]]
  let len9 =  [[a, b, c, d, e, d, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9], d <- [0..9], e <- [0..9]] :: [[Integer]]
  let len10 = [[a, b, c, d, e, e, d, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9], d <- [0..9], e <- [0..9]] :: [[Integer]]
  let len11 = [[a, b, c, d, e, f, e, d, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9], d <- [0..9], e <- [0..9], f <- [0..9]] :: [[Integer]]
  let len12 = [[a, b, c, d, e, f, f, e, d, c, b, a] | a <- [1..9], b <- [0..9], c <- [0..9], d <- [0..9], e <- [0..9], f <- [0..9]] 
  let palindromicDigitsList = len1 ++ len2 ++ len3 ++ len4 ++ len5 ++ len6 ++ len7 ++ len8 ++ len9 ++ len10 ++ len11 ++ len12
  -- let palindromicDigitsList = [[a, b, c, d, e, f, f, e, d, c, b, a] | a <- [0..9], b <- [0..9], c <- [0..9], d <- [0..9], e <- [0..9], f <- [0..9]] ++ [[1,0,0,0,0,0,0,0,0,0,0,0,0]] ::[[Integer]]
  let palindromicList = filter (<= n) $ map (fromDigits 10) palindromicDigitsList 
  -- let !_ = dbg palindromicList
  let convertedDigitsList = map (toDigits baseA) palindromicList
  -- let !_ = dbg ("convertedDigitsList", convertedDigitsList)
  let goodConvertedDigitsList = map (fromDigits baseA) $ filter (\digits -> digits == reverse digits) convertedDigitsList
  -- let !_ = dbg ("goodConvertedDigitsList", goodConvertedDigitsList)
  let ans = sum $ filter (\digit -> let converted = toDigits baseA digit in converted == reverse converted) $ palindromicList
  print ans 
