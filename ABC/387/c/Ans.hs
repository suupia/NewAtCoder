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

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}

-- 数値を桁ごとのリストに変換する
toDigits :: Integer -> [Int]
toDigits = reverse . unfoldr (\x -> if x == 0 then Nothing else Just (fromIntegral (x `mod` 10), x `div` 10))

-- 
-- 1. x=R
-- 2. xはn桁の数であり、上からk(1<=k<=n-1)桁目までの数がRと一致し、上からk+1桁目の数がd_k+1未満である
-- 3. xはn桁の数であり、上から1桁目の数がd_1未満である
-- 4. xは(1<=k<=n-1)桁の数である

countSnake :: Integer -> Integer
countSnake r = f1 digits + f2 digits + f3 digits + f4 digits
  where 
    digits = toDigits r 
    n = length digits
    d1 = head digits
    f1 xs = if all (d1 >) (tail xs) then 1 else 0
    f2 xs =
      sum
        [ if any (>= d1) (take (k - 1) (tail xs))
            then 0
            else fromIntegral $ min d1 (xs !! k) * d1 ^ (n - (k + 1))
        | k <- [1 .. n - 1]
        ]
    f3 _ = sum [fromIntegral j ^ (n - 1) | j <- [1..d1 - 1]]
    f4 _ = sum [j ^ (k - 1)| j <- [1..9], k <- [1..n - 1]]

main :: IO ()
main = do
  [l, r] <- getIntegers
  print $ countSnake r - countSnake (l - 1) 