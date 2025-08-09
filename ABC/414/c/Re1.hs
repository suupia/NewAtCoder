{-# LANGUAGE CPP #-}
import qualified Data.ByteString.Char8 as BS
import Data.Char   (isSpace)
import Data.List   (unfoldr)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

-- n を base 進に展開した各桁（最上位→最下位）
digitsInBase :: Integer -> Int -> [Int]
digitsInBase 0 _    = [0]
digitsInBase n base = go n []
  where
    b = toInteger base
    go 0 acc = acc
    go x acc =
      let (q, r) = x `quotRem` b
       in go q (fromInteger r : acc)

isPalindrome :: Eq a => [a] -> Bool
isPalindrome xs = xs == reverse xs

isPalBase :: Integer -> Int -> Bool
isPalBase n base = isPalindrome (digitsInBase n base)

-- 与えられた上限 limit 以下の十進パリンドロームを列挙
generatePalindromes :: Integer -> [Integer]
generatePalindromes limit = concatMap gen [1 .. maxHalf - 1]
  where
    d       = length (show limit)                 -- 桁数
    maxHalf = 10 ^ ((d + 1) `div` 2) :: Integer   -- 列挙する上半分の上限
    gen :: Integer -> [Integer]
    gen i =
      let s        = show i
          rev      = reverse s
          palEven  = read (s ++ rev)              :: Integer   -- 偶数桁
          palOdd   = read (s ++ drop 1 rev)       :: Integer   -- 奇数桁
      in  filter (<= limit) [palOdd, palEven]

solve :: Int -> Integer -> Integer
solve a n = sum [p | p <- generatePalindromes n, isPalBase p a]

main :: IO ()
main = do
  [a] <- getInts        -- 基数 A (Int)
  [n] <- getIntegers    -- 上限 N (Integer)
  print $ solve a n
