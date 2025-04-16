import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.Vector.Unboxed (Vector, (!))
import qualified Data.Vector.Unboxed as V
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n, p, q] <- getInts
  asList <- getInts
  let as = V.fromListN n (map (`mod` p) asList)
  let ans = countCombinations as n p q
  print ans

countCombinations :: Vector Int -> Int -> Int -> Int -> Int
countCombinations as n p q =
  length
    [ ()
    | i <- [0 .. n - 5]
    , j <- [i + 1 .. n - 4]
    , k <- [j + 1 .. n - 3]
    , l <- [k + 1 .. n - 2]
    , m <- [l + 1 .. n - 1]
    , (as ! i * as ! j `mod` p * as ! k `mod` p * as ! l `mod` p * as ! m `mod` p) `mod` p == q
    ]
