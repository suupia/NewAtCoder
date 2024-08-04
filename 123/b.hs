import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
import Data.List (nub)
import Language.Haskell.TH (prim)
import qualified Data.Ord as Int

readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words

getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine

main = do
    -- xs <- getIntList
    xs <- replicateM 5 $ getInt
    let lastOrder = findMinOnesPlace xs 9 (head xs)
    let xsWithoutLastOrder = delete lastOrder xs
    let sum = roundUpSum xsWithoutLastOrder 0 + lastOrder
    print sum


findMinOnesPlace :: [Int] -> Int -> Int -> Int
findMinOnesPlace [] min val = val
findMinOnesPlace (x:xs) min val = if  x `mod` 10 < min && 0 /= x `mod` 10
                      then findMinOnesPlace xs (x `mod` 10) x
                      else findMinOnesPlace xs min val

roundUpSum :: [Int] -> Int -> Int
roundUpSum xs sum
  = foldl (\ sum x -> sum + roundUpToNearestTen x) sum xs



roundUpToNearestTen :: Int -> Int
roundUpToNearestTen x = if remainder == 0 then x else x + (10 - remainder)
  where remainder = x `mod` 10
