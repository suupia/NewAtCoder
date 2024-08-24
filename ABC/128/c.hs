-- import Control.Monad
-- import qualified Data.ByteString.Char8 as BS
-- import Data.Maybe
-- import Data.Char(digitToInt)
-- import Data.List
-- import qualified Data.Set as Set -- for ordNub

-- readInt = fst . fromJust . BS.readInt
-- readIntList = map readInt . BS.words
-- getInt = readInt <$> BS.getLine
-- getIntList = readIntList <$> BS.getLine

import Control.Monad (replicateM)
import Data.Bits ((.&.))
import Data.List (foldl')

type Light = [Int]

main :: IO ()
main = do
    [n, m] <- map read . words <$> getLine
    lights <- replicateM m $ do
        _:arr <- map read . words <$> getLine
        return (map (subtract 1) arr)  -- 0-indexed
    p <- map read . words <$> getLine
    print $ solve n m lights p

solve :: Int -> Int -> [Light] -> [Int] -> Int
solve n m lights p =
    let configurations = [0..(2^n - 1)]
    in length $ filter (isValidConfiguration lights p) configurations

isValidConfiguration :: [Light] -> [Int] -> Int -> Bool
isValidConfiguration lights p conf =
    let lightStatuses = map (\light -> foldl' (\acc idx -> if conf .&. (1 `shiftL` idx) /= 0 then acc + 1 else acc) 0 light) lights
    in all (\(status, pi) -> status `mod` 2 == pi) (zip lightStatuses p)

shiftL :: Int -> Int -> Int
shiftL x y = x * (2 ^ y)
