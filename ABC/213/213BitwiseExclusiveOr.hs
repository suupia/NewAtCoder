import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
 
readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words
getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine

main = do
    [a,b] <- getIntList
    print $ result a b

result a b = bitsToInt $ xor (intToBits a) (intToBits b)

type Bits = [Bool]

xorBool :: Bool -> Bool -> Bool
xorBool value1 value2 = (value1 || value2) && (not(value1 && value2))

xorPair :: (Bool,Bool) -> Bool
xorPair (v1, v2) = xorBool v1 v2

xor :: [Bool] -> [Bool] -> [Bool]
xor list1 list2 = map xorPair (zip list1 list2)



intToBit' :: Int -> Bits
intToBit' 0 = [False]
intToBit' 1 = [True]
intToBit' n = if (remainder == 0)
              then False : intToBit' nextVal
              else True : intToBit' nextVal
    where remainder = n `mod` 2
          nextVal = n `div` 2 

maxBits :: Int
maxBits = length (intToBit' maxBound)


--Bitsにする
intToBits :: Int -> Bits
intToBits n = leadingFalses ++ reversedBits
    where reversedBits = reverse (intToBit' n)
          missingBits = maxBits - (length reversedBits)
          leadingFalses = take missingBits (cycle [False])

--Bitsから変換
bitsToInt :: Bits -> Int
bitsToInt bits = sum (map (\x -> 2^(snd x)) trueLocation)
      where size = length bits
            indices = [size - 1, size - 2 .. 0] --指数
            trueLocation = filter (\x -> fst x == True)
                           (zip bits indices)

