import Control.Monad.ST
import Data.Array.ST
import Data.Array.Unboxed
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
    [n] <- getInts
    as <- getInts
    let asArr = listArray (0, n-1) as :: UArray Int Int
    let left = computeLeft asArr n
    let right = computeRight asArr n
    let maxSum = maximum [ left ! i + right ! (i+1) | i <- [1..n-1] ]
    print maxSum

computeLeft :: UArray Int Int -> Int -> UArray Int Int
computeLeft as n = runSTUArray $ do
    flag <- newArray (1, n) False
    arr <- newArray (1, n) 0
    let go i cnt | i > n = return arr
                 | otherwise = do
            let a = as ! (i-1)
            f <- readArray flag a
            if not f
                then do
                    writeArray flag a True
                    writeArray arr i (cnt + 1)
                    go (i+1) (cnt + 1)
                else do
                    writeArray arr i cnt
                    go (i+1) cnt
    go 1 0

computeRight :: UArray Int Int -> Int -> UArray Int Int
computeRight as n = runSTUArray $ do
    flag <- newArray (1, n) False
    arr <- newArray (1, n) 0
    let go i cnt | i > n = return arr
                 | otherwise = do
            let pos = n - i
            let a = as ! pos
            f <- readArray flag a
            if not f
                then do
                    writeArray flag a True
                    writeArray arr (n - i + 1) (cnt + 1)
                    go (i+1) (cnt + 1)
                else do
                    writeArray arr (n - i + 1) cnt
                    go (i+1) cnt
    go 1 0
