import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List
import Data.Ord

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

solve :: Int -> [Int] -> Int
solve n as = sum [x | (x,i) <- zip as' [0..] , even i] - sum [x | (x,i) <- zip as' [0..] , odd i]
    where as' =  sortOn Down as

main :: IO ()
main = do
    [n] <- getInts
    as <- getInts
    print $ solve n as
