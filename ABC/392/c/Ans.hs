import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Data.Tuple

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine


main :: IO ()
main = do
  n <- getInt
  ps <- getInts
  qs <- getInts
  let xs1 = zip qs ps
  let xs2 = sort $ map swap xs1
  let xs3 = zipWith (\x y -> (snd x, y)) xs2 qs
  let xs4 = sort xs3
  let ans = map snd xs4
  putStrLn $ unwords $ map show ans 
