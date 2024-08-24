import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List

import qualified Data.IntMap as IM

getInt :: IO Int
getInt = read <$> getLine

getIntList :: IO [Int]
getIntList = map read . words <$> getLine

-- 写経

main = do
  n <- getInt
  as <- getIntList
  let ans = abc331c n as
  putStrLn $ foldr ($) "" $ intersperse (' ' :) $ map shows ans


abc331c :: Int -> [Int] -> [Int]
abc331c n as = map (im IM.!) as
  where
    (bs,cs) = unzip $ IM.toAscList $ IM.fromListWith (+) $ zip as as
    im = IM.fromDistinctAscList $ zip bs $ tail $ scanr (+) 0 cs

{-
Aiは重複しうるので注意
-}
