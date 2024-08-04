import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
import qualified Data.Set as Set -- for ordNub

readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words
getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine

ordNub :: (Ord a) => [a] -> [a]
ordNub l = go Set.empty l
  where
    go _ [] = []
    go s (x:xs) = if x `Set.member` s then go s xs
                                      else x : go (Set.insert x s) xs

-- template

main = do
    [s, kk] <- words <$> getLine
    let k = read kk
    putStrLn $ result s k

result s k = removeDuplication s !! (k-1)

removeDuplication list = ordNub $ sort $ permutations list



-- 綺麗な解法
-- 重複を消していない分早い！　ただし、groupがどのくらいの計算速度なのかは知らない

-- main = do
--   [s, kk] <- words <$> getLine
--   let k = read kk
--   putStrLn $ (group $ sort $ permutations s) !! (k - 1) !! 0
