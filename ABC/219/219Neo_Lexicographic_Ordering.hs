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


abc = ['a'..'z']

main = do
    x <- getLine
    n <- getInt
    ss <- replicateM n getLine
    mapM_ putStrLn $ result x ss

result x ss = map (toOrigin x) $ sort $ map (toOld x) ss

convertChar :: Char -> String -> String -> Char
convertChar char list1 list2 = list2 !! i
 where Just i = elemIndex char list1

convertString :: String -> String -> String -> String
convertString str list1 list2 = map (\y -> convertChar y list1 list2) str

toOrigin :: String -> String -> String
toOrigin x str = convertString str abc x

toOld :: String -> String -> String
toOld x str = convertString str x abc



-- 他の人
-- import Control.Monad
-- import Data.List

-- abc :: [Char]
-- abc = ['a'..'z']

-- conv :: String -> String -> String -> String
-- conv table1 table2 = map (\x -> snd $ head $ filter ((==x).fst) dict1)
--     where dict1 = zip table1 table2

-- trans :: String -> [String] -> [String]
-- inverse :: String -> [String] -> [String]
-- trans table = map (conv table abc)
-- inverse table = map (conv abc table)

-- solve :: String -> [String] -> [String]
-- solve table = inverse table . sort . trans table

-- main :: IO ()
-- main = do
--     table <- getLine
--     n <- readLn
--     ss <- replicateM n getLine
--     mapM_ putStrLn $ solve table ss

-- 別の人
--import Data.List

-- abc = "abcdefghijklmnopqrstuvwxyz"

-- f :: Char -> String -> String -> Char
-- f c lex1 lex2 = lex2 !! i
--  where Just i = elemIndex c lex1

-- convertString lex1 lex2 = map (\y -> f y lex1 lex2)

-- main = do
--   x <- getLine
--   n <- getLine
--   ss <- lines <$> getContents
--   let xs = [convertString x abc s | s <- ss]
--   mapM_ putStr [convertString abc x s ++ "\n" | s <- sort xs]
