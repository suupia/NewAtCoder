import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char(digitToInt)
import Data.List
import Data.Function
import qualified Data.Set as Set -- for ordNub
import Language.Haskell.TH (prim)
import Data.Ord (Down(Down))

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

-- main = do
--     n <- getInt
--     prelist <- replicateM n getLine
--     let lists = map words prelist
--     let list = map (\pair ->(pair!!0 , read ( pair !! 1) :: Int)) lists
--     let flist = zip list [1..]
--     let fflist = fucn flist
--     -- print $ fflist
--     let resultList =   map snd fflist
--     mapM_  print  resultList
--     -- print $ result


-- fucn :: [((String, Int), Int)] -> [((String, Int), Int)]
-- fucn list = sortOn (fst . fst) alist
--  where alist = sortBy  ( flip compare `on` snd . fst) list

--- rigakurage さんを参考に直した

main = do
  n <- getInt
  preList <- replicateM n getLine
  let wordsList = map words preList
  let numList = map show [1..]
  let list = zipWith (\x y -> x : y) numList wordsList
  let restaurants = map toRestaurant list
  mapM print $ sort $ restaurants

type Index = Int
type Name = String
type Point = Int
data Restaurant = Res ( Index , Name , Point )

instance Eq Restaurant where
  (Res (x,y,z)) == (Res (x',y',z')) = x == x' && y == y' && z == z'

instance Ord Restaurant where
  compare (Res (x,y,z)) (Res (x',y',z'))
    | x == x' && y == y' && z == z' = EQ
    | y > y' || (y == y' && z' > z) = GT
    | otherwise = LT

instance Show Restaurant where
  show (Res (x,y,z)) = show x

toRestaurant :: [String] -> Restaurant
toRestaurant strs = Res(read $ strs!!0, strs!!1,read $ strs!!2)
