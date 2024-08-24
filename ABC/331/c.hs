import Control.Monad
import Data.List
import qualified Data.Map as Map
import System.Directory (createDirectory)

getInt :: IO Int
getInt = read <$> getLine

getIntList :: IO [Int]
getIntList = map read . words <$> getLine

getIntList' :: Int -> IO [Int]
getIntList' n = replicateM n getInt


main :: IO ()
main = do
    n <- getInt
    as <- getIntList
    let s = sum as
    let d = createDictionary $ addIndex as
    let sortedAsPair = sortBy (\(v1, _) (v2, _) -> compare v1 v2) $ addIndex as
    let d' = applyAll  sortedAsPair
    let sortedD = sortBy (\(v1, _) (v2, _) -> compare v1 v2) d
    -- putStrLn $ unwords $ map show sortedD
    let ans = correctSolution sortedD s
    -- putStrLn $ unwords $ map show ans
    let sortedAns = sortBy (\(i1, _) (i2, _) -> compare i1 i2) ans
    let ans' = map snd sortedAns
    putStrLn $ unwords $ map show ans'

naiveSolution :: [Int] -> [Int]
naiveSolution as = [sumLargerThan ai as| ai <- as]

sumLargerThan :: Int -> [Int] -> Int
sumLargerThan ai as = sum $ filter (> ai) as

naiveSolution' :: [Int] -> [Int]
naiveSolution' as = [ans | ai <- as, let ans = sum $ filter (> ai) as]

type Value = Int
type Index = Int

addIndex :: [Value] -> [(Value, Index)]
addIndex as = zip as [0..]

createDictionary :: [(Value, Index)] -> [(Value, [Index])]
createDictionary as = foldl updateDict [] as
    where
        updateDict :: [(Value, [Index])] -> (Value, Index) -> [(Value, [Index])]
        updateDict [] (v, i) = [(v, [i])]
        updateDict ((accV, accI):accs) (v, i) = if  accV == v
                                         then (accV, i:accI):accs
                                         else (accV, accI):updateDict accs (v, i)

createDictionary' :: [(Value, Index)] -> [(Value, [Index])]
createDictionary' as = Map.toList $ foldl updateDict Map.empty as
    where
        updateDict :: Map.Map Value [Index] -> (Value, Index) -> Map.Map Value [Index]
        updateDict dict (v, i) = Map.insertWith (++) v [i] dict

duplicationFunc :: Int -> [(Value, [Index])] -> (Value, Index) -> [(Value, [Index])]
duplicationFunc _ [] (v,i) = [(v, [i])]
duplicationFunc pre accs (v,i) = if accLastV == pre
                            then  init accs ++ [(accLastV, accLastIs ++ [i])]
                            else   accs ++ [(v, [i])]
        where   (accLastV, accLastIs) = last accs


-- applyAll :: [(Value, Index)] -> [(Value, [Index])]
-- applyAll as = foldl (duplicationFunc firstA ) [] as
--     where firstA = fst $ head as


-- applyAll :: [(Value, Index)] -> (Value, [Index])
-- applyAll  as = myFoldl (fst $ head as) [] as
--     where
--         myFoldl :: Value -> [(Value, [Index])] -> [(Value, Index)] -> [(Value, [Index])]
--         myFoldl  s v [] = v
--         myFoldl  s v (a:as) = myFoldl firstA (duplicationFunc firstA as a ) as
--             where firstA = fst $ head as

applyAll :: [(Value, Index)] -> [(Value, [Index])]
applyAll as = foldl applyFunc [] as
    where
        applyFunc :: [(Value, [Index])] -> (Value, Index) -> [(Value, [Index])]
        applyFunc acc (val, idx) = duplicationFunc (fst $ head as) acc (val, idx)

-- againSolve :: [(Value, Index)] -> Int -> [(Value, Index)]
-- againSolve as s = foldl duplicationFunc' [] as



correctSolution :: [(Value, [Index])] -> Int -> [(Index, Value)]
correctSolution [] _ = []
correctSolution ((v, iList):rest) s = zip iList (repeat nextS) ++ correctSolution rest nextS
    where nextS = s - v * length iList
