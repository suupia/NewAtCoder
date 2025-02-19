{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.List.Extra (groupOn)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

rleOn :: Eq b => (a -> b) -> [a] -> [(a, Int)]
rleOn f = map (\g -> (head g, length g)) . groupOn f

rleBS :: BS.ByteString -> [(Char, Int)]
rleBS = map (\x -> (BS.head x, BS.length x)) . BS.group

{-- Combinations --}

combinations :: Int -> [a] -> [[a]]
combinations _ [] = []
combinations n as@(_ : xs)
  | n == 0 = [[]]
  | n == 1 = map pure as
  | n == l = pure as
  | n > l = []
  | otherwise = run (l - 1) (n - 1) as $ combinations (n - 1) xs
  where
    l = length as

    run :: Int -> Int -> [a] -> [[a]] -> [[a]]
    run m k ys cs
      | m == k = map (ys ++) cs
      | otherwise = case take (m - k + 1) ys of
          (q : qs) -> do
            let dc = product [(m - k + 1) .. (m - 1)] `div` product [1 .. (k - 1)]
            map (q :) cs ++ run (m - 1) k qs (drop dc cs)
          [] -> error "Invalid Case"

comb2 :: [a] -> [(a, a)]
comb2 = map f . combinations 2
  where
    f [a, b] = (a, b)
    f _ = error "assert"

{-- Main --}

calcPChild :: [(Integer, Int)] -> [(Integer, Int)] -> [Int]
calcPChild [] _ = [] 
calcPChild _ [] = [] 
calcPChild (x:xs) (y:ys)
  | fst x < fst y = calcPChild xs (y:ys)
  | fst x > fst y = calcPChild (x:xs) ys
  | otherwise = (snd x * snd y) : calcPChild xs ys

calcPMother :: Int -> Int -> Int
calcPMother xLen yLen = xLen * yLen

calcP :: [(Integer, Int)] -> [(Integer, Int)] -> Int -> Int -> Double
calcP xs ys xLen yLen = fromIntegral (sum $ calcPChild xs ys) / fromIntegral (calcPMother xLen yLen)

main :: IO ()
main = do 
  n <- getInt
  infos <- replicateM n getIntegers
  let ass = map tail infos
  let rass = map (rle . sort) ass
  let rass' = zip rass (map length ass) 
  let pairs = comb2 rass'
  let anss = map (\(p, q) -> calcP (fst p) (fst q) (snd p) (snd q)) pairs
  let ans = maximum anss
  print ans  
