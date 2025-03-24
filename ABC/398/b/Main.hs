{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

isFullHouse :: [Int] -> Bool
isFullHouse as =
   let rles = rle as
    in length rles == 2 && ((snd (rles !! 0) == 2 && snd (rles !! 1) == 3) || (snd (rles !! 0) == 3 && snd (rles !! 1) == 2))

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


main :: IO ()
main = do
  as <- sort <$> getInts
  let fives = combinations 5 as
  let ans = if any isFullHouse fives then "Yes" else "No"
  -- let rles = rle as
  -- let lengthFlag = length rles == 2
  -- let countFlag = (snd (rles !! 0) == 2 && snd (rles !! 1) == 3) || (snd (rles !! 0) == 3 && snd (rles !! 1) == 2)
  putStrLn ans
