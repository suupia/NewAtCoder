import Data.List qualified as List

rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . List.group

solve :: [(Char, Int)] -> [(Char, Int)]
solve [] = [] 
solve [(c, i)] = [(c, i)]
solve ((c, i):(d, j):xs) = if c == 'W' && d == 'A' then ('A', 1) : ('C', i) : ('A', j - 1) : solve xs else (c, i) : solve ((d, j):xs)
 
main :: IO ()
main = do
  s <- getLine
  putStrLn . concatMap (\(c, i) -> replicate i c) . solve . rle $ s
