import Control.Monad (replicateM)
import Data.List (sort)

-- dfs :: 残り回数 -> 文字列集合 -> 現在の文字列 -> [結果文字列]
dfs :: Int -> [String] -> String -> [String]
dfs 0 _ crr = [crr]
dfs count s crr = concatMap (\str -> dfs (count - 1) s (crr ++ str)) s

main :: IO ()
main = do
    [n, k, x] <- map read . words <$> getLine
    s <- replicateM n getLine
    let ans = sort (dfs k s "")
    putStrLn $ ans !! (x - 1)
