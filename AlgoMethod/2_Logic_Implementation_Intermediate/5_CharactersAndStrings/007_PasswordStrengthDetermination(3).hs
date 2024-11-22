import Data.Char

main :: IO ()
main = do
    s <- getLine
    let same xs = all (== head xs) xs
    putStrLn $ if same s then "dangerous" else "safe"