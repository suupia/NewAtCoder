import Data.Char
import Data.List

main :: IO ()
main = do
    s <- getLine
    let digits = map digitToInt s
    let continuousUp xs = all (\(a, b) -> a + 1 == b) $ zip xs (tail xs)
    let continuousDown xs = all (\(a, b) -> a - 1 == b) $ zip xs (tail xs)
    let same xs = length (group xs) == 1
    let isDangerous = continuousUp digits || continuousDown digits || same digits
    let ans = if isDangerous then "dangerous" else "safe"
    putStrLn ans