import Data.Char

main :: IO ()
main = do
    s <- getLine
    let digits = map digitToInt s
    let flag = f digits (head digits - 1)
          where f [] _ = True
                f (x:xs) pre = (pre + 1 == x) && f xs x
    let ans = if flag then "dangerous" else "safe"
    putStrLn ans