import Text.Read (readMaybe)

main = do
    n <- getLine
    -- nをIntに変換できる場合は変換する
    let n' = readMaybe n :: Maybe Int 
    -- grade n'がNothingの場合は"invalid"を出力する。そうでない時は、grade n'を出力する
    putStrLn $ maybe "invalid" grade n'

grade :: Int -> String
grade n
    | n == 100  = "S"
    | 90 <= n   = "A"
    | 80 <= n   = "B"
    | 70 <= n   = "C"
    | 60 <= n   = "D"
    | 50 <= n   = "E"
    | otherwise = "F"