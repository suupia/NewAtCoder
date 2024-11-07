import Data.Char

main :: IO ()
main = do
    s <- getLine
    let isValid = length s == 4 && all isDigit s
    putStrLn $ if isValid then "valid" else "invalid"