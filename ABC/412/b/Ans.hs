import Data.Char (isUpper)

isValid :: String -> String -> Bool
isValid s t = all (`elem` t)
            [ prev | (prev, cur) <- zip s (tail s), isUpper cur ]

main :: IO ()
main = do
  s <- getLine
  t <- getLine
  putStrLn $ if isValid s t then "Yes" else "No"
