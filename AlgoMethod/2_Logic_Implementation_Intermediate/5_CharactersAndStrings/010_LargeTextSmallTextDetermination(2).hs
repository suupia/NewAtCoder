import Data.Char (isUpper)
main :: IO ()
main = do
  s <- getLine
  putStrLn $ if any isUpper s then "Yes" else "No"
