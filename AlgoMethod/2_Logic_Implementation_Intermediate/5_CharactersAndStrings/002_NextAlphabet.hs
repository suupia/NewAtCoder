import Data.Char

main :: IO ()
main = mapM_ (\n -> putStrLn $ show n ++ " " ++ [chr n]) [97..122]