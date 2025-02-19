import Data.ByteString.Char8 qualified as BS
import Data.Maybe

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

{-- Main --}

main :: IO ()
main = do
  n <- getInt
  s <- getLine
  let ans = and . zipWith (/=) s $ tail s 
  putStrLn $ if ans then "Yes" else "No"

