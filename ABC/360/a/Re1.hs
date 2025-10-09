import Data.ByteString.Char8 qualified as BS
import Data.Maybe

main :: IO ()
main = do
  s <- BS.getLine
  let posR = fromMaybe (-1) ('R' `BS.elemIndex` s)
      posM = fromMaybe (-1) ('M' `BS.elemIndex` s)
  putStrLn $ if posR < posM then "Yes" else "No"

