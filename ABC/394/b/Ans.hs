import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.List
import Data.Maybe

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

main :: IO ()
main = do
  n <- getInt
  ss <- replicateM n getLine
  putStrLn $ foldl' (++) "" (sortOn length ss)
