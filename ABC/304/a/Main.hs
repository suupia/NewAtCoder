import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n] <- getInts
  infos <- replicateM n $ do
    [s, a] <- words <$> getLine
    pure (s, read a :: Int)
  let mostJuniorIndex = head $ map fst $ sortBy (\(_, (_, a)) (_, (_, b)) -> compare a b) (zip [1::Int ..] infos)
  let ans = take n $ drop (mostJuniorIndex - 1) (cycle infos) 
  mapM_ (\(s, _) -> putStrLn s) ans
