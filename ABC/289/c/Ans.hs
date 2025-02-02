import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Data.Set qualified as Set

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do 
  [n, m] <- getInts
  infos <- replicateM m $ do
    c <- getInt
    as <- getInts
    return (c, as)
  print $ length $ filter ((== n) . length . Set.toList . Set.fromList) $ map concat $ subsequences $ map snd infos

