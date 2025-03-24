import           Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import qualified Data.Map.Strict       as M
import           Data.Ord

getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main = do
  as <- getInts
  let bs = sortBy (comparing Data.Ord.Down) (M.elems $ M.fromListWith (+) (map (,1) as)) :: [Int]
  putStrLn $ if length bs == 1 then "No" else if (head bs >= 3) && (bs !! 1 >= 2) then "Yes" else "No"
