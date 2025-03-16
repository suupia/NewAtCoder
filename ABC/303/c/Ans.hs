import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import qualified Data.Set as Set

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getDirection :: Char -> (Int, Int)
getDirection c 
  | c == 'U' = (0, 1)
  | c == 'D' = (0, -1)
  | c == 'L' = (-1, 0)
  | c == 'R' = (1, 0)
  | otherwise = error "Invalid direction character"

main :: IO ()
main = do
  [n, m, h, k] <- getInts
  ss <- getLine
  infos <- replicateM m $ do
    [a, b] <- getInts
    return (a, b)
  
  let itemSet = Set.fromList infos
  
  let finalState = foldl' step (Just ((0,0), h, itemSet)) ss
      step Nothing _ = Nothing
      step (Just ((x, y), hp, st)) dirChar =
        let (dx, dy) = getDirection dirChar
            nx = x + dx
            ny = y + dy
            hp' = hp - 1
        in
          if hp' < 0 then
            Nothing
          else
            if (nx, ny) `Set.member` st && hp' < k
               then Just ((nx, ny), k, Set.delete (nx, ny) st)
               else Just ((nx, ny), hp', st)
  
  putStrLn $ if isJust finalState then "Yes" else "No"
