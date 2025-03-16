import Control.Monad
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as MV
import qualified Data.Vector.Algorithms.Search as VAS
import qualified Data.Map.Strict as M

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine


lowerBound :: (PrimMonad m, Ord a) => a -> V.Vector a -> m Int
lowerBound x vec = do
  mvec <- V.thaw vec
  VAS.binarySearch mvec x

getId :: V.Vector Int -> V.Vector Int -> (Int, Int) -> IO (Int, Int)
getId as bs (p, q) = do
  x <- lowerBound p as
  y <- lowerBound q bs
  return (x, y)

main :: IO ()
main = do
  [w, h] <- getInts
  [n] <- getInts 
  pqs <- replicateM n $ do
    [p, q] <- getInts
    pure (p, q)
  
  [a] <- getInts
  as <- V.fromList . (++ [w]) <$> getInts  -- a_{A+1} = W を追加
  [b] <- getInts
  bs <- V.fromList . (++ [h]) <$> getInts  -- b_{B+1} = H を追加
 
  ids <- mapM (getId as bs) pqs

  let pieceMap = M.fromListWith (+) [(id, 1) | id <- ids]
  let numPiecesWithStrawberries = M.size pieceMap
  let minStrawberries = if numPiecesWithStrawberries < (V.length as * V.length bs)
                        then 0
                        else minimum (M.elems pieceMap)
  let maxStrawberries = maximum (M.elems pieceMap)

  putStrLn $ unwords . map show $ [minStrawberries, maxStrawberries]

-- TLEする
-- https://atcoder.jp/contests/abc304/submissions/63894035
