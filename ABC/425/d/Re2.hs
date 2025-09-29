import           Control.Monad
import           Data.Array.Base
import           Data.Array.ST
import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as M
import           Data.Maybe

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

main :: IO ()
main = do
  [h, w] <- getInts
  s <- replicateM h getLine
  let charGrid = listArray @UArray ((1, 1), (h, w)) $ concat s
  let blacks = [(x, y) | x <- [1 .. h], y <- [1 .. w], charGrid ! (x, y) == '#']
  let initGrid = runSTUArray $ do
        mgrid <- newArray ((1, 1), (h, w)) (False :: Bool)
        forM_ blacks $ \(x, y) -> do
          writeArray mgrid (x, y) (True :: Bool)
        return mgrid
  print $ f blacks initGrid h w (length blacks)

f :: [(Int, Int)] -> UArray (Int, Int) Bool -> Int -> Int -> Int -> Int
f bs grid h w bCnt 
  | M.size bCntMap == 0 = bCnt 
  | otherwise = f nextBs nextGrid h w (bCnt + length nextBs)
  where
    bCntMap = M.fromListWith (+) [((x0, y0), 1) | (x, y) <- bs, (x0, y0) <- [(x - 1, y), (x, y - 1), (x + 1, y), (x, y + 1)], x0 >= 1, x0 <= h, y0 >= 1, y0 <= w, not $ grid ! (x0, y0)]
    nextBs = map fst $ filter (\(_, cnt) -> cnt == 1) $ M.toList bCntMap
    nextGrid = runSTUArray $ do
      mgrid <- unsafeThaw grid
      forM_ (M.keys bCntMap) $ \x ->
        writeArray mgrid x (True :: Bool)
      return mgrid
