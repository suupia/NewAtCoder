import Data.Graph.Sparse
import Data.Buffer

-- | グリッドをグラフに変換
gridToGraph :: UArray (Int, Int) Char -> SparseGraph ()
gridToGraph grid = buildSparseGraph (h * w) edges
  where
    ((1, 1), (h, w)) = bounds grid
    toVertex (i, j) = (i - 1) * w + (j - 1) -- 0-based vertex ID
    edges =
      [ (toVertex (y, x), toVertex (ny, nx))
      | y <- [1 .. h],
        x <- [1 .. w],
        (ny, nx) <- gridNeighbors grid (y, x)
      ]

main :: IO ()
main = do
  [h, w, d] <- getInts
  grid <- getCharGrid ((1, 1), (h, w))

  let graph = gridToGraph grid
      startPoss = [toVertex (i, j) | i <- [1 .. h], j <- [1 .. w], grid ! (i, j) == 'H']
      dist = U.minimum <$> mapM (`bfsSG` graph) startPoss
      ans = U.length $ U.filter (<= d) dist

  let !_ = dbg ans
  print ans
