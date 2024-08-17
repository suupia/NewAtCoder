import Control.Monad (replicateM)
import Data.Array

main :: IO ()
main = do
    n <- readLn
    a <- replicateM n $ replicateM n $ replicateM n readLn
    let s = accumArray (+) 0 ((0, 0, 0), (n, n, n)) $
              [((i+1, j+1, k+1), a !! i !! j !! k) | i <- [0..n-1], j <- [0..n-1], k <- [0..n-1]]
              ++ [((i+1, j+1, k+1), s!(i+1, j+1, k) + s!(i+1, j, k+1) + s!(i, j+1, k+1)
                                     - s!(i, j, k+1) - s!(i, j+1, k) - s!(i+1, j, k)
                                     + s!(i, j, k))
                 | i <- [0..n-1], j <- [0..n-1], k <- [0..n-1]]
    q <- readLn
    replicateM_ q $ do
        [lx, rx, ly, ry, lz, rz] <- map read . words <$> getLine
        let lx' = lx - 1
            ly' = ly - 1
            lz' = lz - 1
            result = s!(rx, ry, rz) - s!(lx', ry, rz) - s!(rx, ly', rz)
                     - s!(rx, ry, lz') + s!(lx', ly', rz)
                     + s!(lx', ry, lz') + s!(rx, ly', lz') - s!(lx', ly', lz')
        print result