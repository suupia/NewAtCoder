import Data.Array
import Data.Array.IO
import Data.Array.MArray
import Data.Array.ST
import Control.Monad
import Control.Monad.ST
import Data.List
import Data.Maybe

-- 二項係数 nC2
nc2 :: Int -> Int
nc2 x = x * (x - 1) `div` 2

-- BFS による二部グラフ判定
bfsColor :: Int -> Array Int [Int] -> STUArray s Int Int -> ST s (Bool, Int, Int)
bfsColor start graph colors = do
    let n = snd (bounds graph)
    queue <- newArray (0, n) (-1) :: ST s (STUArray s Int Int)
    writeArray queue 0 start
    writeArray colors start 0
    let loop qh qt black white = do
            if qh == qt
                then return (True, black, white)
                else do
                    current <- readArray queue qh
                    let neighbors = graph ! current
                    foldM (\(ok, b, w) v -> do
                        if not ok
                            then return (False, b, w)
                            else do
                                color <- readArray colors v
                                if color == -1
                                    then do
                                        let newColor = 1 - b
                                        writeArray colors v newColor
                                        writeArray queue qt v
                                        if newColor == 0
                                            then return (ok, b + 1, w)
                                            else return (ok, b, w + 1)
                                    else if color == b
                                        then return (False, b, w)
                                        else return (ok, b, w)
                        ) (True, black, white) neighbors
            loop qh (qt + 1) black white
    loop 0 1 1 0

main :: IO ()
main = do
    -- 入力の読み込み
    [n, m] <- map read . words <$> getLine
    edges <- replicateM m $ do
        [a, b] <- map read . words <$> getLine
        return (a - 1, b - 1)

    -- グラフの構築
    let bounds = (0, n - 1)
        graph = accumArray (flip (:)) [] bounds edges

    -- 二部グラフ判定用の配列を作成
    let result = runST $ do
            colors <- newArray bounds (-1) :: ST s (STUArray s Int Int)
            let process [] ans = return ans
                process (i:is) acc = do
                    color <- readArray colors i
                    if color /= -1
                        then process is acc
                        else do
                            (isBipartite, black, white) <- bfsColor i graph colors
                            if not isBipartite
                                then return Nothing
                                else process is (Just (acc + nc2 black + nc2 white))
            process [0..n-1] (Just 0)
    case result of
        Nothing -> print 0
        Just sameColorPairs -> print $ nc2 n - m - sameColorPairs
