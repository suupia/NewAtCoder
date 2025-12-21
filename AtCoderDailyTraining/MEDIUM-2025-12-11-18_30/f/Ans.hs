import Control.Monad
import Data.List
import Data.Set (Set)
import qualified Data.Set as Set

-- 頂点ペア(u, v)を、常に小さい方が先に来るように正規化する
mkEdge :: Int -> Int -> (Int, Int)
mkEdge u v = if u < v then (u, v) else (v, u)

-- リストから隣接する要素のペア（サイクル状）を生成する
toCycleEdges :: [Int] -> [(Int, Int)]
toCycleEdges [] = []
toCycleEdges xs = zipWith mkEdge xs (tail (cycle xs))

main :: IO ()
main = do
    [n, m] <- map read . words <$> getLine
    inputEdges <- replicateM m $ do
        [u, v] <- map read . words <$> getLine
        return $ mkEdge u v
    
    let initialEdgeSet = Set.fromList inputEdges
    let vertices = [1..n]
    
    -- すべての頂点の順列を生成
    let allPerms = permutations vertices
    
    -- 2つのグラフ間の操作回数を計算する関数
    let calcCost targetEdges =
            let targetSet = Set.fromList targetEdges
                toAdd = Set.difference targetSet initialEdgeSet
                toDel = Set.difference initialEdgeSet targetSet
            in Set.size toAdd + Set.size toDel

    -- 全パターンのコストを計算
    let results = do
            p <- allPerms
            
            -- パターン1: 頂点すべてを一つのサイクルにする
            let cost1 = calcCost (toCycleEdges p)
            
            -- パターン2: 2つのサイクルに分割する (d = 1つ目のサイクルの頂点数)
            -- サイクルは最低3頂点必要なので 3 <= d <= n-3
            let costs2 = [ calcCost (toCycleEdges (take d p) ++ toCycleEdges (drop d p))
                         | d <- [3..n-3] ]
            
            return $ minimum (cost1 : (if null costs2 then [100] else costs2))

    print $ minimum results
