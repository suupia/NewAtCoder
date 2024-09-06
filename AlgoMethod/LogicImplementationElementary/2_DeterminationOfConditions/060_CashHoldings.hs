-- import Control.Monad
-- process [] [] current day = current
-- process (c:cs) (a:as) current day 
--     | c == 1 = process cs as (current + a) (day + 1)
--     | c == 2 = if current - a < 0 
--                     then day 
--                     else process cs as (current - a) (day + 1)

-- main = do
--     [n, k] <- map read . words <$> getLine :: IO [Int]
--     pairs <- replicateM k $ do
--         [c, a] <- map read . words <$> getLine
--         return (c, a)
--     let cs = map fst pairs
--     let as = map snd pairs
--     print $ process cs as n 0

import Control.Monad

-- タプル (current, day) を更新する関数
processFold (current, day, isContinue) (c, a)
    | not isContinue = (current, day, False)
    | c == 1    = (current + a, day + 1, True)
    | c == 2    = if current - a < 0 
                     then (current, day, False)
                     else (current - a, day + 1, True)
    | otherwise = (current, day, False)

main :: IO ()
main = do
    [n, k] <- map read . words <$> getLine :: IO [Int]
    pairs <- replicateM k $ do
        [c, a] <- map read . words <$> getLine
        return (c, a)
    
    -- foldlでリストを畳み込み、最終結果を得る
    let (finalMoney, finalDay, _) = foldl processFold (n, 0, True) pairs
    
    -- 結果を出力
    print $ if finalDay == k then finalMoney else finalDay