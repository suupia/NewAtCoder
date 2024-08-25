import Data.List (foldl')
import Control.Concurrent (Chan)
import Data.ByteString (count)

-- 通常の再帰関数を使った場合
-- countWin [] = 0
-- countWin (s:ss) 
--     | s == 'o' = 1 + countWin ss
--     | otherwise = countWin ss

-- foldl'を使った場合
countWin = foldl' (\acc s -> if s == 'o' then acc + 1 else acc) 0

-- この書き方はできない。理由は->のあとは式でなくて値がくるからだと思う。
-- countWin' :: [Char] -> Int
-- countWin' = foldl' (\acc s -> 
--     | s == 'o' = acc + 1
--     | otherwise = acc
--     ) 0

-- case of を使うと似たようなことが実現できる
countWin'' :: [Char] -> Int
countWin'' = foldl' (\acc s -> 
    case s of
        'o' -> acc + 1
        _ -> acc
    ) 0

-- 頑張ってガードを使うとこうなる
countWin''' :: [Char] -> Int
countWin''' = foldl' inc 0
    where
        inc acc s
            | s == 'o' = acc + 1
            | otherwise = acc

main :: IO ()
main = do
    s <- getLine
    print $ countWin s
