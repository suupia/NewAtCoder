import qualified Data.Vector.Unboxed as V
import qualified Data.Vector.Unboxed.Mutable as VM
import Control.Monad.ST
import Data.List (intersperse)

-- 文字列を前処理して、各文字の間に区切り文字を挿入
preprocess :: String -> V.Vector Char
preprocess s = V.fromList $ '#' : intersperse '#' s ++ "#"

-- Manacherアルゴリズムを用いて各中心からの回文半径を計算
manacher :: V.Vector Char -> V.Vector Int
manacher t = runST $ do
    let n = V.length t
    v <- VM.replicate n 0
    let go i c r
            | i >= n = V.freeze v
            | otherwise = do
                let mirr = 2 * c - i
                ri <- if i < r then min (r - i) <$> VM.read v mirr else return 0
                let expand j
                        | i - j - 1 >= 0, i + j + 1 < n
                        , t V.! (i - j - 1) == t V.! (i + j + 1) = expand (j + 1)
                        | otherwise = j
                let newRi = expand ri
                VM.write v i newRi
                if i + newRi > r
                    then go (i + 1) i (i + newRi)
                    else go (i + 1) c r
    go 0 0 0

-- 文字列Sのsuffixが回文かどうかを判定
isPalindromeSuffix :: V.Vector Int -> Int -> Int -> Bool
isPalindromeSuffix radius sLen i =
    let center = (i + sLen - 1) + 1  -- 前処理後の文字列でのインデックス
        r = radius V.! center
    in r >= sLen - i

-- 最短の回文を生成する関数
solve :: String -> String
solve s =
    let t = preprocess s
        radius = manacher t
        sLen = length s
        sp = head [i | i <- [0..sLen - 1], isPalindromeSuffix radius sLen i]
        rev = reverse (take sp s)
    in s ++ rev

-- メイン関数
main :: IO ()
main = do
    s <- getLine
    putStrLn $ solve s
