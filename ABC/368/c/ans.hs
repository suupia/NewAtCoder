import Control.Monad (forM_)
import Data.List (foldl')

battle total hp = total + q * 3 + lastBattle remainHp total
    where
        (q, remainHp) = hp `divMod` 5

lastBattle hp total
    | hp <= 0 = 0
    | (total + 1) `mod` 3 == 0 = 1 + lastBattle (hp - 3) (total + 1)
    | otherwise = 1 + lastBattle (hp - 1) (total + 1)

main :: IO ()
main = do
    n <- readLn :: IO Integer
    hs <- map read . words <$> getLine
    let t = foldl' battle 0 hs
    print t