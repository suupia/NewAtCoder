import Control.Monad

main = do
    s <- read <$> getLine

    --s <- map read . words <$> getLine
    print $ result (checkYYMM s) (checkMMYY s)

data OutPut = AMBIGUOUS | YYMM | MMYY | NA deriving (Show)

result yymm mmyy | yymm == True && mmyy == True = AMBIGUOUS
                 | yymm == True && mmyy == False = YYMM
                 | yymm == False && mmyy == True = MMYY
                 | otherwise = NA

checkYYMM s = if 1 <= m && m <= 12
                      then True
                      else False  
                        where m = s `mod` 100

checkMMYY s = if 1 <= m && m <= 12
                      then True
                      else False  
                        where m = (s - (s `mod` 100)) `div` 100
