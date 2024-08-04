import Control.Monad

main = do
    [hight, width] <- map read . words <$> getLine
    [h, w] <- -langVersion:10-langVersion:10map read . words <$> getLine

    print $ result hight width h w


result :: Int -> Int -> Int -> Int -> Int
result hight width h w = (hight * width) - (hight * w) - (width * h) + (h * w)
