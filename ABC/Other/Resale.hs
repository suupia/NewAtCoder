import Control.Monad

main = do
    n <- getLine
    vs <- map read . words <$> getLine
    cs <- map read . words <$> getLine
    print $ sumBenefit $ benefitablePair vs cs

benefitablePair vs cs = filter benefitable( zip vs cs )
    where benefitable pair = if fst pair > snd pair
                             then True
                             else False

sumBenefit pairList = sum list
    where list = map (\a -> fst a - snd a) pairList
