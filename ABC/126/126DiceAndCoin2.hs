import Control.Monad

main = do
    [n,k] <- map read . words <$> getLine
    print $ result n k

overProp prop  val ceiling  = if val >=ceiling
                         then prop
                         else overProp (prop /2) (val *2) ceiling

result n k =sum [overProp 1 i k | i <- [1..n]]/ n
