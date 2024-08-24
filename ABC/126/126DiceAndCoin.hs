import Control.Monad

main = do
    [n,k] <- map read . words <$> getLine
    print $ result n k

log2K k = logBase 2 k

calcHeadNum i k = if i < k
                  then floor ( log2K k- logBase 2 i) +1
                  else 0

calcCoinProp num = 0.5 ^ num

tmpProp k i =  calcCoinProp $ calcHeadNum i k

tmpIntegral k i  = 1 / i * ( tmpProp k i)


result n k = (foldr (+) 0 propList) / n
                where propList = map (tmpProp k) [1..n]
