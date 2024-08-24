
import Control.Monad

main = do
    n <- getLine
    list <- map read . words <$> getLine
    print $ blackboradGCD list


--リストの左から数えた2つずつにgcdを適用
applyPairInListl f [] = []
applyPairInListl f (x:[]) = [x]
applyPairInListl f (x:y:xs) = f x y ++ applyPairInListl f xs


applyPairInListInfinity f list | isFixedFromLeft && isFixedFromRight =list
                               | not isFixedFromLeft = applyPairInListInfinity f (applyPairInListl f list)
                               | not isFixedFromRight = applyPairInListInfinity f (reverse( applyPairInListl f (reverse list)))
                               | otherwise = list
                                  where isFixedFromLeft = list == applyPairInListl f list
                                        isFixedFromRight = list == reverse( applyPairInListl f (reverse list))

-- myGCD 1 b = [1,b]
-- myGCD a 1 = [a,1]
-- myGCD a b = [gcd a b]

myGCD2 a b | gcd a b /= 1 =[gcd a b]
           | otherwise = [a, b]

-- blackboradGCD list | length ansList == 3 = threeGCD $ take 3 ansList
--                    | length ansList == 2 = twoGCD $ take 2 ansList
--                    | otherwise  = 10
--                         where ansList =  applyPairInListInfinity myGCD2 list


--3つの数から１つ変更してgcdを計算
threeGCD (x:y:z:xs) = gcd x z

twoGCD (x:y:[]) = min x y
twoGCD (x:y:xs) = gcd x y


--blackboradGCD2 list =

allGCD list a = myFoldr gcd a list

afterGCD applyedList planeList = map (allGCD planeList) applyedList

countRelativelyPrime  applyedList  a = length $ filter isRelativelyPrime applyedList
                                     where isRelativelyPrime b = gcd a b == 1

numOfRelativePrimeIsOne applyedList a = countRelativelyPrime applyedList a == 1

myFoldr f init [] = init
myFoldr f init (x:xs) = if gcd init x /=1
                        then f x (myFoldr f init xs)
                        else myFoldr f init xs

applyedList2  applyedList planeList = filter (numOfRelativePrimeIsOne planeList) applyedList

finalList applyedList2  planeList= map (allGCD planeList)  applyedList2

result applyedList2  planeList= maximum $ finalList applyedList2 planeList

transform1 list = applyPairInListInfinity myGCD2 list

transform2  tmpList list = filter (numOfRelativePrimeIsOne list) tmpList

blackboradGCD  list= maximum $ finalList tmpList2 list
                        where tmpList = transform1 list
                              tmpList2 = transform2 tmpList list
