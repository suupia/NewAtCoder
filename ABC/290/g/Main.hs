{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Maybe
import Data.Ratio

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInteger :: IO Integer
getInteger = fst . fromJust . BS.readInteger <$> BS.getLine

data Tree a = Tree a (Tree a) (Tree a)

findTree :: Tree b -> Integer -> b
findTree tree ix = f (bits $ ix + 1) tree
  where
    f []     (Tree v _ _) = v
    f (0:bs) (Tree _ l _) = f bs l
    f (_:bs) (Tree _ _ r) = f bs r

    bits = tail . reverse . map (`mod`2). takeWhile (>0) . iterate (`div`2)

genTree :: (Integer -> b) -> Tree b
genTree f = gen 0 where
  gen ix = Tree (f ix) (gen $ ix*2+1) (gen $ ix*2+2)

memofix :: ((Integer -> b) -> (Integer -> b)) -> (Integer -> b)
memofix f = memof where
  memof = f $ findTree tbl
  tbl = genTree memof

expectedValue :: Integer -> Ratio Integer -> Ratio Integer -> Ratio Integer
expectedValue 1 _ _ = 1
expectedValue n p q = fromIntegral n * p ^ n +  sum [(fromIntegral k + expectedValue (n - 1) p q) * p ^ (k - 1) * q| k <- [1..n]] 

memoExpectedValue :: Integer -> Ratio Integer -> Ratio Integer -> Ratio Integer
memoExpectedValue = memofix $ \f n p q -> case n of
  1 -> 1
  n -> fromIntegral n * p ^ n 
       + sum [ (fromIntegral k + f (n - 1) p q) * p ^ (k - 1) * q | k <- [1..n]]

main :: IO ()
main = do
  n <- getInteger
  let result = memoExpectedValue n (99 % 100) (1 % 100)
  print (fromIntegral (numerator result) / fromIntegral (denominator result) :: Double)
