{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)
import Control.Monad.RWS (MonadWriter(tell))

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- ModInt --}

modulus :: Int
-- modulus = 1000000007
modulus = 998244353

addMod :: Int -> Int -> Int
addMod x y = (x + y) `mod` modulus
{-# INLINE addMod #-}

subMod :: Int -> Int -> Int
subMod x y = (x - y) `mod` modulus
{-# INLINE subMod #-}

mulMod :: Int -> Int -> Int
mulMod x y = (x * y) `mod` modulus
{-# INLINE mulMod #-}

sumMod :: [Int] -> Int
sumMod = foldl' addMod 0
{-# INLINE sumMod #-}

newtype ModInt = ModInt Int deriving (Eq, Show, Read)

instance Num ModInt where
  ModInt x + ModInt y = ModInt (addMod x y)
  ModInt x - ModInt y = ModInt (subMod x y)
  ModInt x * ModInt y = ModInt (mulMod x y)
  fromInteger n = ModInt (fromInteger (n `mod` fromIntegral @Int modulus))
  abs = undefined
  signum = undefined

toModInt :: Int -> ModInt
toModInt a = ModInt (a `mod` modulus)

-- O(log(min a b)) for extendedEuclid
-- This function computes the GCD of two integers a and b along with coefficients s and t
-- such that gcd(a, b) = a * s + b * t.
-- Returns: (gcd(a, b), s, t)
-- Example: extendedEuclid 30 20 -> (10, 1, -1) (GCD is 10, with coefficients 1 and -1)
extendedEuclid :: Int -> Int -> (Int, Int, Int)
extendedEuclid = fn 1 0 0 1
  where
    fn s t s' t' a b
      | b == 0 = (a, s, t)
      | otherwise =
          let (q, r) = a `divMod` b
           in fn s' t' (s - q * s') (t - q * t') b r

-- O(log modulus) for invMod
-- Example: invMod 3 -> 332748118 (for modulus = 998244353)
invMod :: Int -> Int
invMod a = case extendedEuclid a modulus of
  (1, inverseCoeff, _) -> inverseCoeff `mod` modulus
  (-1, inverseCoeff, _) -> (-inverseCoeff) `mod` modulus
  _ -> error $ show a ++ " has no inverse modulo " ++ show @Int modulus

-- O(log modulus) for invModInt
-- Example: invModInt (ModInt 3) -> ModInt 332748118 (for modulus = 998244353)
invModInt :: ModInt -> ModInt
invModInt (ModInt a) = ModInt (invMod a)

-- O(r) for ncrModInt (depends on r, the number of terms in the product)
-- Example: ncrModInt 5 3 -> ModInt 10 (for modulus = 998244353)
-- Explanation: 5C3 = 10, and 10 < modulus, so no modulo reduction is required here.
ncrModInt :: Int -> Int -> ModInt
ncrModInt n r = numerator * invModInt denominator
  where
    numerator = product $ map ModInt (take r [n, n - 1 ..])
    denominator = product $ map ModInt (take r [r, r - 1 ..])

-- Test suite for ModInt
modIntTest :: IO ()
modIntTest = do
  -- Test modulus
  assert (modulus == 998244353) $ return ()

  -- Test basic operations
  assert (addMod 1 1 == 2) $ return ()
  assert (subMod 2 1 == 1) $ return ()
  assert (mulMod 3 3 == 9) $ return ()

  -- Test sumMod
  assert (sumMod [1, 2, 3] == 6) $ return ()

  -- Test ModInt arithmetic
  let x = toModInt 10
      y = toModInt 20
  assert (x + y == toModInt 30) $ return ()
  assert (x * y == toModInt 200) $ return ()
  assert (y - x == toModInt 10) $ return ()

  -- Test modular inverse
  assert (invMod 3 == 332748118) $ return ()
  assert (invModInt (toModInt 3) == toModInt 332748118) $ return ()

  -- Test combinations
  assert (ncrModInt 5 3 == toModInt 10) $ return ()
  assert (ncrModInt 10 2 == toModInt 45) $ return ()
  assert (ncrModInt 0 0 == toModInt 1) $ return ()

  -- Edge cases
  assert (extendedEuclid 30 20 == (10, 1, -1)) $ return ()
  assert (extendedEuclid 3 7 == (1, -2, 1)) $ return ()
  assert (invMod 1 == 1) $ return ()
  assert (invModInt (toModInt 1) == toModInt 1) $ return ()
  assert (ncrModInt 1000 0 == toModInt 1) $ return ()

  return ()

main :: IO ()
main = do 
  abcdef <- getInts
  let [a, b, c, d, e, f] = map toModInt abcdef
  let ModInt ans = a * b * c - d * e * f
  print ans