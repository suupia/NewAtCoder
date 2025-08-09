
{-# LANGUAGE CPP #-}
import           Control.Monad
import           Control.Monad.State
import           Data.Array.Unboxed
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Debug.Trace           (traceShow)
import Data.HashMap.Strict qualified as HM

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  [n] <- getInts
  pabs <- replicateM n $ do
    [p, a, b] <- getInts
    return [p, a, b]
  [q] <- getInts
  xs <- replicateM q $ do
    [x] <- getIntegers
    return x

  let pArr = listArray (1, n) (map (\[p, a, b] -> fromIntegral p) pabs) :: Array Int Integer
      aArr = listArray (1, n) (map (\[p, a, b] -> fromIntegral a) pabs) :: Array Int Integer
      bArr = listArray (1, n) (map (\[p, a, b] -> fromIntegral b) pabs) :: Array Int Integer
  let f :: Int -> Integer -> State (HM.HashMap (Int, Integer) Integer) Integer 
      f i t 
        | i > n = return t
        | otherwise = do
            memo <- gets (HM.lookup (i, t))
            case memo of
              Just x -> return x
              Nothing -> do
                -- let !_ = dbg ("i", i, "t", t, "pArr", pArr ! i, "aArr", aArr ! i, "bArr", bArr ! i)
                pos <- f (i + 1) (t + aArr ! i)
                neg <- f (i + 1) (max (t - bArr ! i) 0)
                let ans = if pArr ! i >= t then pos else neg
                modify (HM.insert (i, t) ans)
                return ans

--  -- naive
--  foldM_
--    ( \_ x -> do
--       let ans = f 1 x
--       print ans
--    )
--    () 
--    xs
--
  -- memo
  foldM_
    ( \_ x -> do
       let (ans, _) = runState (f 1 x) HM.empty
       print ans
       return ()
    )
    ()
    xs

