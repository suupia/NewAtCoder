{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = unfoldr (BS.readInteger . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

calcX :: Integer -> Integer -> [Integer]
calcX d y = [floor x', ceiling x', floor x' - 1, ceiling x' + 1]
  where
    x' = sqrt . fromIntegral $ (d - y * y)

main :: IO ()
main = do
  [d] <- getIntegers
  let sqrtY = floor . sqrt . fromIntegral $ d
  let ans = minimum [ abs (x * x + y * y - d) | y <- [0 .. sqrtY], y*y <= d, x <- calcX d y ]
  -- let !_ = dbg [(abs (x * x + y * y - d), x, y) | y <- [0 .. sqrtY], y*y <= d, x <- calcX d y ]
  print ans
