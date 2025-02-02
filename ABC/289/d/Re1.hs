import Control.Monad (forM_, when, unless)
import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import qualified Data.IntSet as S

main :: IO ()
main = do
    n <- readLn :: IO Int
    a <- map read . words <$> getLine
    m <- readLn :: IO Int
    b <- map read . words <$> getLine
    x <- readLn
    let forbidden = S.fromList b
    let result = runST $ do
          dp <- newArray (0, x) False :: ST s (STUArray s Int Bool)
          writeArray dp 0 True
          forM_ [0..x] $ \i -> do
              if S.member i forbidden
                  then return ()
                  else do
                      reachable <- readArray dp i
                      when reachable $ do
                          forM_ a $ \step -> do
                              let next = i + step
                              when (next <= x) $ do
                                  unless (S.member next forbidden) $ do
                                      current <- readArray dp next
                                      unless current $ writeArray dp next True
          readArray dp x
    putStrLn $ if result then "Yes" else "No"
