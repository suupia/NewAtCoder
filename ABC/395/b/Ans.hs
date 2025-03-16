import           Control.Monad
import           Data.Array.IArray
import           Data.Array.Unboxed    (UArray)
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n] <- getInts
  let grid = listArray @UArray ((1, 1), (n, n)) (repeat '.')
  let ans =
        foldl'
          ( \accGrid i ->
              let j = n + 1 - i
               in if i > j
                    then accGrid
                    else
                      if odd i
                        then accGrid // [((x, y), '#') | x <- [1 .. n], y <- [1 .. n], i <= x && x <= j && i <= y && y <= j]
                        else accGrid // [((x, y), '.') | x <- [1 .. n], y <- [1 .. n], i <= x && x <= j && i <= y && y <= j]
          )
          grid
          [1 .. n]
  forM_ [1 .. n] $ \i -> do
    putStrLn $ map (\j -> ans ! (i, j)) [1 .. n]
