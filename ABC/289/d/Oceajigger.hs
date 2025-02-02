
import Data.Array.IArray
import Data.Array.Unboxed (UArray)
import qualified Data.ByteString.Char8 as BS
import Data.Char (isSpace)
import Data.List
import qualified Data.Vector.Unboxed as VU

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  _ <- readLn @Int
  as <- getInts
  _ <- readLn @Int
  bs <- getInts
  x <- readLn @Int

  let validSteps = accumArray @UArray (&&) True (1, x) $ map (,False) bs

  -- pull DP 
  let dp :: VU.Vector Bool
      dp = VU.constructN (x + 1) f
        where
          f vec
            | VU.null vec = True
            | otherwise = do
              let i = VU.length vec
              (validSteps ! i) && or [vec VU.! (i - a) | a <- as, i - a >= 0]

  putStrLn $ if dp VU.! x then "Yes" else "No"


