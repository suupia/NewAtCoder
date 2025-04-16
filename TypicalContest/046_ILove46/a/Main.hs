import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

sub :: Int -> [Int] -> [(Int, Int)]
sub m = rle . sort . map (`mod` m) 

main :: IO ()
main = do
  [n] <- getInts
  let m = 46
  as <- fmap (sub m) getInts
  bs <- fmap (sub m) getInts
  cs <- fmap (sub m) getInts
  print $ sum [snd a * snd b * snd c | a <- as, b <- bs, c <- cs, (fst a + fst b + fst c) `mod` m == 0]
