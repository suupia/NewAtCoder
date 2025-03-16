import qualified Data.ByteString.Char8 as BS
import           Data.Char
import qualified Data.HashMap.Strict   as HM
import           Data.List

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

main :: IO ()
main = do
  [n] <- getInts
  as <- getInts
  let as' = zip [1 ..] as
  let ansMap =
        foldl'
          ( \accMap (i, a) ->
              if HM.member a accMap
                then
                  let (socre, lastI) = accMap HM.! a
                   in HM.insert a (min socre (i - lastI + 1), i) accMap
                else HM.insert a (maxBound :: Int, i) accMap
          )
          HM.empty
          as'
  let ans =
        let score = minimum $ map fst $ HM.elems ansMap
         in if score == maxBound then -1 else score
  print ans
