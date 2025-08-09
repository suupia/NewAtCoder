{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Run Length --}
rle :: Eq a => [a] -> [(a, Int)]
rle = map (\x -> (head x, length x)) . group

unRle :: [(a, Int)] -> [a]
unRle = concatMap (\(c, i) -> replicate i c)


main :: IO ()
main = do
  s <- getLine
  let rleS = rle s
  let placeO :: [(Char, Int)] -> [(Char, Int)] 
      placeO [] = []
      placeO ((c, i):xs) = if c == '.' && i >= 1 then ('o', 1) : ('.', i - 1) : placeO xs
                          else (c, i) : placeO xs
  let res = placeO rleS
  let ans = unRle res
  putStrLn ans
