{-# LANGUAGE CPP #-}
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Maybe 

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

lastMaybe :: [a] -> Maybe a
lastMaybe [] = Nothing
lastMaybe xs = Just (last xs)

-- 一意な要素の最後の出現位置を取得する関数
solve :: [(Int, Int)] -> Maybe Int
solve infos = do
    let as = sort $ map snd infos
        uniques = filter ((== 1) . snd) $ rle as
    (ansNum, _) <- lastMaybe uniques
    fst <$> find ((== ansNum) . snd) infos

main :: IO ()
main = do
    [n] <- getInts
    infos <- zip [1..n] . map read . words <$> getLine
    print $ fromMaybe (- 1) (solve infos)
