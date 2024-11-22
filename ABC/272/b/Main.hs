{-# LANGUAGE CPP #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import qualified Data.List as List
import Data.Maybe
import Debug.Trace (traceShow)
import Data.Array.IO
import Data.IntSet qualified as IS

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = List.unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}

main :: IO ()
main = do 
  [n, m] <- getInts
  -- 人iと一緒に踊ったことのある人のリスト
  sameDance <- newArray (1, n) IS.empty :: IO (IOArray Int IS.IntSet)
  
  -- m回の情報を処理
  forM_ [1..m] $ \_ -> do
    infos <- getInts
    let k = head infos
    let xs = tail infos
    -- 各ペア (x, y) を相互に登録
    forM_ xs $ \x -> do
      forM_ xs $ \y -> do
        when (x /= y) $ do
          modifyArray sameDance x y
          modifyArray sameDance y x
  
  -- 全員が全員と踊ったかを確認
  allDanced <- fmap and $ forM [1..n] $ \i -> do
    dancedWith <- readArray sameDance i
    return $ IS.size dancedWith == n - 1

  putStrLn $ if allDanced then "Yes" else "No"

-- 配列を変更するヘルパー関数
modifyArray :: IOArray Int IS.IntSet -> Int -> Int -> IO ()
modifyArray arr i x = do
  current <- readArray arr i
  writeArray arr i (IS.insert x current)