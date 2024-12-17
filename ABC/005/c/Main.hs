{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import Control.Monad
import Control.Exception
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Data.Maybe
import Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Main --}
serveCustomer :: Int -> [Int] -> Int -> Maybe [Int]
serveCustomer t [] _ = Nothing
serveCustomer t (a:as) b
  | a <= b && b <= a + t = Just as  -- 条件を満たしたら消費して次へ
  | a < b = serveCustomer t as b     -- 条件を満たさない場合次のたこ焼きを試す
  | otherwise = Nothing            -- これ以上条件を満たせるたこ焼きはない


processCustomers :: Int -> [Int] -> [Int] -> Bool
processCustomers t as [] = True      -- 全てのお客さんを捌けた
processCustomers t [] _ = False     -- たこ焼きが足りない
processCustomers t as (b:bs) =
  case serveCustomer t as b of
    Just remainingAs -> processCustomers t remainingAs bs
    Nothing -> False

main :: IO ()
main = do
  t <- getInt
  n <- getInt
  as <- getInts
  m <- getInt
  bs <- getInts
  putStrLn $ if processCustomers t as bs then "yes" else "no"

