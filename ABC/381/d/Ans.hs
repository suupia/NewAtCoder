{-# LANGUAGE CPP #-}
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List as List
import qualified Data.IntSet as IS
import           Data.Maybe
import           Debug.Trace (traceShow)

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = List.unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Shakutori --}

shakutori :: (a -> b -> Bool) -- Condition p
          -> (b -> a -> b)   -- Right-end expand operation
          -> (b -> a -> b)   -- Left-end shrink operation
          -> b               -- Initial value identity
          -> [a]             -- Input list as
          -> [Int]           -- List of valid subsequence lengths
shakutori p op invOp identity as = go as as 0 identity
  where
    go lls@(l:ls) [] len res = len : go ls [] (len - 1) (invOp res l)
    go lls@(l:ls) rrs@(r:rs) len res
      | p r res = go lls rs (len + 1) (op res r)
      | len == 0 = 0 : go ls rs 0 identity
      | otherwise = len : go ls rrs (len - 1) (invOp res l)
    go _ _ _ _ = []


{-- Main --}

solve :: [Int] -> Int
solve as = maximum $ shakutori (\r res -> IS.notMember r (IS.fromList [-1]) && IS.notMember r res) (flip IS.insert) (flip IS.delete) IS.empty as

-- Convert the input list using run-length encoding logic
transform :: [Int] -> [Int]
transform = concatMap transformGroup . group
  where
    transformGroup xs
      | length xs == 1 = [-1]
      | length xs == 2 = [head xs]
      | otherwise      = [head xs, head xs]

-- Read input, transform, and solve
main :: IO ()
main = do
  n <- getInt
  as <- getInts
  let transformed = transform as
  print $ (*2) $ solve transformed
