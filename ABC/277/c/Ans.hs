{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
import           Control.Monad
import           Control.Exception
import qualified Data.ByteString.Char8 as BS
import           Data.Char
import           Data.List
import           Data.Maybe
import           Debug.Trace (traceShow)
import Data.Map.Strict qualified as Map
import Data.IntSet qualified as IS 
import Data.IntMap qualified as IM
import Data.Ix

getInt :: IO Int
getInt = fst . fromJust . BS.readInt <$> BS.getLine

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

dfs :: (Ix v) => (v -> [v]) -> (v, v) -> ([v], IS.IntSet) -> v -> ([v], IS.IntSet)
dfs nextStates b (path, visited) v = do
  let context = (v : path, IS.insert (ix v) visited)
      (path', visited') = foldl' f context (nextStates v)

  -- 帰りがけ順に何かしたいならこれをいじる
  (path', visited')
  where
    ix = index b

    f context u
      | IS.member (ix u) (snd context) = context
      | otherwise = do
          let (path', visited') = dfs nextStates b context u
          -- ひとつ戻った直後に何かしたいならここをいじる
          (path', visited')

{-- Main --}

-- Graph Construction
imGraph2 :: [(Int, Int)] -> IM.IntMap [Int]
imGraph2 edges = IM.fromListWith (++) $ concat [[(u, [v]), (v, [u])] | (u, v) <- edges]

main :: IO ()
main = do
  -- Input Reading
  n <- readLn
  edges <- replicateM n $ do
    [a, b] <- getInts
    return (a, b)
  
  -- Build Graph
  let graph = imGraph2 edges

  -- Perform DFS
  let (path, _) = dfs (\v -> IM.findWithDefault [] v graph) (1, maxBound) ([], IS.empty) 1

  -- Output Maximum Path Value
  print $ maximum path

