{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)
import Data.Array.IArray 
import Data.Array.IO

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif



main :: IO ()
main = do
  [n, qCount] <- getInts
  qs <- replicateM qCount getLine
  res <- foldM (\(acc, insertCnt, wMap) q -> do
               case head q of
                 '1' -> do
                   let [_, p] = map read $ words q :: [Int]
                   return ([1, p]:acc, insertCnt, wMap)
                 '2' -> do
                   let [_, p, _] = map read $ words q :: [Int]
                   let w = last $ words q
                   let !_ = dbg w
                   return ([2, p, insertCnt]:acc, insertCnt + 1, w : wMap)
                 '3' -> do
                   let [_, p] = map read $ words q :: [Int]
                   return ([3, p]:acc, insertCnt, wMap)
                 _ -> return (acc, insertCnt, wMap)
                ) ([] :: [[Int]], 0 :: Int, [] :: [String]) qs :: IO ([[Int]], Int, [String])
  let (beforeQs, _, wMap) = res
  let qs' = reverse $ beforeQs 
  let !_ = dbg qs'

  arr <- newListArray (0, n) (repeat [] :: [[Int]]) :: IO(IOArray Int [Int])
  foldM_ (\x q -> do
                case q of
                  [1, p] -> do
                    server <- readArray arr 0
                    writeArray arr p server
                    return x
                    -- return $ arr // [(p, server)]
                  [2, p, insertCnt] -> do
                    pc <- readArray arr p
                    writeArray arr p (insertCnt : pc)
                    return x
                    -- return $ arr // [(p, insertCnt : (arr ! p))]
                  [3, p] -> do
                    pc <- readArray arr p
                    writeArray arr 0 pc
                    return x
                    -- let pc = arr ! p
                    -- return $ arr // [(0, pc)]
                  _ -> return x
                ) () qs'
  resArr' <- getElems arr :: IO [[Int]]
  -- let resArr' = elems $ resArr
  -- let !_ = dbg resArr' 
  let ansBefore = head resArr'
  let wMapArr = listArray (0, length wMap - 1) wMap :: Array Int String
  let !_ = dbg ("wMapArr", wMapArr)
  let ans = map (wMapArr !) ansBefore
  let !_ = dbg ans
  let ansByteString = map BS.pack ans
  BS.putStrLn $ BS.concat ansByteString
