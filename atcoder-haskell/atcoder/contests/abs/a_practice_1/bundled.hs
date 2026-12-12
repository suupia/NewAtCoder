{-# LANGUAGE CPP #-}

module Main where

import           Control.Monad
import           Data.Bool
import qualified Data.ByteString.Char8 as BS
import           Data.Maybe

-- === Lib.IO ===
getInt :: IO Int
getInt = head . map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

getTuple :: IO (Int, Int)
getTuple = do
  [a, b] <- getInts
  return (a, b)

getEdges :: Int -> IO [(Int, Int)]
getEdges m = do
  fmap concat $ replicateM m $ do
    [a, b] <- getInts
    return [(a, b), (b, a)]

printList :: (Show a) => [a] -> IO ()
printList = putStrLn . unwords . map show

printTuple :: (Show a) => (a, a) -> IO ()
printTuple (i, j) = printList [i, j]

yn :: Bool -> String
yn = bool "No" "Yes"

printYn :: Bool -> IO ()
printYn = putStrLn . yn

-- === Main ===
main :: IO ()
main = do
  [a] <- getInts
  [b, c] <- getInts
  s <- getLine
  putStrLn $ show (a + b + c) ++ " " ++ s
