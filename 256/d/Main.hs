#!/usr/bin/env stack
{- stack script --resolver lts-21.7 --package Cabal --package Cabal-syntax --package QuickCheck --package adjunctions --package array --package attoparsec --package base --package bifunctors --package binary --package bitvec --package bytestring --package comonad --package containers --package contravariant --package deepseq --package directory --package distributive --package exceptions --package extra --package fgl --package filepath --package free --package ghc-bignum --package ghc-boot-th --package ghc-prim --package hashable --package heaps --package indexed-traversable --package indexed-traversable-instances --package integer-gmp --package integer-logarithms --package kan-extensions --package lens --package linear-base --package list-t --package massiv --package megaparsec --package mono-traversable --package mtl --package mutable-containers --package mwc-random --package parallel --package parsec --package parser-combinators --package pretty --package primitive --package process --package profunctors --package psqueues --package random --package reflection --package regex-tdfa --package safe-exceptions --package scientific --package semialign --package semigroupoids --package split --package stm --package strict --package strict-lens --package tagged --package template-haskell --package text --package tf-random --package these --package these-lens --package time --package transformers --package trifecta --package unboxing-vector --package unix --package unordered-containers --package utility-ht --package vector --package vector-algorithms --package vector-stream --package vector-th-unbox --package xhtml
--ghc-options "-D DEBUG" -}
{-# OPTIONS_GHC -Wno-unused-imports -Wno-unused-top-binds -Wno-orphans #-}

{-# LANGUAGE CPP #-}
import Debug.Trace
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Maybe
import Data.Char
import Data.List
import Data.Ord
import qualified Data.Set as Set -- for ordNub
import qualified Data.Heap as Heap
import Control.Monad.RWS (MonadState(put))

#ifndef ATCODER
dbg :: (Show a) => a -> ()
dbg = (`traceShow` ())
#else
dbg :: (Show a) => a -> ()
dbg = const ()
#endif

readInt = fst . fromJust . BS.readInt
readIntList = map readInt . BS.words
getInt = readInt <$> BS.getLine
getIntList = readIntList <$> BS.getLine
getDigitList = map digitToInt . BS.unpack <$> BS.getLine

ordNub :: (Ord a) => [a] -> [a]
ordNub l = go Set.empty l
  where
    go _ [] = []
    go s (x:xs) = if x `Set.member` s then go s xs
                                      else x : go (Set.insert x s) xs

inf :: Int
inf = 1073741824 -- 2^30

-- main :: IO ()
-- main = do
--   let heap = Heap.fromList ([1, 3] :: [Int])
--       heap' = Heap.insert 2 heap

--   print heap' -- fromList [1,2,3]

main = do
  n <- getInt
  -- (l,r)の組みがn回渡される
  ranges <- replicateM n $ do
    [l,r] <- getIntList
    return (l, r)
  -- let !_ = ranges
  -- print ranges
  
  -- 1. (数字、lかrか)のタプルをリストとにいれる
  -- 2. 数字でソートする（数字が同じ場合はlが先）
  -- 3. リストを前から見ていき、lなら+1、rなら-1する
  -- 4. 0から1になる時に、lの値を保持する
  -- 4. 1から0になる時に、保持していたlの値とrの値の組みを別のリストにいれる

  let events = concatMap (\(l, r) -> [(l, "l"), (r, "r")]) ranges
      sortedEvents = sort events
      (intervals, _, _) = foldl processEvent ([], 0, Nothing) sortedEvents

  let intervals' = sort intervals

  mapM_ (\(l, r) -> putStrLn $ show l ++ " " ++ show r) intervals'

processEvent :: ([(Int, Int)], Int, Maybe Int) -> (Int, String) -> ([(Int, Int)], Int, Maybe Int)
processEvent (intervals, count, start) (value, eventType) =
  case eventType of
    "l" -> if count == 0
              then (intervals, count + 1, Just value)
              else (intervals, count + 1, start)
    "r" -> if count == 1
              then ((fromJust start, value) : intervals, count - 1, Nothing)
              else (intervals, count - 1, start)
    _ -> error "Invalid event type"
  