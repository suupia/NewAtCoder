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
import Data.Array
import Data.Ord
import qualified Data.Set as Set -- for ordNub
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

type Grid = Array (Int, Int) Char


isValidMove :: Grid -> (Int, Int) -> Bool
isValidMove grid (i, j) = 
    let ((1, 1), (nMax, nMax')) = bounds grid
    in i >= 1 && i <= nMax && j >= 1 && j <= nMax' && grid ! (i, j) == '.'


move :: (Int, Int) -> Char -> (Int, Int)
move (i, j) 'U' = (i - 1, j)
move (i, j) 'D' = (i + 1, j)
move (i, j) 'L' = (i, j - 1)
move (i, j) 'R' = (i, j + 1)
move pos _ = pos  -- In case of an invalid direction, do not move

main :: IO ()
main = do
    n <- getInt
    [pi, pj] <- getIntList
    css <- replicateM n getLine
    let grid = listArray ((1, 1), (n, n)) $ concat css
    directions <- getLine
    
    -- Calculate the final position
    let finalPosition = foldl (\pos dir -> 
                                let newPos = move pos dir 
                                in if isValidMove grid newPos then newPos else pos
                              ) (pi, pj) directions
    
    (\(l, r) -> putStrLn $ show l ++ " " ++ show r) finalPosition



