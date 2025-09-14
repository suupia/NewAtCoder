{-# LANGUAGE CPP #-}

import qualified Data.ByteString.Char8 as BS
import           Data.Maybe
import           Data.Sequence         (Seq (Empty, (:<|), (:|>)), (<|), (|>))
import qualified Data.Sequence         as Seq
import           Debug.Trace           (traceShow)

getInts :: IO [Int]
getInts = map (fst . fromJust . BS.readInt) . BS.words <$> BS.getLine

getIntegers :: IO [Integer]
getIntegers = map (fst . fromJust . BS.readInteger) . BS.words <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

{-- Data.Sequence --}

pushFrontSeq :: a -> Seq a -> Seq a
pushFrontSeq x xs = x <| xs
{-# INLINE pushFrontSeq #-}

pushBackSeq :: Seq a -> a -> Seq a
pushBackSeq xs x = xs |> x
{-# INLINE pushBackSeq #-}

viewFrontSeq :: Seq a -> Maybe a
viewFrontSeq Empty     = Nothing
viewFrontSeq (x :<| _) = Just x
{-# INLINE viewFrontSeq #-}

viewBackSeq :: Seq a -> Maybe a
viewBackSeq Empty     = Nothing
viewBackSeq (_ :|> x) = Just x
{-# INLINE viewBackSeq #-}

popFrontSeq :: Seq a -> Maybe (a, Seq a)
popFrontSeq Empty      = Nothing
popFrontSeq (x :<| xs) = Just (x, xs)
{-# INLINE popFrontSeq #-}

popBackSeq :: Seq b -> Maybe (Seq b, b)
popBackSeq Empty      = Nothing
popBackSeq (xs :|> x) = Just (xs, x)
{-# INLINE popBackSeq #-}

headSeq :: Seq p -> p
headSeq xs = case viewFrontSeq xs of
  Just x  -> x
  Nothing -> error "empty sequence"
{-# INLINE headSeq #-}

lastSeq :: Seq p -> p
lastSeq xs = case viewBackSeq xs of
  Just x  -> x
  Nothing -> error "empty sequence"
{-# INLINE lastSeq #-}

main :: IO ()
main = do
  [n] <- getInts
  as <- getIntegers
  let pushHelper que a = do 
        let !_ = dbg (que, a)
        case popBackSeq que of
          Just (que', b) | a == b -> pushHelper que' (a + 1)
          _                       -> pushBackSeq que a 
  let res =
        foldl
          pushHelper
          (Seq.fromList [])
          as
  let !_ = dbg res
  print $ Seq.length res
