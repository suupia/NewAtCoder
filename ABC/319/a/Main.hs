{-# LANGUAGE CPP #-}
import Control.Monad
import Data.ByteString.Char8 qualified as BS
import Data.Char
import Data.List
import Debug.Trace (traceShow)

getInts :: IO [Int]
getInts = unfoldr (BS.readInt . BS.dropWhile isSpace) <$> BS.getLine

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif

main :: IO ()
main = do
  s <- getLine
  let row = words s
  let name = head row
  let ans = case name of 
        "tourist" -> 3858
        "ksun48" -> 3679
        "Benq" -> 3658
        "Um_nik" -> 3648
        "apiad" -> 3638
        "Stonefeang" -> 3630
        "ecnerwala" -> 3613
        "mnbvmar" -> 3555
        "newbiedmy" -> 3516
        "semiexp"   -> 3481
        _ -> 0

  print ans 
