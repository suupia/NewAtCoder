{-# LANGUAGE CPP #-}

module Lib.Debug where

import           Debug.Trace (traceShow)

#ifndef ATCODER
dbg :: Show a => a -> (); dbg !x = let !_ = traceShow x () in ()
#else
dbg :: Show a => a -> (); dbg = const ()
#endif
