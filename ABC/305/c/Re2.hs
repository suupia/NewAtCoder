import Data.List
main=interact$unwords.map(show.(1+).f).(\x->[x,transpose x]).tail.lines
f s=let c=map(length.filter(<'.'))s in head$elemIndices(maximum c-1)c
