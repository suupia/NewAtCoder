solve :: Int -> Int -> Int
solve k modVal = dp !! k
  where
    dp =  1 : [sum [dp !! (s - d) | d <- [1 .. 9], s - d >= 0] `mod` modVal | s <- [1 .. k]]

main :: IO ()
main = do
  k <- readLn
  let modVal = 10 ^ 9 + 7
  if k `mod` 9 == 0
    then print $ solve k modVal
    else print 0
