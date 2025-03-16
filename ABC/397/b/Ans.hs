solve :: String -> Int -> Int -> Int
solve [] index count = if even index then count + 1 else count
solve (s : ss) index count
  | s == 'i' =
      if odd index
        then solve ss (index + 1) count
        else solve (s : ss) (index + 1) (count + 1)
  | s == 'o' =
      if even index
        then solve ss (index + 1) count
        else solve (s : ss) (index + 1) (count + 1)
  | otherwise = error "invalid input" 

main :: IO ()
main = do
  s <- getLine
  let ans = solve s 1 0
  print ans
