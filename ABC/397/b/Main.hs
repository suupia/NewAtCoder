solve :: String -> Int -> Int -> Int
solve [] index count = if even index then count + 1 else count 
solve (s : ss) index count =
  if s == 'i'
    then
      if odd index
        then solve ss (index + 1) count
        else solve (s : ss) (index + 1) (count + 1)
    else
      if even index
        then solve ss (index + 1) count
        else solve (s : ss) (index + 1) (count + 1)

main :: IO ()
main = do
  s <- getLine
  let ans = solve s 1 0
  print ans
