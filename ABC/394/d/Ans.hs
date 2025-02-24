main :: IO ()
main = do
  s <- getLine
  let result = foldl (\acc next -> 
           let lastAdd = if null acc then ' ' else head acc
               isMatch headChar tailChar = case (headChar, tailChar) of
                   ('(', ')') -> True
                   ('[', ']') -> True
                   ('<', '>') -> True
                   _          -> False
           in if isMatch lastAdd next then tail acc else next : acc
           ) [] s
  putStrLn $ if null result then "Yes" else "No"
