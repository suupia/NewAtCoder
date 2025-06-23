main = interact (\s -> [head [c | c <- ['a'..'z'], c `notElem` s]])
