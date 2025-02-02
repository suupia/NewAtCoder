main :: IO ()
main = do
  d <- getLine
  let ans = case d of
        "N" -> "S"
        "S" -> "N"
        "W" -> "E"
        "E" -> "W"
        "NE" -> "SW"
        "NW" -> "SE"
        "SE" -> "NW"
        "SW" -> "NE"
        _ -> "Invalid"
  putStrLn ans      
