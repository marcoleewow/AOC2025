main = interact $ show . sum . concatMap invalidIDs . split (==',') . head . lines

split :: (Char -> Bool) -> String -> [String]
split p s = case dropWhile p s of
            "" -> []
            s' -> w : split p s''
              where (w, s'') = break p s'

invalidIDs :: String -> [Int]
invalidIDs range = filter isRepeated rangeIDs
  where start :: Int = read . head $ split (=='-') range
        end :: Int = read . last $ split (=='-') range
        rangeIDs = [start..end]

isRepeated :: Int -> Bool
isRepeated id
  | even numDigits = id == repeatedID
  | otherwise = False
  where idChars = show id
        numDigits =  length idChars
        repeatedID = read . concat . replicate 2 $ take (div numDigits 2) idChars 
