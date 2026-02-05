import Data.List.Split (splitOn)
main = interact $ show . sum . concatMap invalidIDs . splitOn "," . head . lines

invalidIDs :: String -> [Int]
invalidIDs range = filter isRepeated rangeIDs
  where start = read . head $ splitOn "-" range
        end = read . last $ splitOn "-" range
        rangeIDs = [start..end]

isRepeated :: Int -> Bool
isRepeated id
  | even numDigits = id == repeatedID
  | otherwise = False
  where idChars = show id
        numDigits =  length idChars
        repeatedID = read . concat . replicate 2 $ take (div numDigits 2) idChars 
