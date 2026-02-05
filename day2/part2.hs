import Data.List.Split (splitOn)
main = interact $ show . sum . concatMap invalidIDs . splitOn "," . head . lines

factors :: Int -> [Int]
factors n = 1:factors' n [] [2..] where
  factors' n l (m:ms)
    | m*m == n = m:l
    | m*m > n = l
    | r == 0 = factors' n (d:m:l) ms
    | otherwise = factors' n l ms where
      (d, r) = divMod n m
  
invalidIDs :: String -> [Int]
invalidIDs range = filter isRepeated rangeIDs
  where start = read . head $ splitOn "-" range
        end = read . last $ splitOn "-" range
        rangeIDs = [start..end]

isRepeated :: Int -> Bool
isRepeated id 
  | numDigits > 1 = foldr (||) False possibleIDs
  | otherwise = False
  where idChars = show id
        numDigits =  length idChars
        possibleDigits = factors numDigits
        possibleIDs = map ((==idChars) . createRepeatedID) possibleDigits
        createRepeatedID num = concat . replicate (div numDigits num) $ take num idChars
