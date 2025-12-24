main = interact $ show . sum . map findJoltage . lines

findJoltage :: String -> Int
findJoltage batteries = max1 * 10 + max2
  where
    batteryList = map (read . pure :: Char -> Int) batteries
    indexed = zip [0..] batteryList
    lastIndex = length batteries - 1
    (max1, max2) = foldl update (0, 0) indexed
    
    update (m1, m2) (i, value)
      | value > m1 && i < lastIndex = (value, 0)  -- New max1, reset max2
      | value > m2                   = (m1, value) -- Update max2
      | otherwise                    = (m1, m2)    -- No change
