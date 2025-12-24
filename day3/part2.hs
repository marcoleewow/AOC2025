import Data.List (maximumBy)

main = interact $ show . sum . map  findJoltage . lines

maxByDigitThenLeft :: (Int, Int) -> (Int, Int) -> Ordering
maxByDigitThenLeft (d1, i1) (d2, i2) = compare d1 d2 <> compare i2 i1
  -- note: i2 i1 means smaller index wins

findJoltage :: String -> Int
findJoltage batteries = read (concatMap show result)
  where batteryList = map (read . pure :: Char -> Int) batteries
        result = selectDigits 12 batteryList
    
        selectDigits 0 _ = []
        selectDigits numbersNeeded remaining =
          maxDigit : selectDigits (numbersNeeded - 1) (drop (maxIdx + 1) remaining)
          where
            end = length remaining - numbersNeeded + 1
            window = take end remaining
            (maxDigit, maxIdx) =
              maximumBy maxByDigitThenLeft (zip window [0..])
