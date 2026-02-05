import Data.Bits (popCount, setBit, shiftL, testBit, xor)
import Data.Char (isSpace)
import Data.List (foldl')
import Data.List.Split (splitOn)

main = interact $ show . solve

solve :: String -> Integer
solve s = fromIntegral $ sum . map solveLine $ lines s

solveLine :: String -> Int
solveLine line = minPresses target buttons
  where diagram = takeWhile (/= ']') (drop 1 (dropWhile (/= '[') line))
        target = foldl' setBit 0 [i | (i, ch) <- zip [0 ..] diagram, ch == '#']
        buttons = map buttonMask (extractParens line)

buttonMask :: String -> Int
buttonMask s = foldl' setBit 0 nums
  where trimmed = filter (not . isSpace) s
        nums = map read (filter (/= "") (splitOn "," trimmed))

extractParens :: String -> [String]
extractParens s = [takeWhile (/= ')') part | part <- tail (splitOn "(" s)]

minPresses :: Int -> [Int] -> Int
minPresses target buttons = go 0 maxBound
  where limit = 1 `shiftL` length buttons :: Int
        go s best
          | s == limit = best
          | otherwise = go (s + 1) best'
            where mask = foldl' xor 0 [m | (i, m) <- zip [0 ..] buttons, testBit s i]
                  best' = if mask == target then min best (popCount s) else best
