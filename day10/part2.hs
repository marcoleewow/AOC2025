import Data.Char (isSpace)
import Data.List ((\\))
import Data.List.Split (splitOn)
import Data.Ratio (Rational, denominator, numerator)

main = interact $ show . sum . map solveLine . lines

solveLine :: String -> Integer
solveLine line = maybe (error "no solution") id $ search targets cols
  where
    targets = parseTargets line
    buttons = map parseButton (tail (splitOn "(" line))
    n = length targets
    cols = map (buttonToColumn n) buttons

parseTargets :: String -> [Integer]
parseTargets line = map read (splitOn "," body)
  where
    body = takeWhile (/= '}') (tail (dropWhile (/= '{') line))

parseButton :: String -> [Int]
parseButton s = map read $ filter (/= "") $ splitOn "," $ filter (not . isSpace) $ takeWhile (/= ')') s

buttonToColumn :: Int -> [Int] -> [Int]
buttonToColumn n idxs = [if i `elem` idxs then 1 else 0 | i <- [0 .. n - 1]]

search :: [Integer] -> [[Int]] -> Maybe Integer
search targets cols =
  let n = length targets
      m = length cols
      a = [ [toRational ((cols !! c) !! r) | c <- [0 .. length cols - 1]] | r <- [0 .. n - 1] ]
      aug = zipWith (\row t -> row ++ [toRational t]) a targets
      (rrefM, pivs) = rref aug m
  in if inconsistent rrefM m then Nothing else
       let free = [0 .. m - 1] \\ pivs
           ubs = map (columnUpperBound targets) cols
           pivMap = [(p, row) | row <- rrefM, Just p <- [leadingOne row m]]
           base = [maybe 0 last (lookup i pivMap) | i <- [0 .. m - 1]]
           coeffs = map (coeffFor pivMap m) free
           ubFree = map (ubs !!) free
       in go 0 base Nothing ubFree coeffs ubs

columnUpperBound :: [Integer] -> [Int] -> Integer
columnUpperBound targets col =
  case [t | (t, c) <- zip targets col, c /= 0] of
    [] -> 0
    hs -> minimum hs

go :: Int -> [Rational] -> Maybe Integer -> [Integer] -> [[Rational]] -> [Integer] -> Maybe Integer
go idx partial best ubFree coeffs ubs
  | idx == length coeffs = case mapM ratInt partial of
      Nothing -> best
      Just ints -> if and (zipWith (<=) ints ubs) then minMaybe best (sum ints) else best
  | otherwise =
      let coeff = coeffs !! idx
          ub = ubFree !! idx
          loop t b
            | t > ub = b
            | otherwise =
                case go (idx + 1) (zipWith (+) partial (map (* toRational t) coeff)) b ubFree coeffs ubs of
                  Nothing -> loop (t + 1) b
                  Just b' -> loop (t + 1) (Just b')
      in loop 0 best

minMaybe :: Maybe Integer -> Integer -> Maybe Integer
minMaybe Nothing v = Just v
minMaybe (Just a) v = Just (min a v)

ratInt :: Rational -> Maybe Integer
ratInt x | denominator x == 1 && numerator x >= 0 = Just (numerator x)
         | otherwise = Nothing
        
leadingOne :: [Rational] -> Int -> Maybe Int
leadingOne row m = case [i | (i, v) <- zip [0 .. m - 1] row, v /= 0] of
  (i : _) | row !! i == 1 -> Just i
  _ -> Nothing

coeffFor :: [(Int, [Rational])] -> Int -> Int -> [Rational]
coeffFor pivMap m f = [if i == f then 1 else maybe 0 (negate . (!! f)) (lookup i pivMap) | i <- [0 .. m - 1]]
  
inconsistent :: [[Rational]] -> Int -> Bool
inconsistent rows m = any (\row -> all (== 0) (take m row) && last row /= 0) rows

rref :: [[Rational]] -> Int -> ([[Rational]], [Int])
rref mat varCount = go 0 0 mat []
  where
    go r c cur pivs
      | r >= length cur || c >= varCount = (cur, pivs)
      | otherwise =
          case [i | i <- [r .. length cur - 1], cur !! i !! c /= 0] of
            [] -> go r (c + 1) cur pivs
            (p : _) ->
              let cur' = if p == r then cur else swap r p cur
                  row = cur' !! r
                  piv = row !! c
                  norm = take r cur' ++ [map (/ piv) row] ++ drop (r + 1) cur'
                  elim i = if i == r then norm !! i else zipWith (\x y -> x - (norm !! i !! c) * y) (norm !! i) (norm !! r)
                  next = [elim i | i <- [0 .. length norm - 1]]
              in go (r + 1) (c + 1) next (pivs ++ [c])
    swap i j xs =
      [xs !! k' | k <- [0 .. length xs - 1], let k' = if k == i then j else if k == j then i else k]
