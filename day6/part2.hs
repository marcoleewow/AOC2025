import Data.Char (isDigit)
import Data.List (transpose)

main = interact (show . solve)

solve :: String -> Integer
solve s = sum $ map solveProblem (splitProblems cols)
  where ls = lines s
        w = maximum (map length ls)
        padded = map (\l -> l ++ replicate (w - length l) ' ') ls
        cols = transpose padded

splitProblems :: [String] -> [[String]]
splitProblems [] = []
splitProblems (c : cs)
  | all (== ' ') c = splitProblems cs
  | otherwise =
      let (grp, rest) = span (any (/= ' ')) (c : cs)
      in grp : splitProblems rest

solveProblem :: [String] -> Integer
solveProblem cols = apply op nums
  where op = [head [c | col <- cols, let c = last col]]
        nums = [ read digits | col <- reverse cols , let digits = filter isDigit (init col)]

apply :: String -> [Integer] -> Integer
apply "+" = sum
apply "*" = product
apply _ = error "operation not supported"
