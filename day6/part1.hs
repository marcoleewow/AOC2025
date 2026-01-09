import Data.List (transpose, uncons)

main = interact (show . solve)

solve :: String -> Integer
solve s = sum $ map solveColumn $ transpose $ map words (lines s)

solveColumn :: [String] -> Integer
solveColumn col =
  case uncons (reverse col) of
    Nothing -> error "empty column"
    Just (opStr, nums) -> apply opStr (map read nums)

apply :: String -> [Integer] -> Integer
apply "+" = sum
apply "*" = product
apply _ = error "operation not supported"
