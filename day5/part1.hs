import qualified Data.Set as Set
import Data.List.Split (splitOn)
import Data.List (sortOn)

main = interact $ show . Set.size . parse

type Range = (Integer, Integer)

parse :: String -> Set.Set Integer
parse inputs = Set.fromList [ x | x <- ids, inRange x ]
  where cleaned      = filter (/='\r') inputs
        [rangesPart, idsPart] = splitOn "\n\n" cleaned
        ranges       = map parseRange (lines rangesPart)
        merged       = mergeRanges ranges
        ids          = map read (lines idsPart) :: [Integer]
        inRange x    = any (contains x) merged

parseRange :: String -> Range
parseRange s = (read start, read end)
  where [start, end] = splitOn "-" s

contains :: Integer -> Range -> Bool
contains x (a,b) = a <= x && x <= b

mergeRanges :: [Range] -> [Range]
mergeRanges rs = go r xs
  where (r:xs) = sortOn fst rs
        go current [] = [current]
        go (s1,e1) ((s2,e2):rest)
          | s2 <= e1 + 1 = go (s1, max e1 e2) rest
          | otherwise    = (s1,e1) : go (s2,e2) rest
