import qualified Data.Set as Set
import Data.List.Split (splitOn)
import Data.List (sortOn)

main = interact $ show . parse

type Range = (Integer, Integer)

parse :: String -> Integer
parse inputs = sum [snd r - fst r + 1 | r <- merged]  
  where cleaned      = filter (/='\r') inputs
        [rangesPart, idsPart] = splitOn "\n\n" cleaned
        ranges       = map parseRange (lines rangesPart)
        merged       = mergeRanges ranges
  
parseRange :: String -> Range
parseRange s = (read start, read end)
  where [start, end] = splitOn "-" s

mergeRanges :: [Range] -> [Range]
mergeRanges rs = go r xs
  where (r:xs) = sortOn fst rs
        go current [] = [current]
        go (s1,e1) ((s2,e2):rest)
          | s2 <= e1 + 1 = go (s1, max e1 e2) rest
          | otherwise    = (s1,e1) : go (s2,e2) rest
