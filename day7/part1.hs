import Data.Maybe (listToMaybe, mapMaybe)
import qualified Data.Set as Set

main = interact $ show . solve

solve :: String -> Integer
solve s =
  case nextRow (sr + 1) sc of
    Nothing -> 0
    Just r0 -> dfs nextRow w [(r0, sc)] Set.empty 0
  where
    ls = lines s
    w = length (head ls)
    (sr, sc) = (0, length (takeWhile (/= 'S') (head ls)))
    splitters = [ [ r | (r, row) <- zip [0 ..] ls, row !! c == '^' ] | c <- [0 .. w - 1] ]
    nextRow r c = listToMaybe (dropWhile (< r) (splitters !! c))

dfs :: (Int -> Int -> Maybe Int) -> Int -> [(Int, Int)] -> Set.Set (Int, Int) -> Integer -> Integer
dfs _ _ [] _ count = count
dfs nextRow w ((r, c) : rest) seen count
  | Set.member (r, c) seen = dfs nextRow w rest seen count
  | otherwise = dfs nextRow w (children ++ rest) (Set.insert (r, c) seen) (count + 1)
  where
    children = mapMaybe child [c - 1, c + 1]
    child c'
      | c' < 0 || c' >= w = Nothing
      | otherwise = fmap (\r' -> (r', c')) (nextRow r c')
