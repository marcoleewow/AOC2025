import Data.Maybe (listToMaybe)
import qualified Data.Map as Map

main = interact $ show . solve

solve :: String -> Integer
solve s =
  case nextRow (sr + 1) sc of
    Nothing -> 1
    Just r0 -> fst (count (r0, sc) Map.empty)
  where
    ls = lines s
    w = length (head ls)
    sc = length (takeWhile (/= 'S') (head ls))
    sr = 0
    splitters = [ [ r | (r, row) <- zip [0 ..] ls, row !! c == '^' ] | c <- [0 .. w - 1] ]
    nextRow r c = listToMaybe (dropWhile (< r) (splitters !! c))

    count (r, c) memo =
      case Map.lookup (r, c) memo of
        Just v -> (v, memo)
        Nothing ->
          let (vl, memo1) = branch (c - 1) memo
              (vr, memo2) = branch (c + 1) memo1
              v = vl + vr
          in (v, Map.insert (r, c) v memo2)
      where
        branch c' memo'
          | c' < 0 || c' >= w = (1, memo')
          | otherwise =
              case nextRow r c' of
                Nothing -> (1, memo')
                Just r' -> count (r', c') memo'
