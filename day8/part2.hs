import Data.List (sortOn, tails)
import Data.List.Split (splitOn)
import qualified Data.Set as Set

main = interact $ show . solve

solve :: String -> Integer
solve s = fromIntegral (x1 * x2)
  where pts = map parsePoint (lines s)
        pairs = sortOn (uncurry dist2) [(p, q) | p : ps <- tails pts, q <- ps]
        clusters = Set.fromList (map Set.singleton pts)
        ((x1, _, _), (x2, _, _)) = lastMerge (clusters, pairs)

parsePoint :: String -> (Int, Int, Int)
parsePoint s = (x, y, z)
  where [x, y, z] = map read (splitOn "," s)

dist2 :: (Int, Int, Int) -> (Int, Int, Int) -> Int
dist2 (x1, y1, z1) (x2, y2, z2) = dx * dx + dy * dy + dz * dz
  where
    dx = x1 - x2
    dy = y1 - y2
    dz = z1 - z2

lastMerge :: (Ord a) => (Set.Set (Set.Set a), [(a, a)]) -> (a, a)
lastMerge (_, []) = error "no more pairs"
lastMerge (clusts, (p, q) : ps) =
  case (pclust == qclust, clusts') of
    (True, _) -> lastMerge (clusts', ps)
    (False, cs) -> if Set.size cs == 1 then (p, q) else lastMerge (cs, ps)
  where
    pclust = head [c | c <- Set.toList clusts, Set.member p c]
    qclust = head [c | c <- Set.toList clusts, Set.member q c]
    clusts' =
      if pclust == qclust
        then clusts
        else Set.insert (Set.union pclust qclust) (foldr Set.delete clusts [pclust, qclust])
