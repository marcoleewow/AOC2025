import Data.List (sortOn, tails)
import Data.List.Split (splitOn)
import Data.Ord (Down (..))
import qualified Data.Set as Set

main = interact $ show . solve

solve :: String -> Integer
solve s = product (map fromIntegral (take 3 (sortOn Down sizes)))
  where pts = map parsePoint (lines s)
        pairs = sortOn (uncurry dist2) [(p, q) | p : ps <- tails pts, q <- ps]
        clusters = Set.fromList (map Set.singleton pts)
        final = applyN 1000 chomp (clusters, pairs)
        sizes = map Set.size (Set.toList (fst final))

parsePoint :: String -> (Int, Int, Int)
parsePoint s = (x, y, z)
  where [x, y, z] = map read (splitOn "," s)

dist2 :: (Int, Int, Int) -> (Int, Int, Int) -> Int
dist2 (x1, y1, z1) (x2, y2, z2) = dx * dx + dy * dy + dz * dz
  where dx = x1 - x2
        dy = y1 - y2
        dz = z1 - z2

applyN :: Int -> (a -> a) -> a -> a
applyN 0 _ x = x
applyN n f x = applyN (n - 1) f (f x)

chomp :: (Ord a) => (Set.Set (Set.Set a), [(a, a)]) -> (Set.Set (Set.Set a), [(a, a)])
chomp (clusts, []) = (clusts, [])
chomp (clusts, (p, q) : ps) = (clusts', ps)
  where pclust = head [c | c <- Set.toList clusts, Set.member p c]
        qclust = head [c | c <- Set.toList clusts, Set.member q c]
        clusts' =
          if pclust == qclust
            then clusts
            else Set.insert (Set.union pclust qclust) (foldr Set.delete clusts [pclust, qclust])
