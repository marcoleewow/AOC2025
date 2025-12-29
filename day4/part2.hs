import Data.List (partition)
import qualified Data.Set as Set 

type Indices = Set.Set (Int, Int)

main = interact $ show . fst . loop update . (0,) . toIndices . lines

toIndices :: [String] -> Indices
toIndices rows = Set.fromList [ (r, c) | (r, row) <- zip [0..] rows
                                       , (c, val) <- zip [0..] row
                                       , val == '@' ]

-- loop :: (Eq a) => ((a, b) -> (a, b)) -> (a, b) -> (a, b)
-- loop f (x, y) = 
--   let (x', y') = f (x, y) 
--   in if x' == x then (x, y) else loop f (x', y')
loop :: (Eq a) => (a -> a) -> a -> a
loop f s = 
  let nextS = f s 
  in if nextS == s then s else loop f nextS

update :: (Int, Indices) -> (Int, Indices)
update (count, uniqueIndices) = (count + Set.size removed, remained)
  where 
    alive (i, j) = if Set.member (i, j) uniqueIndices then 1 else 0
    countN (i, j) = sum [alive (i+dr, j+dc) | dr <- [-1..1], 
                                              dc <- [-1..1], 
                                              (dr, dc) /= (0, 0)]
    (removed, remained) = Set.partition ((<4) . countN) uniqueIndices
