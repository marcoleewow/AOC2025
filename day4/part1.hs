import qualified Data.Set as Set 
main = interact $ show . totalNeighbors . toIndices . lines

type Indices = Set.Set (Int, Int)

toIndices :: [String] -> Indices
toIndices rows = Set.fromList [ (r, c) | (r, row) <- zip [0..] rows
                                       , (c, val) <- zip [0..] row
                                       , val == '@' ]

totalNeighbors :: Indices -> Int
totalNeighbors uniqueIndices = Set.size $ Set.filter ((<4) . countN) uniqueIndices
   where 
    alive (i, j) = if Set.member (i, j) uniqueIndices then 1 else 0
    countN (i, j) = sum [alive (i+dr, j+dc) | dr <- [-1..1], 
                                              dc <- [-1..1], 
                                              (dr, dc) /= (0, 0)]

