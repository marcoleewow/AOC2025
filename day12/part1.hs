import Data.Bits (popCount, shiftL, (.&.), (.|.))
import Data.Char (isDigit)
import Data.List (foldl', minimumBy, sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Ord (comparing)

main = interact $ show . solve . lines

solve :: [String] -> Int
solve ls = length $ filter id $ map (canFit areas shapesOris) regions
  where
    (shapes, regions) = parseInput ls
    areas = map (length . snd) shapes
    shapesOris = map (orientations . snd) shapes

type Shape = [(Int, Int)]

parseInput :: [String] -> ([(Int, Shape)], [(Int, Int, [Int])])
parseInput ls = (sortedShapes, map parseRegion regionLines)
  where
    (shapeLines, regionLines) = break isRegionLine ls
    shapeMap = parseShapes shapeLines
    sortedShapes = map snd $ M.toAscList shapeMap

isRegionLine :: String -> Bool
isRegionLine line = case span (/= ':') line of
  (lhs, ':' : _) -> 'x' `elem` lhs && all (\c -> isDigit c || c == 'x') lhs
  _ -> False

parseShapes :: [String] -> M.Map Int (Int, Shape)
parseShapes = go M.empty
  where
    go acc [] = acc
    go acc (l : ls)
      | null l = go acc ls
      | isRegionLine l = acc
      | otherwise =
          let idx = read (takeWhile (/= ':') l)
              (grid, rest) = break null ls
              shape = [(r, c) | (r, row) <- zip [0 ..] grid, (c, ch) <- zip [0 ..] row, ch == '#']
          in go (M.insert idx (idx, shape) acc) rest

parseRegion :: String -> (Int, Int, [Int])
parseRegion line = (read w, read h, counts)
  where (lhs, rhs) = span (/= ':') line
        (w, _ : h) = span (/= 'x') lhs
        counts = map read (words (drop 1 rhs))

orientations :: Shape -> [Shape]
orientations shape = S.toList $ S.fromList $ concatMap (\s -> [s, normalize (map flipX s)]) (take 4 (iterate rot shape))
  where rot = normalize . map (\(r, c) -> (c, -r))
        flipX (r, c) = (r, -c)

normalize :: Shape -> Shape
normalize cells = sort (map (\(r, c) -> (r - minR, c - minC)) cells)
  where minR = minimum (map fst cells)
        minC = minimum (map snd cells)

canFit :: [Int] -> [[Shape]] -> (Int, Int, [Int]) -> Bool
canFit areas oris (w, h, counts)
  | w < 3 || h < 3 = sum counts == 0
  | totalArea > w * h = False
  | w * h <= 120 = exactFit w h areas oris counts
  | otherwise = True
  where
    totalArea = sum (zipWith (*) areas counts)

exactFit :: Int -> Int -> [Int] -> [[Shape]] -> [Int] -> Bool
exactFit w h areas oris counts = fst (go 0 counts M.empty)
  where
    placements = map (shapePlacements w h) oris
    totalCells = w * h

    go :: Integer -> [Int] -> M.Map (Integer, [Int]) Bool -> (Bool, M.Map (Integer, [Int]) Bool)
    go occ cs memo
      | all (== 0) cs = (True, memo)
      | remArea > freeArea = (False, memo)
      | otherwise = case M.lookup (occ, cs) memo of
          Just v -> (v, memo)
          Nothing ->
            let idxs = [i | (i, c) <- zip [0 ..] cs, c > 0]
                pick = minimumBy (comparing snd) [ (i, countValid occ i) | i <- idxs ]
                i = fst pick
                next = [p | p <- placements !! i, p .&. occ == 0]
                try [] m = (False, m)
                try (p : ps) m =
                  let cs' = dec i cs
                      (ok, m') = go (occ .|. p) cs' m
                  in if ok then (True, m') else try ps m'
                (res, memo') = try next memo
            in (res, M.insert (occ, cs) res memo')
      where
        remArea = sum (zipWith (*) areas cs)
        freeArea = totalCells - popCount occ

    countValid occ i = length [p | p <- placements !! i, p .&. occ == 0]

dec :: Int -> [Int] -> [Int]
dec i cs = [if j == i then c - 1 else c | (j, c) <- zip [0 ..] cs]

shapePlacements :: Int -> Int -> [Shape] -> [Integer]
shapePlacements w h = concatMap place
  where
    place shape = [maskFor (r, c) shape | r <- [0 .. h - maxR - 1], c <- [0 .. w - maxC - 1]]
      where maxR = maximum (map fst shape)
            maxC = maximum (map snd shape)
    maskFor (r0, c0) = foldl' set 0
      where
        set acc (r, c) = acc .|. (1 `shiftL` ((r0 + r) * w + (c0 + c)))
