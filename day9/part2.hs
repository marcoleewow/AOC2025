import Data.Interval (Extended (..), Interval, (<..<), (<=..<))
import qualified Data.Interval as IV
import Data.IntervalMap.Lazy (IntervalMap)
import qualified Data.IntervalMap.Lazy as IVM
import Data.IntervalSet (IntervalSet)
import qualified Data.IntervalSet as IVS
import Data.List (scanl', tails)
import Data.List.Split (chunksOf, splitOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

main = interact $ show . solve

solve :: String -> Integer
solve s = maximum (0 : [rectArea p q | p : ps <- tails pts, q <- ps, rectOk allowed p q])
  where pts = map parsePoint (lines s)
        allowed = regions pts

parsePoint :: String -> (Int, Int)
parsePoint s = let [x, y] = map read (splitOn "," s) in (x, y)

rectArea :: (Int, Int) -> (Int, Int) -> Integer
rectArea (x1, y1) (x2, y2) = fromIntegral ((abs (x1 - x2) + 1) * (abs (y1 - y2) + 1))

rectOk :: IntervalMap Int (IntervalSet Int) -> (Int, Int) -> (Int, Int) -> Bool
rectOk allowed (px, py) (qx, qy) = all IVS.null outOfBounds
  where xRange = Finite (min px qx) <=..< Finite (max px qx)
        yRange = Finite (min py qy) <=..< Finite (max py qy)
        region = IVM.singleton xRange (IVS.singleton yRange)
        outOfBounds = IVM.intersectionWith IVS.difference region allowed

regions :: [(Int, Int)] -> IntervalMap Int (IntervalSet Int)
regions pts = IVM.fromList (zip (drop 1 xRanges) yRanges)
  where
    xs = Map.toList $ Map.fromListWith (<>) [ (x, Set.singleton y) | (x, y) <- pts ]
    (xRanges, yRanges) = unzip (scanl' step (NegInf <..< Finite 0, IVS.empty) xs)
    step (i0, curr) (x, ys) = (IV.upperBound i0 <=..< Finite x, curr')
      where
        curr' = (curr `IVS.union` ivs) `IVS.difference` (curr `IVS.intersection` ivs)
        ivs = IVS.fromList [ Finite a <=..< Finite b | [a, b] <- chunksOf 2 (Set.toList ys) ]
