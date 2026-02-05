import Data.List (tails)
import Data.List.Split (splitOn)

main = interact $ show . solve

solve :: String -> Integer
solve s = maximum (0 : [area p q | p : ps <- tails pts, q <- ps])
  where pts = map parsePoint (lines s)

parsePoint :: String -> (Int, Int)
parsePoint s = let [x, y] = map read (splitOn "," s) in (x, y)

area :: (Int, Int) -> (Int, Int) -> Integer
area (x1, y1) (x2, y2) = fromIntegral ((abs (x1 - x2) + 1) * (abs (y1 - y2) + 1))
