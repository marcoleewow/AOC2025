import qualified Data.Map.Strict as M
import Data.List (foldl')

main = interact $ show . solve . filter (not . null) . lines

solve :: [String] -> Integer
solve ls = fst (dfs "you" M.empty)
  where
    graph = M.fromList (map parseLine ls)

    dfs :: String -> M.Map String Integer -> (Integer, M.Map String Integer)
    dfs "out" memo = (1, memo)
    dfs node memo = case M.lookup node memo of
      Just v -> (v, memo)
      Nothing ->
        let nexts = M.findWithDefault [] node graph
            (total, memo') = foldl' step (0, memo) nexts
            step (acc, m) nxt = let (v, m') = dfs nxt m in (acc + v, m')
        in (total, M.insert node total memo')

parseLine :: String -> (String, [String])
parseLine line =
  let (name, rest) = break (== ':') line
      outs = words (drop 1 rest)
  in (name, outs)
