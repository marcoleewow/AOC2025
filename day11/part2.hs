import qualified Data.Map.Strict as M
import Data.List (foldl')

main = interact $ show . solve . filter (not . null) . lines

solve :: [String] -> Integer
solve ls = fst (dfs "svr" False False M.empty)
  where
    graph = M.fromList (map parseLine ls)

    dfs :: String -> Bool -> Bool -> M.Map (String, Bool, Bool) Integer -> (Integer, M.Map (String, Bool, Bool) Integer)
    dfs node seenD seenF memo =
      let seenD' = seenD || node == "dac"
          seenF' = seenF || node == "fft"
          key = (node, seenD', seenF')
      in case M.lookup key memo of
           Just v -> (v, memo)
           Nothing ->
             if node == "out"
               then
                 let v = if seenD' && seenF' then 1 else 0
                 in (v, M.insert key v memo)
               else
                 let nexts = M.findWithDefault [] node graph
                     (total, memo') = foldl' step (0, memo) nexts
                     step (acc, m) nxt = let (v, m') = dfs nxt seenD' seenF' m in (acc + v, m')
                 in (total, M.insert key total memo')

parseLine :: String -> (String, [String])
parseLine line =
  let (name, rest) = break (== ':') line
      outs = words (drop 1 rest)
  in (name, outs)
